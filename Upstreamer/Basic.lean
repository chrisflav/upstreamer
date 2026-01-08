import Std.Time.Format
import Lean
import Lake
import Lake.Load.Workspace
import Lake.CLI.Main
import Upstreamer.EnvExtension.UpstreamedTag

open Lean Elab Command Std.Time

def lakeWorkspace? : IO (Option Lake.Workspace) := do
  let (elanInstall?, leanInstall?, lakeInstall?) ← Lake.findInstall?
  let config ← Lake.MonadError.runEIO <|
    Lake.mkLoadConfig { elanInstall?, leanInstall?, lakeInstall? }
  Lake.loadWorkspace config |>.toBaseIO

/- Fetch all dependencies from `lake-manifest.json`. -/
fetch_repositories_from_lake

def prQuery (pr : Nat) : String :=
  s!"pr{pr}: pullRequest(number: {pr}) \{
      number
      title
      state
      closedAt
      mergedAt
      createdAt
    }"

def PullRequestId.query (pr : PullRequestId) : String :=
  s!"{pr.repository.package}: repository(owner: \"{pr.repository.owner}\", name: \"{pr.repository.name}\") \{
    {prQuery pr.number}
  }"

def graphQLqueryCommit (repos : List Repository) : String :=
  s!"\{
    {"\n".intercalate (repos.map repoQuery)}
  }"
  where
    repoQuery (repo : Repository) :=
      s!"{repo.package}: repository(owner: \"{repo.owner}\", name: \"{repo.name}\") \{
        hash{repo.head}: object(oid: \"{repo.head}\") \{
          ... on Commit \{
            oid
            committedDate
          }
        }
      }"

def parseCommit (raw : String) (repos : Std.HashMap String Repository) :
    Except String (Array Commit) := do
  let json ← Lean.Json.parse raw
  let data ← (← json.getObjVal? "data").getObj?
  let mut commits := #[]
  for (key, repo) in data do
    if h : key ∈ repos then
    let vals ← repo.getObj?
    for (_, val) in vals do
      let hash ← (← (val.getObjVal? "oid")).getStr?
      let committedAt ← ZonedDateTime.fromISO8601String (← (← (val.getObjVal? "committedDate")).getStr?)
      commits := commits.push
        { repository := repos[key]
          hash := hash
          date := committedAt }
  return commits

def queryCommits (repos : Std.HashMap String Repository) : IO (Array Commit) := do
  let query := graphQLqueryCommit repos.values
  let args := #[
    "api",
    "graphql",
    "-f",
    s!"query={query}"
  ]
  let res ← IO.Process.run { cmd := "gh", args := args }
  match parseCommit res repos with
  | .error msg =>
    IO.println msg
    return #[]
  | .ok commits =>
    return commits

def ghGraphQL (prs : List PullRequestId) : String :=
  s!"\{
    {"\n".intercalate <| prs.map PullRequestId.query}
  }"

def PullRequestState.fromString (s : String) (val : Json) :
    Except String PullRequestState := do
  match s with
  | "CLOSED" =>
    let closedAt ← ZonedDateTime.fromISO8601String (← (← (val.getObjVal? "closedAt")).getStr?)
    return .closed closedAt
  | "MERGED" =>
    let mergedAt ← ZonedDateTime.fromISO8601String (← (← (val.getObjVal? "mergedAt")).getStr?)
    return .merged mergedAt
  | "OPEN" => pure .pending
  | s => throw s!"Unknown state: {s}"

def parsePullRequests (raw : String) (repos : Std.HashMap String Repository) :
    Except String (Array PullRequest) := do
  let json ← Lean.Json.parse raw
  let data ← (← json.getObjVal? "data").getObj?
  let mut prs := #[]
  for (key, repo) in data do
    if h : key ∈ repos then
    let vals ← repo.getObj?
    for (_, val) in vals do
      let number ← (← (val.getObjVal? "number")).getNat?
      let title ← (← val.getObjVal? "title").getStr?
      let state ← (← (val.getObjVal? "state")).getStr?
      let createdAt ← ZonedDateTime.fromISO8601String (← (← (val.getObjVal? "createdAt")).getStr?)
      prs := prs.push
        { repository := repos[key]
          createdAt := createdAt
          number := number
          title := title
          state := ← PullRequestState.fromString state val }
  return prs

def queryPullRequests (prs : List PullRequestId) (repos : Std.HashMap String Repository) :
    IO (Array PullRequest) := do
  let query := ghGraphQL prs
  let args := #[
    "api",
    "graphql",
    "-f",
    s!"query={query}"
  ]
  -- IO.println query
  -- TODO: make this not fail if some pull request does not exist
  let res ← IO.Process.run { cmd := "gh", args := args }
  match parsePullRequests res repos with
  | .ok prs => return prs
  | .error msg =>
    IO.println msg
    return #[]

def repoCommitMap (commits : Array Commit) :
    Std.HashMap Repository Commit := Id.run do
  let mut map := ∅
  for commit in commits do
    map := map.insert commit.repository commit
  return map

/-- From the set of upstream tags and a map of configured repositories, retrieve
the set of upstreamed tags. -/
def getUpstreamedTags (tags : Std.HashSet Upstreamed.Tag) (repos : Std.HashMap String Repository) :
    IO (Std.HashSet Upstreamed.Tag) := do
  let prs ← queryPullRequests (tags.toList.map fun tag => tag.pullRequest) repos
  let headCommits ← queryCommits repos
  let repoCommit := repoCommitMap headCommits
  let mergedPrs := prs.filterMap fun pr => do
    let headCommit ← repoCommit[pr.repository]?
    let mergeDate ← pr.mergedAt?
    if headCommit.date.timestamp > mergeDate.timestamp then
      some pr.toPullRequestId
    else
      none
  return tags.filter fun tag => tag.pullRequest ∈ mergedPrs

def checkTags : CoreM Unit := do
  let tags := Upstreamed.getTags (← getEnv)
  let repoMap := Upstreamed.getRepositoryMap (← getEnv)
  let upstreamedTags ← getUpstreamedTags tags repoMap
  for tag in upstreamedTags do
    IO.println
      s!"Warning: {tag.declaration} was upstreamed to {tag.pullRequest.repository.package} in PR #{tag.pullRequest.number}."

elab "#check_tags" : command => do
  liftCoreM checkTags

/-- Query the current lake workspace and retrieve all upstreamed tags. -/
def checkUpstreamed : IO Unit := do
  if (← IO.Process.output { cmd := "lake", args := #["build", "--no-build"] }).exitCode != 0 then
    IO.println "There are out of date oleans. Run `lake build` first."
    IO.Process.exit 1
  let some workspace ← lakeWorkspace?
    | throw <| IO.userError "No Lake workspace found."
  let mods := workspace.root.defaultTargets.flatMap fun t =>
    if let some lib := workspace.root.findLeanLib? t then
      lib.roots
    else if let some exe := workspace.root.findLeanExe? t then
      #[exe.config.root]
    else
      #[]
  let imps := mods.map ({ module := · })
  let (_, s) ← importModulesCore imps (isExported := true) |>.run
  let s := s.markAllExported
  let mut env ← finalizeImport s (isModule := true) imps {} (leakEnv := false) (loadExts := true)
  let tags : Std.HashSet Upstreamed.Tag := Upstreamed.tagExt.getState env
  IO.println s!"Found {tags.size} upstream tags. Querying upstream information from github."
  let repos : Std.HashMap String Repository := Upstreamed.getRepositoryMap env
  let upstreamedTags ← getUpstreamedTags tags repos
  if upstreamedTags.size > 0 then
    IO.println s!"Found {upstreamedTags.size} upstreamed tags:"
    for tag in upstreamedTags do
      IO.println s!"- {tag.declaration} was upstreamed to {tag.pullRequest.repository.package} in PR #{tag.pullRequest.number}."
  else
    IO.println "No upstreamed tags found."
