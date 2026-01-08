import Upstreamer.Defs
import Lake
import Lake.Load.Workspace
import Lake.CLI.Main
import Lean

namespace Upstreamed

open Lean Elab

initialize repoExt : SimplePersistentEnvExtension Repository (Std.HashSet Repository) ←
  registerSimplePersistentEnvExtension {
    addImportedFn := fun as => as.foldl Std.HashSet.insertMany {}
    addEntryFn := .insert
  }

def addRepository {m : Type → Type} [MonadEnv m] (repo : Repository) : m Unit :=
  modifyEnv (repoExt.addEntry · repo)

def getRepositoryByName (env : Environment) (name : Name) : Option Repository := do
  for repo in repoExt.getState env do
    if repo.package = name then return repo
  none

def getRepositoryMap (env : Environment) : Std.HashMap String Repository := Id.run do
  let mut map := ∅
  for repo in repoExt.getState env do
    map := map.insert repo.package.toString repo
  return map

elab "initialize_repository" package:ident owner:str name:str hash:str : command => do
  addRepository
    { package := package.getId
      owner := owner.getString
      name := name.getString
      head := hash.getString }

elab "#repositories" : command => do
  for repo in repoExt.getState (← getEnv) do
    logInfo (repr repo)

open Command

def readManifest : IO (Option Json) := do
  let (elanInstall?, leanInstall?, lakeInstall?) ← Lake.findInstall?
  let config ← Lake.MonadError.runEIO <|
    Lake.mkLoadConfig { elanInstall?, leanInstall?, lakeInstall? }
  let raw ← IO.FS.readFile (config.wsDir / "lake-manifest.json")
  match Lean.Json.parse raw with
  | .ok json => return json
  | .error _ => return none

def parseGithubURL (raw : String) : Option (String × String) := do
  let [_, _, host, owner, name] := raw.splitToList fun p => p == '/' | failure
  unless host == "github.com" do failure
  return (owner, (name.dropSuffix ".git").toString)

def parseManifest (raw : Json) : Except String (Array Repository) := do
  let mut repos := #[]
  let packages ← (← raw.getObjVal? "packages").getArr?
  for package in packages do
    let type ← (← package.getObjVal? "type").getStr?
    unless type == "git" do continue
    let rev ← (← package.getObjVal? "rev").getStr?
    let url ← (← package.getObjVal? "url").getStr?
    let packageName ← (← package.getObjVal? "name").getStr?
    if let some (owner, name) := parseGithubURL url then
    repos := repos.push
      { package := packageName.toName
        owner := owner
        name := name
        head := rev }
  return repos

elab "fetch_repositories_from_lake" : command => do
  let manifest? ← readManifest
  if let some manifest := manifest? then
  if let .ok repos := parseManifest manifest then
  for repo in repos do
    addRepository repo

end Upstreamed
