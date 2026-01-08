import Upstreamer.Defs
import Upstreamer.EnvExtension.Repository
import Lean

namespace Upstreamed

open Lean Elab

/-- An upstreamed tag consists of a declaration, a repository and a PR number. -/
structure Tag where
  declaration : Name
  pullRequest : PullRequestId
  deriving DecidableEq, Hashable, Repr

initialize tagExt : SimplePersistentEnvExtension Tag (Std.HashSet Tag) ←
  registerSimplePersistentEnvExtension {
    addImportedFn := fun as => as.foldl Std.HashSet.insertMany {}
    addEntryFn := .insert
  }

def addTag {m : Type → Type} [MonadEnv m] (tag : Tag) : m Unit :=
  modifyEnv (tagExt.addEntry · tag)

def getTags (env : Environment) : Std.HashSet Tag :=
  tagExt.getState env

def getPullRequests (env : Environment) : Std.HashSet PullRequestId :=
  .ofArray <| (getTags env).toArray.map Tag.pullRequest

syntax (name := upstreamedTag) "upstreamed " ident num : attr

initialize Lean.registerBuiltinAttribute {
  name := `upstreamedTag
  descr := "Declare a declaration to be upstreamed in a specific PR."
  add decl stx _ := do
    match stx with
    | `(attr| upstreamed $ident $num) =>
      if let some repo := getRepositoryByName (← getEnv) ident.getId then
        let pr : PullRequestId :=
          { repository := repo
            number := num.getNat }
        addTag
          { declaration := decl
            pullRequest := pr }
      else
        throwError "Unsupported upstream repository."
    | _ => throwUnsupportedSyntax
}

end Upstreamed
