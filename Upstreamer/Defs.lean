import Std

structure Repository where
  package : Lean.Name
  owner : String
  name : String
  head : String
  deriving DecidableEq, Hashable, Repr

structure PullRequestId where
  repository : Repository
  number : Nat
  deriving DecidableEq, Hashable, Repr

open Std.Time

inductive PullRequestState where
  /-- Open pull request. -/
  | pending
  /-- Closed pull request. -/
  | closed (closedAt : DateTime)
  /-- Merged pull request. -/
  | merged (mergedAt : DateTime)
  deriving Repr

structure PullRequest extends PullRequestId where
  title : String
  state : PullRequestState
  createdAt : DateTime
  deriving Repr

def PullRequestState.isMerged : PullRequestState → Bool
  | .merged _ => true
  | _ => false

def PullRequest.isMerged (pr : PullRequest) : Bool :=
  pr.state.isMerged ∨ pr.title.toSlice.contains "[Merged by Bors]"

def PullRequest.mergedAt? (pr : PullRequest) : Option DateTime :=
  match pr.state with
  | .merged dt => dt
  | .closed dt =>
    if pr.title.toSlice.contains "[Merged by Bors]" then dt else none
  | _ => none

structure Commit where
  repository : Repository
  hash : String
  date : DateTime
  deriving Repr
