import Lake

open System Lake DSL

package upstreamer where
  version := v!"0.1.0"
  leanOptions := #[⟨`autoImplicit, false⟩]

@[default_target] lean_lib Upstreamer

@[default_target] lean_exe upstreamer where
  root := `Main
  supportInterpreter := true

require checkdecls from git "https://github.com/PatrickMassot/checkdecls.git"
