import Lake
open Lake DSL

package blindly4Spec

lean_lib Tests where
  globs := #[.submodules `Tests]

@[default_target]
lean_exe acceptance where
  root := `Main
