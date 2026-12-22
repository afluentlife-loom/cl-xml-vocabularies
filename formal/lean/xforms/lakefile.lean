import Lake
open Lake DSL

package xforms

@[default_target]
lean_lib XForms

@[default_target]
lean_exe xfdiff where
  root := `Main
