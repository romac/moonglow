import Lake
open System Lake DSL

package moonglow where
  version := v!"0.1.0"
  description := "A compositional terminal UI library for Lean"
  keywords := #["tui", "terminal", "ui", "widgets", "cli"]
  license := "Apache-2.0"
  licenseFiles := #["LICENSE", "UNICODE-LICENSE.txt"]

input_file terminalSource where
  path := "native/terminal.c"

target terminalObject pkg : FilePath := do
  buildO (pkg.buildDir / "terminal.o") (← terminalSource.fetch)
    #["-I", (← getLeanIncludeDir).toString] #["-O2", "-Wall", "-Wextra"] "cc"

@[default_target]
lean_lib Moonglow where
  moreLinkObjs := #[terminalObject]

@[default_target]
lean_exe counter where
  root := `Counter

@[test_driver]
lean_exe tests where
  root := `Tests

lean_lib Demo

@[default_target]
lean_exe dashboard where
  root := `Dashboard

lean_lib Gallery

@[default_target]
lean_exe gallery where
  root := `GalleryMain

lean_exe bench where
  root := `Bench
