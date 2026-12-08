import Lake

open Lake DSL

package LeanLS where
  version := v!"0.1.0"

input_file platformSource where
  path := "native/platform.c"
  text := true

input_file gitSource where
  path := "native/git.c"
  text := true

input_file terminalSource where
  path := "native/terminal.c"
  text := true

def compileNative (out : System.FilePath) (source : Job System.FilePath) : FetchM (Job System.FilePath) := do
  buildO out source #["-I", (← getLeanIncludeDir).toString] #["-std=c11", "-O2", "-Wall", "-Wextra", "-fPIC"]
    ((← IO.getEnv "CC").getD "cc") (getLeanTrace)

target platformObject pkg : System.FilePath := do
  compileNative (pkg.buildDir / "native" / "platform.o") (← platformSource.fetch)

target gitObject pkg : System.FilePath := do
  compileNative (pkg.buildDir / "native" / "git.o") (← gitSource.fetch)

target terminalObject pkg : System.FilePath := do
  compileNative (pkg.buildDir / "native" / "terminal.o") (← terminalSource.fetch)

lean_lib LeanLS where
  moreLinkObjs := #[platformObject, gitObject, terminalObject]

@[default_target]
lean_exe lls where
  root := `Main

@[default_target]
lean_exe leanls where
  root := `LeanlsMain

@[test_driver]
lean_exe leanlsTests where
  root := `Tests
  needs := #[lls, leanls]
