# Repository commands

Use `./build.sh` from Bash or `.\build.cmd` from PowerShell and the Windows command prompt.
The launchers publish the native runner when its inputs change.

Run `./build.sh ci` for the local gate. It checks formatting, runs traced and untraced tests,
publishes and runs the NativeAOT smoke program, and validates both NuGet packages.
Use `./build.sh --schema` for command options and `./build.sh test --explain` to inspect stages.
