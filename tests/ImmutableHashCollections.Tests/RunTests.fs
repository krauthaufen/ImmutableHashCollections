module RunTests

open Expecto

[<EntryPoint>]
let main args =
    runTestsInAssemblyWithCLIArgs [CLIArguments.Allow_Duplicate_Names; CLIArguments.No_Spinner] args
