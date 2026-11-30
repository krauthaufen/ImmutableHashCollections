module Program

open BenchmarkDotNet.Running

[<EntryPoint>]
let main args =
    BenchmarkSwitcher.FromAssembly(typeof<ImmutableHashCollections.Benchmarks.Instance>.Assembly).Run(args) |> ignore
    0
