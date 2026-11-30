# ImmutableHashCollections

Benchmarks for persistent maps on .NET, together with the prototypes that became `HashMap` / `HashSet` in
[FSharp.Data.Adaptive](https://github.com/fsprojects/FSharp.Data.Adaptive).

All tests use `int` keys and values and run with [BenchmarkDotNet](https://github.com/dotnet/BenchmarkDotNet).

## Contenders

Hash maps (`bench/HashMapBenchmarks.fs`):

* `FDA` is `HashMap` from FSharp.Data.Adaptive 1.2.28, the released descendant of `HashMapOkasaki`
* `HashMapOkasaki` is the prototype in this repository, a Patricia trie after [Fast Mergeable Integer Maps](http://ittc.ku.edu/~andygill/papers/IntMap98.pdf) by *Chris Okasaki* and *Andrew Gill*
* `HashMapAdaptiveOld` is the `IntMap` based map FSharp.Data.Adaptive used before
* `ImTools` is `ImHashMap` from [ImTools](https://github.com/dadhi/ImTools) 4.0.0
* `FSharpMap` is the search tree from FSharp.Core, not a hash map but a useful yardstick
* `FSharpX` is `PersistentHashMap` from FSharpx.Collections
* `ImmutableDictionary` is the one from `System.Collections.Immutable`
* `HashCollections` is `HashMap` from [FSharp.HashCollections](https://github.com/mvkara/fsharp-hashcollections) 0.3.4
* `LanguageExt` is `HashMap` from [LanguageExt.Core](https://github.com/louthy/language-ext) 4.4.9

Ordered maps (`bench/OrderedMapBenchmarks.fs`, formerly the [MapNew](https://github.com/krauthaufen/MapNew) repository):
`Yam` and `MapNew` from `src/OrderedCollections` against `Map` from FSharp.Core.

The HAMT.NET contender of the 2019 run is gone: the V5 prototype it used does not hold the right content after
a series of adds, so its numbers meant nothing.

## Results

Full tables for .NET 10 and .NET 8 are in [results/2026-11](results/2026-11/README.md)
(Ryzen 7 7700X, Linux, .NET 10.0.12 and 8.0.31). The run from 2019 on netcore 3.0 is in the
[wiki](https://github.com/krauthaufen/ImmutableHashCollections/wiki) and `results/2019`.

Time per element at 10000 elements on .NET 10 (`computeDelta`: per call with 10 edits):

| | add | update | remove | lookup | ofArray | toArray | computeDelta |
|---|---:|---:|---:|---:|---:|---:|---:|
| FDA | 257 ns | 243 ns | 190 ns | 61.5 ns | 98 ns | **8.2 ns** | **545 ns** |
| HashMapOkasaki | 217 ns | 202 ns | 162 ns | 56.3 ns | **93 ns** | 18.8 ns | 3.82 us |
| HashMapAdaptiveOld | 269 ns | 266 ns | 192 ns | 73.0 ns | 213 ns | 273 ns | 886 us |
| ImTools | 249 ns | 219 ns | 211 ns | 62.2 ns | 198 ns | 15.6 ns | |
| FSharpMap | 216 ns | 182 ns | 159 ns | 48.0 ns | 171 ns | 12.8 ns | |
| FSharpX | 362 ns | 371 ns | 334 ns | 76.2 ns | 158 ns | 160 ns | |
| ImmutableDictionary | 382 ns | 298 ns | 260 ns | 43.0 ns | 152 ns | 12.7 ns | |
| HashCollections | 252 ns | 185 ns | 197 ns | **7.2 ns** | 182 ns | 34.1 ns | |
| LanguageExt | **159 ns** | **113 ns** | **114 ns** | 11.1 ns | 121 ns | 19.4 ns | |

* The Patricia tries (`FDA`, `HashMapOkasaki`) are the fastest to build from an array and the only ones with a structural `computeDelta`.
* The maps with wide nodes (`HashCollections`, `LanguageExt`) look up 5 to 8 times faster once the map no longer fits the cache, and `LanguageExt` is also the fastest on add, update and remove from 10000 elements up.
* Up to 1000 elements the tries, `ImTools` and `FSharpMap` are within a factor of two of each other everywhere.
* Compared to 2019 all absolute times are about three times lower, and `FSharpMap` has caught up with the tries on modification.

## Running

    dotnet test tests/ImmutableHashCollections.Tests
    dotnet run -c Release -f net10.0 --project bench -- --filter "*" --runtimes net8.0 net10.0
    python3 results/summarize.py BenchmarkDotNet.Artifacts/results > results.md
