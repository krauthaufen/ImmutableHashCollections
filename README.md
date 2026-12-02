# ImmutableHashCollections

Benchmarks for persistent maps on .NET, together with the prototypes that became `HashMap` / `HashSet` in
[FSharp.Data.Adaptive](https://github.com/fsprojects/FSharp.Data.Adaptive).

The newest addition is `HamtCollections` (`src/HamtCollections`), a 32-way hash trie with the API of FDA's
`HashSet` / `HashMap` / `CountingHashSet` and their deltas, measured against FDA below.

All tests run with [BenchmarkDotNet](https://github.com/dotnet/BenchmarkDotNet); the contender comparison uses `int` keys and values.

## Contenders

Hash maps (`bench/HashMapBenchmarks.fs`):

* `FDA` is `HashMap` from FSharp.Data.Adaptive 1.2.28, the released descendant of `HashMapOkasaki`
* `Hamt` is `HashMap` from `src/HamtCollections` (see below)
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

Full tables for .NET 10 and .NET 8 are in [results/2026-12](results/2026-12/README.md)
(Ryzen 7 7700X, Linux). The run before the trie existed is in [results/2026-11](results/2026-11/README.md),
the one from 2019 on netcore 3.0 in the [wiki](https://github.com/krauthaufen/ImmutableHashCollections/wiki) and `results/2019`.

Time per element at 10000 elements on .NET 10 (`computeDelta` and `applyDelta`: per call with 10 edits):

| | add | update | remove | lookup | ofArray | toArray | computeDelta | applyDelta |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| HashMapOkasaki | 247.8 ns | 202.5 ns | 160.5 ns | 56.5 ns | 93.0 ns | 19.1 ns | 3.85 us | |
| HashMapAdaptiveOld | 312.8 ns | 259.1 ns | 202.7 ns | 76.1 ns | 213.7 ns | 284.4 ns | 878.08 us | |
| FDA | 301.1 ns | 244.1 ns | 189.2 ns | 61.2 ns | 97.4 ns | 8.3 ns | **549.5 ns** | 1.35 us |
| Hamt | **154.6 ns** | **99.0 ns** | **101.2 ns** | **4.3 ns** | **20.6 ns** | **5.5 ns** | 623.9 ns | **925.7 ns** |
| ImTools | 290.6 ns | 215.1 ns | 210.9 ns | 63.7 ns | 197.2 ns | 15.4 ns | | |
| FSharpMap | 268.6 ns | 181.0 ns | 167.4 ns | 47.9 ns | 171.5 ns | 13.1 ns | | |
| FSharpX | 446.6 ns | 371.0 ns | 321.6 ns | 78.1 ns | 159.1 ns | 164.1 ns | | |
| ImmutableDictionary | 432.6 ns | 298.5 ns | 257.9 ns | 42.6 ns | 151.7 ns | 13.1 ns | | |
| HashCollections | 306.7 ns | 184.7 ns | 201.9 ns | 7.2 ns | 183.4 ns | 34.7 ns | | |
| LanguageExt | 162.5 ns | 115.5 ns | 112.5 ns | 11.2 ns | 122.9 ns | 19.6 ns | | |

## HamtCollections

A persistent 32-way hash trie: every node holds two bitmaps and compact key, value and child arrays, the
hash is consumed from the high bits down and chains of single-child nodes are compressed away, so keys
with neighbouring hashes share a path the way they do in a Patricia trie. `MapNode` derives from `SetNode`,
which makes the key set of a map free. No hashes are stored. It passes the collection tests of
FSharp.Data.Adaptive (`tests/HamtCollections.Tests`) plus a validator for the canonical node structure.

`bench/FdaVsHamtBenchmarks.fs` compares it with FDA 1.2.28 on 72 operations: single key operations, the
binary set and map operations including `computeDelta` / `applyDelta` / `choose2`, and maps, filters,
iteration and bulk construction. Each is run with four kinds of keys (random ints from a small range,
random ints from the whole range, ascending ints, strings), three sizes, and for binary operations five
relations between the operands (independent, disjoint, equal, a small one, a few edits apart).
[results/2026-12/fda-vs-trie.md](results/2026-12/fda-vs-trie.md) has the ratio for all 1824 cases per runtime:

| | cases | trie slower | slower by more than 5% | median trie / FDA |
|---|---:|---:|---:|---:|
| .NET 10 | 1824 | 36 | 25 | 0.36 |
| .NET 8 | 1824 | 49 | 38 | 0.36 |

Where FDA stays ahead:

* `GetHashCode` with string keys (up to 2.6 times): FDA keeps every key's hash in its leaf, the trie hashes the keys again
* unions of disjoint ranges of ascending keys (1.3 to 1.8 times), which a Patricia trie joins with a single node
* adding to about 1000 ascending keys (1.2 to 1.3 times) and changes to collections of ten keys spread over two nodes (1.1 to 1.45 times): the trie copies wider nodes
* missing-key lookups with ascending keys on .NET 8 (1.3 to 1.45 times)

These suites use short iterations (150 ms, at most 10) to keep 3648 cases affordable, so single ratios near 1
are within noise. BenchmarkDotNet runs every case in a fresh process; in a process that mixes many operations
the JIT's profile-guided decisions differ and individual ratios move by 10 to 20% in both directions.

## Running

    dotnet test tests/ImmutableHashCollections.Tests
    dotnet test -c Release tests/HamtCollections.Tests
    dotnet run -c Release -f net10.0 --project bench -- --filter "*" --runtimes net8.0 net10.0
    python3 results/summarize.py BenchmarkDotNet.Artifacts/results > results.md
    python3 results/ratios.py BenchmarkDotNet.Artifacts/results > fda-vs-trie.md

`BENCH_KEYS`, `BENCH_N` and `BENCH_SCENARIOS` (comma separated) narrow the FDA against trie suites.
