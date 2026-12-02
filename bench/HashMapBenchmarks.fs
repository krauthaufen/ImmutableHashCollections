namespace ImmutableHashCollections.Benchmarks

open System.Collections.Immutable
open BenchmarkDotNet.Attributes
open ImmutableHashCollections
open FSharpx.Collections
open ImTools

type FdaMap<'K, 'V> = FSharp.Data.Adaptive.HashMap<'K, 'V>
module FdaMap = FSharp.Data.Adaptive.HashMap
type HcMap<'K, 'V when 'K : equality> = FSharp.HashCollections.HashMap<'K, 'V>
module HcMap = FSharp.HashCollections.HashMap
type LeMap<'K, 'V> = LanguageExt.HashMap<'K, 'V>

type HamtMap<'K, 'V> = Hamt.Adaptive.HashMap<'K, 'V>
module HamtMap = Hamt.Adaptive.HashMap

module FdaDelta =
    open FSharp.Data.Adaptive
    let compute (a : HashMap<int, int>) (b : HashMap<int, int>) = HashMap.computeDelta a b
    let apply (a : HashMap<int, int>) (d : HashMapDelta<int, int>) = HashMap.applyDelta a d

module HamtDelta =
    open Hamt.Adaptive
    let compute (a : HashMap<int, int>) (b : HashMap<int, int>) = HashMap.computeDelta a b
    let apply (a : HashMap<int, int>) (d : HashMapDelta<int, int>) = HashMap.applyDelta a d

/// All contenders holding the same N random int keys.
type Instance =
    {
        okasaki     : HashMapOkasaki<int, int>
        adaptiveOld : HashMapAdaptive<int, int>
        fda         : FdaMap<int, int>
        hamt        : HamtMap<int, int>
        fsharp      : Map<int, int>
        system      : ImmutableDictionary<int, int>
        fsharpx     : PersistentHashMap<int, int>
        imtools     : ImHashMap<int, int>
        hashcoll    : HcMap<int, int>
        langext     : LeMap<int, int>
        existing    : int[]
        nonExisting : int[]
    }

module Instance =
    let create (n : int) =
        // fixed seed: every run and every runtime sees the same keys
        let rand = System.Random(123456 + n)
        let taken = System.Collections.Generic.HashSet<int>()
        let draw () =
            let res = Array.zeroCreate n
            let mutable i = 0
            while i < n do
                let v = rand.Next()
                if taken.Add v then
                    res.[i] <- v
                    i <- i + 1
            res
        let existing = draw ()
        let nonExisting = draw ()
        let list = existing |> Array.toList |> List.map (fun i -> i, i)
        {
            okasaki = HashMapOkasaki.ofList list
            adaptiveOld = HashMapAdaptive.OfList list
            fda = FdaMap.ofList list
            hamt = HamtMap.ofList list
            fsharp = Map.ofList list
            fsharpx = PersistentHashMap.ofSeq list
            system = (ImmutableDictionary.Empty, list) ||> List.fold (fun d (k, v) -> d.SetItem(k, v))
            imtools = (ImHashMap<int, int>.Empty, list) ||> List.fold (fun d (k, v) -> ImHashMap.AddOrUpdate<int>(d, k, v))
            hashcoll = (HcMap.empty, list) ||> List.fold (fun d (k, v) -> HcMap.add k v d)
            langext = (LeMap<int, int>.Empty, list) ||> List.fold (fun d (k, v) -> d.AddOrUpdate(k, v))
            existing = existing
            nonExisting = nonExisting
        }

    /// Every contender must hold exactly the existing keys.
    let validate (i : Instance) =
        let check (name : string) (contains : int -> bool) =
            let hit = i.existing |> Array.forall contains
            let miss = i.nonExisting |> Array.exists contains |> not
            if not (hit && miss) then failwithf "%s holds wrong content for N = %d" name i.existing.Length
        check "HashMapOkasaki" (fun k -> HashMapOkasaki.containsKey k i.okasaki)
        check "HashMapAdaptiveOld" (fun k -> HashMapAdaptive.containsKey k i.adaptiveOld)
        check "FDA" (fun k -> FdaMap.containsKey k i.fda)
        check "Hamt" (fun k -> HamtMap.containsKey k i.hamt)
        check "FSharpMap" (fun k -> Map.containsKey k i.fsharp)
        check "ImmutableDictionary" (fun k -> i.system.ContainsKey k)
        check "FSharpX" (fun k -> PersistentHashMap.containsKey k i.fsharpx)
        check "ImTools" (fun k -> ImHashMap.GetValueOrDefault<int>(i.imtools, k, -128) <> -128)
        check "HashCollections" (fun k -> HcMap.containsKey k i.hashcoll)
        check "LanguageExt" (fun k -> i.langext.ContainsKey k)
        i

[<AbstractClass>]
type InstanceBenchmark() =
    [<DefaultValue; Params(10, 100, 1000, 10000, 100000)>]
    val mutable public N : int

    [<DefaultValue>]
    val mutable public instance : Instance

    [<GlobalSetup>]
    member x.Setup() = x.instance <- Instance.create x.N |> Instance.validate

/// Adds N new keys to a map that already holds N keys.
[<MemoryDiagnoser>]
type AddBenchmark() =
    inherit InstanceBenchmark()

    [<Benchmark>]
    member x.HashMapOkasaki_add() =
        let mutable h = x.instance.okasaki
        for key in x.instance.nonExisting do h <- HashMapOkasaki.add key -123 h
        h
    [<Benchmark>]
    member x.HashMapAdaptiveOld_add() =
        let mutable h = x.instance.adaptiveOld
        for key in x.instance.nonExisting do h <- HashMapAdaptive.add key -123 h
        h
    [<Benchmark(Baseline = true)>]
    member x.FDA_add() =
        let mutable h = x.instance.fda
        for key in x.instance.nonExisting do h <- FdaMap.add key -123 h
        h
    [<Benchmark>]
    member x.Hamt_add() =
        let mutable h = x.instance.hamt
        for key in x.instance.nonExisting do h <- HamtMap.add key -123 h
        h
    [<Benchmark>]
    member x.ImTools_add() =
        let mutable h = x.instance.imtools
        for key in x.instance.nonExisting do h <- ImHashMap.AddOrUpdate<int>(h, key, -123)
        h
    [<Benchmark>]
    member x.FSharpMap_add() =
        let mutable h = x.instance.fsharp
        for key in x.instance.nonExisting do h <- Map.add key -123 h
        h
    [<Benchmark>]
    member x.FSharpX_add() =
        let mutable h = x.instance.fsharpx
        for key in x.instance.nonExisting do h <- PersistentHashMap.add key -123 h
        h
    [<Benchmark>]
    member x.ImmutableDictionary_add() =
        let mutable h = x.instance.system
        for key in x.instance.nonExisting do h <- h.SetItem(key, -123)
        h
    [<Benchmark>]
    member x.HashCollections_add() =
        let mutable h = x.instance.hashcoll
        for key in x.instance.nonExisting do h <- HcMap.add key -123 h
        h
    [<Benchmark>]
    member x.LanguageExt_add() =
        let mutable h = x.instance.langext
        for key in x.instance.nonExisting do h <- h.AddOrUpdate(key, -123)
        h

/// Replaces the value of all N existing keys.
[<MemoryDiagnoser>]
type UpdateBenchmark() =
    inherit InstanceBenchmark()

    [<Benchmark>]
    member x.HashMapOkasaki_update() =
        let mutable h = x.instance.okasaki
        for key in x.instance.existing do h <- HashMapOkasaki.add key -123 h
        h
    [<Benchmark>]
    member x.HashMapAdaptiveOld_update() =
        let mutable h = x.instance.adaptiveOld
        for key in x.instance.existing do h <- HashMapAdaptive.add key -123 h
        h
    [<Benchmark(Baseline = true)>]
    member x.FDA_update() =
        let mutable h = x.instance.fda
        for key in x.instance.existing do h <- FdaMap.add key -123 h
        h
    [<Benchmark>]
    member x.Hamt_update() =
        let mutable h = x.instance.hamt
        for key in x.instance.existing do h <- HamtMap.add key -123 h
        h
    [<Benchmark>]
    member x.ImTools_update() =
        let mutable h = x.instance.imtools
        for key in x.instance.existing do h <- ImHashMap.AddOrUpdate<int>(h, key, -123)
        h
    [<Benchmark>]
    member x.FSharpMap_update() =
        let mutable h = x.instance.fsharp
        for key in x.instance.existing do h <- Map.add key -123 h
        h
    [<Benchmark>]
    member x.FSharpX_update() =
        let mutable h = x.instance.fsharpx
        for key in x.instance.existing do h <- PersistentHashMap.add key -123 h
        h
    [<Benchmark>]
    member x.ImmutableDictionary_update() =
        let mutable h = x.instance.system
        for key in x.instance.existing do h <- h.SetItem(key, -123)
        h
    [<Benchmark>]
    member x.HashCollections_update() =
        let mutable h = x.instance.hashcoll
        for key in x.instance.existing do h <- HcMap.add key -123 h
        h
    [<Benchmark>]
    member x.LanguageExt_update() =
        let mutable h = x.instance.langext
        for key in x.instance.existing do h <- h.AddOrUpdate(key, -123)
        h

/// Removes all N keys one after the other.
[<MemoryDiagnoser>]
type RemoveBenchmark() =
    inherit InstanceBenchmark()

    [<Benchmark>]
    member x.HashMapOkasaki_remove() =
        let mutable h = x.instance.okasaki
        for key in x.instance.existing do h <- HashMapOkasaki.remove key h
        h
    [<Benchmark>]
    member x.HashMapAdaptiveOld_remove() =
        let mutable h = x.instance.adaptiveOld
        for key in x.instance.existing do h <- HashMapAdaptive.remove key h
        h
    [<Benchmark(Baseline = true)>]
    member x.FDA_remove() =
        let mutable h = x.instance.fda
        for key in x.instance.existing do h <- FdaMap.remove key h
        h
    [<Benchmark>]
    member x.Hamt_remove() =
        let mutable h = x.instance.hamt
        for key in x.instance.existing do h <- HamtMap.remove key h
        h
    [<Benchmark>]
    member x.ImTools_remove() =
        let mutable h = x.instance.imtools
        for key in x.instance.existing do h <- ImHashMap.Remove<int>(h, key)
        h
    [<Benchmark>]
    member x.FSharpMap_remove() =
        let mutable h = x.instance.fsharp
        for key in x.instance.existing do h <- Map.remove key h
        h
    [<Benchmark>]
    member x.FSharpX_remove() =
        let mutable h = x.instance.fsharpx
        for key in x.instance.existing do h <- PersistentHashMap.remove key h
        h
    [<Benchmark>]
    member x.ImmutableDictionary_remove() =
        let mutable h = x.instance.system
        for key in x.instance.existing do h <- h.Remove key
        h
    [<Benchmark>]
    member x.HashCollections_remove() =
        let mutable h = x.instance.hashcoll
        for key in x.instance.existing do h <- HcMap.remove key h
        h
    [<Benchmark>]
    member x.LanguageExt_remove() =
        let mutable h = x.instance.langext
        for key in x.instance.existing do h <- h.Remove key
        h

[<AbstractClass>]
type LookupBenchmark() =
    inherit InstanceBenchmark()
    abstract Keys : int[]

    [<Benchmark>]
    member x.HashMapOkasaki_containsKey() =
        let h = x.instance.okasaki
        let mutable c = 0
        for key in x.Keys do if HashMapOkasaki.containsKey key h then c <- c + 1
        c
    [<Benchmark>]
    member x.HashMapAdaptiveOld_containsKey() =
        let h = x.instance.adaptiveOld
        let mutable c = 0
        for key in x.Keys do if HashMapAdaptive.containsKey key h then c <- c + 1
        c
    [<Benchmark(Baseline = true)>]
    member x.FDA_containsKey() =
        let h = x.instance.fda
        let mutable c = 0
        for key in x.Keys do if FdaMap.containsKey key h then c <- c + 1
        c
    [<Benchmark>]
    member x.Hamt_containsKey() =
        let h = x.instance.hamt
        let mutable c = 0
        for key in x.Keys do if HamtMap.containsKey key h then c <- c + 1
        c
    [<Benchmark>]
    member x.ImTools_containsKey() =
        let h = x.instance.imtools
        let mutable c = 0
        for key in x.Keys do if ImHashMap.GetValueOrDefault<int>(h, key, -128) <> -128 then c <- c + 1
        c
    [<Benchmark>]
    member x.FSharpMap_containsKey() =
        let h = x.instance.fsharp
        let mutable c = 0
        for key in x.Keys do if Map.containsKey key h then c <- c + 1
        c
    [<Benchmark>]
    member x.FSharpX_containsKey() =
        let h = x.instance.fsharpx
        let mutable c = 0
        for key in x.Keys do if PersistentHashMap.containsKey key h then c <- c + 1
        c
    [<Benchmark>]
    member x.ImmutableDictionary_containsKey() =
        let h = x.instance.system
        let mutable c = 0
        for key in x.Keys do if h.ContainsKey key then c <- c + 1
        c
    [<Benchmark>]
    member x.HashCollections_containsKey() =
        let h = x.instance.hashcoll
        let mutable c = 0
        for key in x.Keys do if HcMap.containsKey key h then c <- c + 1
        c
    [<Benchmark>]
    member x.LanguageExt_containsKey() =
        let h = x.instance.langext
        let mutable c = 0
        for key in x.Keys do if h.ContainsKey key then c <- c + 1
        c

/// Looks up all N existing keys.
[<MemoryDiagnoser>]
type PositiveLookupBenchmark() =
    inherit LookupBenchmark()
    override x.Keys = x.instance.existing

/// Looks up N keys that are not in the map.
[<MemoryDiagnoser>]
type NegativeLookupBenchmark() =
    inherit LookupBenchmark()
    override x.Keys = x.instance.nonExisting

/// Builds a map from an array of N pairs.
[<MemoryDiagnoser>]
type OfArrayBenchmark() =
    [<DefaultValue; Params(10, 100, 1000, 10000, 100000)>]
    val mutable public N : int

    let mutable list : (int * int)[] = [||]

    [<GlobalSetup>]
    member x.Setup() =
        list <- (Instance.create x.N).existing |> Array.map (fun i -> i, i)

    [<Benchmark>]
    member x.HashMapOkasaki_ofArray() = HashMapOkasaki.ofArray list
    [<Benchmark>]
    member x.HashMapAdaptiveOld_ofArray() = HashMapAdaptive.ofArray list
    [<Benchmark(Baseline = true)>]
    member x.FDA_ofArray() = FdaMap.ofArray list
    [<Benchmark>]
    member x.Hamt_ofArray() = HamtMap.ofArray list
    [<Benchmark>]
    member x.ImTools_ofArray() =
        let mutable res = ImHashMap<int, int>.Empty
        for (k, v) in list do res <- ImHashMap.AddOrUpdate<int>(res, k, v)
        res
    [<Benchmark>]
    member x.FSharpMap_ofArray() = Map.ofArray list
    [<Benchmark>]
    member x.FSharpX_ofArray() = PersistentHashMap.ofSeq list
    [<Benchmark>]
    member x.ImmutableDictionary_ofArray() =
        let b = ImmutableDictionary.CreateBuilder<int, int>()
        for (k, v) in list do b.[k] <- v
        b.ToImmutable()
    [<Benchmark>]
    member x.HashCollections_ofArray() =
        let mutable res = HcMap.empty
        for (k, v) in list do res <- HcMap.add k v res
        res
    [<Benchmark>]
    member x.LanguageExt_ofArray() =
        let mutable res = LeMap<int, int>.Empty
        for (k, v) in list do res <- res.AddOrUpdate(k, v)
        res

/// Copies all N entries into an array.
[<MemoryDiagnoser>]
type ToArrayBenchmark() =
    inherit InstanceBenchmark()

    [<Benchmark>]
    member x.HashMapOkasaki_toArray() = HashMapOkasaki.toArray x.instance.okasaki
    [<Benchmark>]
    member x.HashMapAdaptiveOld_toArray() = HashMapAdaptive.toArray x.instance.adaptiveOld
    [<Benchmark(Baseline = true)>]
    member x.FDA_toArray() = FdaMap.toArray x.instance.fda
    [<Benchmark>]
    member x.Hamt_toArray() = HamtMap.toArray x.instance.hamt
    [<Benchmark>]
    member x.ImTools_toArray() = ImHashMap.Enumerate<int>(x.instance.imtools) |> Seq.toArray
    [<Benchmark>]
    member x.FSharpMap_toArray() = Map.toArray x.instance.fsharp
    [<Benchmark>]
    member x.FSharpX_toArray() = x.instance.fsharpx |> Seq.toArray
    [<Benchmark>]
    member x.ImmutableDictionary_toArray() = x.instance.system |> Seq.toArray
    [<Benchmark>]
    member x.HashCollections_toArray() = x.instance.hashcoll |> Seq.toArray
    [<Benchmark>]
    member x.LanguageExt_toArray() = x.instance.langext |> Seq.toArray

/// Difference of two maps of N entries that are 10 edits apart.
[<MemoryDiagnoser>]
type ComputeDeltaBenchmark() =
    [<DefaultValue; Params(10, 100, 1000, 10000, 100000)>]
    val mutable public N : int

    let mutable adaptiveBase = HashMapAdaptive.empty
    let mutable adaptiveDst = HashMapAdaptive.empty
    let mutable okasakiBase = HashMapOkasaki.empty
    let mutable okasakiDst = HashMapOkasaki.empty
    let mutable fdaBase = FdaMap.empty
    let mutable fdaDst = FdaMap.empty
    let mutable hamtBase = HamtMap.empty
    let mutable hamtDst = HamtMap.empty
    let mutable fdaDelta = FSharp.Data.Adaptive.HashMapDelta.empty
    let mutable hamtDelta = Hamt.Adaptive.HashMapDelta.empty

    [<GlobalSetup>]
    member x.Setup() =
        let i = Instance.create x.N
        adaptiveBase <- i.adaptiveOld
        okasakiBase <- i.okasaki
        fdaBase <- i.fda
        hamtBase <- i.hamt
        let mutable a = i.adaptiveOld
        let mutable o = i.okasaki
        let mutable f = i.fda
        let mutable h = i.hamt
        let rand = System.Random(42)
        for _ in 1 .. 10 do
            if rand.NextDouble() > 0.5 then
                let key = i.nonExisting.[rand.Next(i.nonExisting.Length)]
                a <- HashMapAdaptive.add key key a
                o <- HashMapOkasaki.add key key o
                f <- FdaMap.add key key f
                h <- HamtMap.add key key h
            else
                let key = i.existing.[rand.Next(i.existing.Length)]
                a <- HashMapAdaptive.remove key a
                o <- HashMapOkasaki.remove key o
                f <- FdaMap.remove key f
                h <- HamtMap.remove key h
        adaptiveDst <- a
        okasakiDst <- o
        fdaDst <- f
        hamtDst <- h
        fdaDelta <- FdaDelta.compute fdaBase fdaDst
        hamtDelta <- HamtDelta.compute hamtBase hamtDst

    [<Benchmark>]
    member x.HashMapOkasaki_computeDelta() = HashMapOkasaki.computeDelta okasakiBase okasakiDst
    [<Benchmark>]
    member x.HashMapAdaptiveOld_computeDelta() = HashMapAdaptive.computeDelta adaptiveBase adaptiveDst
    [<Benchmark(Baseline = true)>]
    member x.FDA_computeDelta() = FdaDelta.compute fdaBase fdaDst
    [<Benchmark>]
    member x.Hamt_computeDelta() = HamtDelta.compute hamtBase hamtDst

[<MemoryDiagnoser>]
type ApplyDeltaBenchmark() =
    [<DefaultValue; Params(10, 100, 1000, 10000, 100000)>]
    val mutable public N : int

    let mutable fdaBase = FdaMap.empty
    let mutable hamtBase = HamtMap.empty
    let mutable fdaDelta = FSharp.Data.Adaptive.HashMapDelta.empty
    let mutable hamtDelta = Hamt.Adaptive.HashMapDelta.empty

    [<GlobalSetup>]
    member x.Setup() =
        let i = Instance.create x.N
        fdaBase <- i.fda
        hamtBase <- i.hamt
        let mutable f = i.fda
        let mutable h = i.hamt
        let rand = System.Random(42)
        for _ in 1 .. 10 do
            if rand.NextDouble() > 0.5 then
                let key = i.nonExisting.[rand.Next(i.nonExisting.Length)]
                f <- FdaMap.add key key f
                h <- HamtMap.add key key h
            else
                let key = i.existing.[rand.Next(i.existing.Length)]
                f <- FdaMap.remove key f
                h <- HamtMap.remove key h
        fdaDelta <- FdaDelta.compute fdaBase f
        hamtDelta <- HamtDelta.compute hamtBase h

    [<Benchmark(Baseline = true)>]
    member x.FDA_applyDelta() = FdaDelta.apply fdaBase fdaDelta
    [<Benchmark>]
    member x.Hamt_applyDelta() = HamtDelta.apply hamtBase hamtDelta
