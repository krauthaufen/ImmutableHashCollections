namespace ImmutableHashCollections.Benchmarks

open BenchmarkDotNet.Attributes

// FDA's HashSet / HashMap against the trie in HamtCollections.
//
// What is varied, because each of these can hide or create a corner case:
//  * the keys: "dense" (random ints from a small range), "sparse" (random ints from the whole range),
//    "ascending" (0, 1, 2, ... processed in that order) and "string" (costly hash and equality)
//  * whether a key that is added, removed, altered or looked up exists
//  * for binary operations how the operands relate: "random" (independent, half of the keys in common),
//    "disjoint", "equal" (same content, built separately), "small" (N keys against 10) and
//    "edit" (the second operand is the first after 10 adds and removes, sharing its structure)
//
// All collections are built by single adds, not by ofArray, so no implementation gets a memory layout
// it would not have after a history of updates. Lookups use their own random order.
// The modules FdaOps and HamtOps must stay textually identical apart from the namespace they open.

/// Every function works on the whole key set and returns something cheap that depends on the result.
type PointOps =
    {
        add : unit -> int
        update : unit -> int
        remove : unit -> int
        removeMissing : unit -> int
        alter : unit -> int
        alterMissing : unit -> int
        lookupHit : unit -> int
        lookupMiss : unit -> int
        ofArray : unit -> int
        toArray : unit -> int
        fold : unit -> int
        enumerate : unit -> int
        keys : unit -> int
    }

type BinaryOps =
    {
        setUnion : unit -> int
        setIntersect : unit -> int
        setDifference : unit -> int
        setXor : unit -> int
        setComputeDelta : unit -> int
        setApplyDelta : unit -> int
        setEquals : unit -> int
        setSubset : unit -> int
        setOverlaps : unit -> int
        countingComputeDelta : unit -> int
        countingApplyDelta : unit -> int
        deltaCombine : unit -> int
        mapUnion : unit -> int
        mapUnionWith : unit -> int
        mapChoose2 : unit -> int
        mapMap2 : unit -> int
        mapIntersect : unit -> int
        mapComputeDelta : unit -> int
        mapApplyDelta : unit -> int
        mapEquals : unit -> int
    }

type UnaryOps =
    {
        setAdd : unit -> int
        setRemove : unit -> int
        setContains : unit -> int
        setOfArray : unit -> int
        setOfList : unit -> int
        setOfSeq : unit -> int
        setToArray : unit -> int
        setToList : unit -> int
        setIter : unit -> int
        setExists : unit -> int
        setForall : unit -> int
        setFilter : unit -> int
        setFilterAll : unit -> int
        setFilterFew : unit -> int
        setChoose : unit -> int
        setMap : unit -> int
        setCollect : unit -> int
        setHash : unit -> int
        setUnionMany : unit -> int
        mapMap : unit -> int
        mapChoose : unit -> int
        mapFilter : unit -> int
        mapFilterAll : unit -> int
        mapFilterFew : unit -> int
        mapIter : unit -> int
        mapExists : unit -> int
        mapForall : unit -> int
        mapToList : unit -> int
        mapToSeq : unit -> int
        mapToValueArray : unit -> int
        mapOfList : unit -> int
        mapOfSeq : unit -> int
        mapHash : unit -> int
        mapUnionMany : unit -> int
        mapDeltaCombine : unit -> int
        countingAdd : unit -> int
        countingAddExisting : unit -> int
        countingRemove : unit -> int
        countingUnion : unit -> int
    }

/// The parameter values; the environment variables BENCH_N, BENCH_KEYS and BENCH_SCENARIOS (comma separated) narrow them.
module BenchParams =
    let private env (name : string) (defaults : string[]) =
        match System.Environment.GetEnvironmentVariable name with
        | null | "" -> defaults
        | v -> v.Split(',')
    let sizes = env "BENCH_N" [| "10"; "1000"; "100000" |] |> Array.map int
    let keys = env "BENCH_KEYS" [| "dense"; "sparse"; "ascending"; "string" |]
    let scenarios = env "BENCH_SCENARIOS" [| "random"; "disjoint"; "equal"; "small"; "edit" |]

module Keys =
    let private shuffle (rand : System.Random) (arr : 'T[]) =
        let arr = Array.copy arr
        for i in arr.Length - 1 .. -1 .. 1 do
            let j = rand.Next(i + 1)
            let t = arr.[i]
            arr.[i] <- arr.[j]
            arr.[j] <- t
        arr

    /// 2 * n distinct ints: the first n exist, the other n do not.
    let ints (kind : string) (n : int) : int[] * int[] =
        let rand = System.Random(1234567 + n)
        let all =
            match kind with
            | "ascending" ->
                Array.init (2 * n) id
            | "dense" ->
                shuffle rand (Array.init (4 * n) id) |> Array.take (2 * n)
            | _ ->
                let set = System.Collections.Generic.HashSet<int>()
                while set.Count < 2 * n do set.Add(rand.Next(System.Int32.MinValue, System.Int32.MaxValue)) |> ignore
                Seq.toArray set
        Array.sub all 0 n, Array.sub all n n

    /// The order in which keys are looked up: as given for ascending keys, random otherwise.
    let lookupOrder (kind : string) (keys : 'K[]) =
        if kind = "ascending" then keys else shuffle (System.Random(99)) keys

    /// The second operand (or the edits leading to it) of a binary operation.
    let operand (kind : string) (scenario : string) (existing : 'K[]) (missing : 'K[]) : 'K[] * struct('K * bool)[] =
        let n = existing.Length
        let every (step : int) (offset : int) (arr : 'K[]) = arr |> Array.indexed |> Array.filter (fun (i, _) -> i % step = offset) |> Array.map snd
        match scenario with
        | "random" -> Array.append (every 2 0 existing) (every 2 1 missing), null
        | "disjoint" -> missing, null
        | "equal" -> (if kind = "ascending" then existing else Array.rev existing), null
        | "small" -> Array.append (Array.sub existing (n / 2) (min 5 n)) (Array.sub missing (n / 2) (min 5 n)), null
        | "edit" ->
            let edits =
                Array.init 10 (fun i ->
                    let j = (i / 2 * 7919 + n / 3) % n
                    if i % 2 = 0 then struct(existing.[j], false) else struct(missing.[j], true)
                )
            null, edits
        | _ -> failwithf "unknown scenario %s" scenario

module FdaOps =
    open FSharp.Data.Adaptive
    open FSharp.Data.Traceable

    let point (existing : 'K[]) (missing : 'K[]) (hits : 'K[]) (misses : 'K[]) : PointOps =
        // built by single adds, the way a collection grows in practice
        let mutable map = HashMap.empty
        for k in existing do map <- HashMap.add k 1 map
        let map = map
        let pairs = existing |> Array.map (fun k -> k, 1)
        {
            add = fun () ->
                let mutable m = map
                for k in missing do m <- HashMap.add k 2 m
                m.Count
            update = fun () ->
                let mutable m = map
                for k in existing do m <- HashMap.add k 2 m
                m.Count
            remove = fun () ->
                let mutable m = map
                for k in existing do m <- HashMap.remove k m
                m.Count
            removeMissing = fun () ->
                let mutable m = map
                for k in missing do m <- HashMap.remove k m
                m.Count
            alter = fun () ->
                let mutable m = map
                for k in existing do m <- HashMap.alterV k (fun o -> match o with | ValueSome v -> ValueSome (v + 1) | ValueNone -> ValueNone) m
                m.Count
            alterMissing = fun () ->
                let mutable m = map
                for k in missing do m <- HashMap.alterV k (fun o -> match o with | ValueSome v -> ValueSome (v + 1) | ValueNone -> ValueSome 0) m
                m.Count
            lookupHit = fun () ->
                let mutable s = 0
                for k in hits do
                    match HashMap.tryFindV k map with
                    | ValueSome v -> s <- s + v
                    | ValueNone -> ()
                s
            lookupMiss = fun () ->
                let mutable s = 0
                for k in misses do
                    match HashMap.tryFindV k map with
                    | ValueSome v -> s <- s + v
                    | ValueNone -> ()
                s
            ofArray = fun () -> (HashMap.ofArray pairs).Count
            toArray = fun () -> (HashMap.toArray map).Length
            fold = fun () -> HashMap.fold (fun s _ v -> s + v) 0 map
            enumerate = fun () ->
                let mutable s = 0
                for (_, v) in map do s <- s + v
                s
            keys = fun () -> (HashMap.keys map).Count
        }

    let binary (a : 'K[]) (b : 'K[]) (edits : struct('K * bool)[]) : BinaryOps =
        let build (keys : 'K[]) =
            let mutable s = HashSet.empty
            let mutable m = HashMap.empty
            for k in keys do
                s <- HashSet.add k s
                m <- HashMap.add k 1 m
            s, m
        let sa, ma = build a
        let sb, mb =
            if isNull edits then
                build b
            else
                let mutable s = sa
                let mutable m = ma
                for struct(k, add) in edits do
                    if add then
                        s <- HashSet.add k s
                        m <- HashMap.add k 1 m
                    else
                        s <- HashSet.remove k s
                        m <- HashMap.remove k m
                s, m
        let sd = HashSet.computeDelta sa sb
        let md = HashMap.computeDelta ma mb
        let ca = CountingHashSet.ofHashSet sa
        let cb = CountingHashSet.ofHashSet sb
        {
            setUnion = fun () -> (HashSet.union sa sb).Count
            setIntersect = fun () -> (HashSet.intersect sa sb).Count
            setDifference = fun () -> (HashSet.difference sa sb).Count
            setXor = fun () -> (HashSet.xor sa sb).Count
            setComputeDelta = fun () -> (HashSet.computeDelta sa sb).Count
            setApplyDelta = fun () ->
                let (s, d) = HashSet.applyDelta sa sd
                s.Count + d.Count
            setEquals = fun () -> if HashSet.equals sa sb then 1 else 0
            setSubset = fun () -> if HashSet.isSubset sb sa then 1 else 0
            setOverlaps = fun () -> if HashSet.overlaps sa sb then 1 else 0
            countingComputeDelta = fun () -> (CountingHashSet.computeDelta ca cb).Count
            countingApplyDelta = fun () ->
                let (s, d) = CountingHashSet.applyDelta ca sd
                s.Count + d.Count
            deltaCombine = fun () -> (HashSetDelta.combine sd sd).Count
            mapUnion = fun () -> (HashMap.union ma mb).Count
            mapUnionWith = fun () -> (HashMap.unionWith (fun _ l r -> l + r) ma mb).Count
            mapChoose2 = fun () ->
                let res =
                    (ma, mb) ||> HashMap.choose2V (fun _ l r ->
                        match l with
                        | ValueSome l ->
                            match r with
                            | ValueSome r -> ValueSome (l + r)
                            | ValueNone -> ValueSome l
                        | ValueNone -> r
                    )
                res.Count
            mapMap2 = fun () -> (HashMap.map2V (fun _ (l : voption<int>) (r : voption<int>) -> l.IsSome && r.IsSome) ma mb).Count
            mapIntersect = fun () -> (HashMap.intersectWith (fun _ l r -> l + r) ma mb).Count
            mapComputeDelta = fun () -> (HashMap.computeDelta ma mb).Count
            mapApplyDelta = fun () ->
                let (m, d) = HashMap.applyDelta ma md
                m.Count + d.Count
            mapEquals = fun () -> if HashMap.equals ma mb then 1 else 0
        }

    let unary (existing : 'K[]) (missing : 'K[]) (hits : 'K[]) (sel : 'K -> int) : UnaryOps =
        let n = existing.Length
        let mutable map = HashMap.empty
        let mutable set = HashSet.empty
        for i in 0 .. n - 1 do
            map <- HashMap.add existing.[i] i map
            set <- HashSet.add existing.[i] set
        let map = map
        let set = set
        let pairs = existing |> Array.mapi (fun i k -> k, i)
        let pairList = Array.toList pairs
        let keyList = Array.toList existing
        // ten parts with every tenth key each
        let setParts =
            List.init 10 (fun p ->
                let mutable s = HashSet.empty
                for i in 0 .. n - 1 do
                    if i % 10 = p then s <- HashSet.add existing.[i] s
                s
            )
        let mapParts =
            List.init 10 (fun p ->
                let mutable m = HashMap.empty
                for i in 0 .. n - 1 do
                    if i % 10 = p then m <- HashMap.add existing.[i] i m
                m
            )
        // half of the keys replaced by missing ones
        let mutable map2 = map
        let mutable set2 = set
        for i in 0 .. n - 1 do
            if i % 2 = 0 then
                map2 <- HashMap.add missing.[i] i (HashMap.remove existing.[i] map2)
                set2 <- HashSet.add missing.[i] (HashSet.remove existing.[i] set2)
        let md1 = HashMap.computeDelta map map2
        let md2 = HashMap.computeDelta map2 map
        let counting = CountingHashSet.ofHashSet set
        let counting2 = CountingHashSet.ofHashSet set2
        {
            setAdd = fun () ->
                let mutable s = set
                for k in missing do s <- HashSet.add k s
                s.Count
            setRemove = fun () ->
                let mutable s = set
                for k in existing do s <- HashSet.remove k s
                s.Count
            setContains = fun () ->
                let mutable c = 0
                for k in hits do
                    if HashSet.contains k set then c <- c + 1
                c
            setOfArray = fun () -> (HashSet.ofArray existing).Count
            setOfList = fun () -> (HashSet.ofList keyList).Count
            setOfSeq = fun () -> (HashSet.ofSeq (Seq.map id existing)).Count
            setToArray = fun () -> (HashSet.toArray set).Length
            setToList = fun () -> (HashSet.toList set).Length
            setIter = fun () ->
                let mutable c = 0
                set |> HashSet.iter (fun k -> c <- c + sel k)
                c
            setExists = fun () -> if HashSet.exists (fun k -> sel k < 0) set then 1 else 0
            setForall = fun () -> if HashSet.forall (fun k -> sel k >= 0) set then 1 else 0
            setFilter = fun () -> (HashSet.filter (fun k -> sel k % 2 = 0) set).Count
            setFilterAll = fun () -> (HashSet.filter (fun k -> sel k >= 0) set).Count
            setFilterFew = fun () -> (HashSet.filter (fun k -> sel k % 64 <> 0) set).Count
            setChoose = fun () -> (HashSet.choose (fun k -> if sel k % 2 = 0 then Some (sel k) else None) set).Count
            setMap = fun () -> (HashSet.map (fun k -> sel k) set).Count
            setCollect = fun () -> (HashSet.collect (fun k -> HashSet.single (sel k)) set).Count
            setHash = fun () -> set.GetHashCode() &&& 1
            setUnionMany = fun () -> (HashSet.unionMany setParts).Count
            mapMap = fun () -> (HashMap.map (fun _ v -> v + 1) map).Count
            mapChoose = fun () -> (HashMap.choose (fun _ v -> if v % 2 = 0 then Some (v + 1) else None) map).Count
            mapFilter = fun () -> (HashMap.filter (fun _ v -> v % 2 = 0) map).Count
            mapFilterAll = fun () -> (HashMap.filter (fun _ v -> v >= 0) map).Count
            mapFilterFew = fun () -> (HashMap.filter (fun _ v -> v % 64 <> 0) map).Count
            mapIter = fun () ->
                let mutable c = 0
                map |> HashMap.iter (fun _ v -> c <- c + v)
                c
            mapExists = fun () -> if HashMap.exists (fun _ v -> v < 0) map then 1 else 0
            mapForall = fun () -> if HashMap.forall (fun _ v -> v >= 0) map then 1 else 0
            mapToList = fun () -> (HashMap.toList map).Length
            mapToSeq = fun () ->
                let mutable c = 0
                for (_, v) in HashMap.toSeq map do c <- c + v
                c
            mapToValueArray = fun () -> (HashMap.toValueArray map).Length
            mapOfList = fun () -> (HashMap.ofList pairList).Count
            mapOfSeq = fun () -> (HashMap.ofSeq (Seq.map id pairs)).Count
            mapHash = fun () -> map.GetHashCode() &&& 1
            mapUnionMany = fun () -> (HashMap.unionMany mapParts).Count
            mapDeltaCombine = fun () -> (HashMapDelta.combine md1 md2).Count
            countingAdd = fun () ->
                let mutable s = counting
                for k in missing do s <- CountingHashSet.add k s
                s.Count
            countingAddExisting = fun () ->
                let mutable s = counting
                for k in existing do s <- CountingHashSet.add k s
                s.Count
            countingRemove = fun () ->
                let mutable s = counting
                for k in existing do s <- CountingHashSet.remove k s
                s.Count
            countingUnion = fun () -> (CountingHashSet.union counting counting2).Count
        }

module HamtOps =
    open Hamt.Adaptive
    open Hamt.Traceable

    let point (existing : 'K[]) (missing : 'K[]) (hits : 'K[]) (misses : 'K[]) : PointOps =
        // built by single adds, the way a collection grows in practice
        let mutable map = HashMap.empty
        for k in existing do map <- HashMap.add k 1 map
        let map = map
        let pairs = existing |> Array.map (fun k -> k, 1)
        {
            add = fun () ->
                let mutable m = map
                for k in missing do m <- HashMap.add k 2 m
                m.Count
            update = fun () ->
                let mutable m = map
                for k in existing do m <- HashMap.add k 2 m
                m.Count
            remove = fun () ->
                let mutable m = map
                for k in existing do m <- HashMap.remove k m
                m.Count
            removeMissing = fun () ->
                let mutable m = map
                for k in missing do m <- HashMap.remove k m
                m.Count
            alter = fun () ->
                let mutable m = map
                for k in existing do m <- HashMap.alterV k (fun o -> match o with | ValueSome v -> ValueSome (v + 1) | ValueNone -> ValueNone) m
                m.Count
            alterMissing = fun () ->
                let mutable m = map
                for k in missing do m <- HashMap.alterV k (fun o -> match o with | ValueSome v -> ValueSome (v + 1) | ValueNone -> ValueSome 0) m
                m.Count
            lookupHit = fun () ->
                let mutable s = 0
                for k in hits do
                    match HashMap.tryFindV k map with
                    | ValueSome v -> s <- s + v
                    | ValueNone -> ()
                s
            lookupMiss = fun () ->
                let mutable s = 0
                for k in misses do
                    match HashMap.tryFindV k map with
                    | ValueSome v -> s <- s + v
                    | ValueNone -> ()
                s
            ofArray = fun () -> (HashMap.ofArray pairs).Count
            toArray = fun () -> (HashMap.toArray map).Length
            fold = fun () -> HashMap.fold (fun s _ v -> s + v) 0 map
            enumerate = fun () ->
                let mutable s = 0
                for (_, v) in map do s <- s + v
                s
            keys = fun () -> (HashMap.keys map).Count
        }

    let binary (a : 'K[]) (b : 'K[]) (edits : struct('K * bool)[]) : BinaryOps =
        let build (keys : 'K[]) =
            let mutable s = HashSet.empty
            let mutable m = HashMap.empty
            for k in keys do
                s <- HashSet.add k s
                m <- HashMap.add k 1 m
            s, m
        let sa, ma = build a
        let sb, mb =
            if isNull edits then
                build b
            else
                let mutable s = sa
                let mutable m = ma
                for struct(k, add) in edits do
                    if add then
                        s <- HashSet.add k s
                        m <- HashMap.add k 1 m
                    else
                        s <- HashSet.remove k s
                        m <- HashMap.remove k m
                s, m
        let sd = HashSet.computeDelta sa sb
        let md = HashMap.computeDelta ma mb
        let ca = CountingHashSet.ofHashSet sa
        let cb = CountingHashSet.ofHashSet sb
        {
            setUnion = fun () -> (HashSet.union sa sb).Count
            setIntersect = fun () -> (HashSet.intersect sa sb).Count
            setDifference = fun () -> (HashSet.difference sa sb).Count
            setXor = fun () -> (HashSet.xor sa sb).Count
            setComputeDelta = fun () -> (HashSet.computeDelta sa sb).Count
            setApplyDelta = fun () ->
                let (s, d) = HashSet.applyDelta sa sd
                s.Count + d.Count
            setEquals = fun () -> if HashSet.equals sa sb then 1 else 0
            setSubset = fun () -> if HashSet.isSubset sb sa then 1 else 0
            setOverlaps = fun () -> if HashSet.overlaps sa sb then 1 else 0
            countingComputeDelta = fun () -> (CountingHashSet.computeDelta ca cb).Count
            countingApplyDelta = fun () ->
                let (s, d) = CountingHashSet.applyDelta ca sd
                s.Count + d.Count
            deltaCombine = fun () -> (HashSetDelta.combine sd sd).Count
            mapUnion = fun () -> (HashMap.union ma mb).Count
            mapUnionWith = fun () -> (HashMap.unionWith (fun _ l r -> l + r) ma mb).Count
            mapChoose2 = fun () ->
                let res =
                    (ma, mb) ||> HashMap.choose2V (fun _ l r ->
                        match l with
                        | ValueSome l ->
                            match r with
                            | ValueSome r -> ValueSome (l + r)
                            | ValueNone -> ValueSome l
                        | ValueNone -> r
                    )
                res.Count
            mapMap2 = fun () -> (HashMap.map2V (fun _ (l : voption<int>) (r : voption<int>) -> l.IsSome && r.IsSome) ma mb).Count
            mapIntersect = fun () -> (HashMap.intersectWith (fun _ l r -> l + r) ma mb).Count
            mapComputeDelta = fun () -> (HashMap.computeDelta ma mb).Count
            mapApplyDelta = fun () ->
                let (m, d) = HashMap.applyDelta ma md
                m.Count + d.Count
            mapEquals = fun () -> if HashMap.equals ma mb then 1 else 0
        }

    let unary (existing : 'K[]) (missing : 'K[]) (hits : 'K[]) (sel : 'K -> int) : UnaryOps =
        let n = existing.Length
        let mutable map = HashMap.empty
        let mutable set = HashSet.empty
        for i in 0 .. n - 1 do
            map <- HashMap.add existing.[i] i map
            set <- HashSet.add existing.[i] set
        let map = map
        let set = set
        let pairs = existing |> Array.mapi (fun i k -> k, i)
        let pairList = Array.toList pairs
        let keyList = Array.toList existing
        // ten parts with every tenth key each
        let setParts =
            List.init 10 (fun p ->
                let mutable s = HashSet.empty
                for i in 0 .. n - 1 do
                    if i % 10 = p then s <- HashSet.add existing.[i] s
                s
            )
        let mapParts =
            List.init 10 (fun p ->
                let mutable m = HashMap.empty
                for i in 0 .. n - 1 do
                    if i % 10 = p then m <- HashMap.add existing.[i] i m
                m
            )
        // half of the keys replaced by missing ones
        let mutable map2 = map
        let mutable set2 = set
        for i in 0 .. n - 1 do
            if i % 2 = 0 then
                map2 <- HashMap.add missing.[i] i (HashMap.remove existing.[i] map2)
                set2 <- HashSet.add missing.[i] (HashSet.remove existing.[i] set2)
        let md1 = HashMap.computeDelta map map2
        let md2 = HashMap.computeDelta map2 map
        let counting = CountingHashSet.ofHashSet set
        let counting2 = CountingHashSet.ofHashSet set2
        {
            setAdd = fun () ->
                let mutable s = set
                for k in missing do s <- HashSet.add k s
                s.Count
            setRemove = fun () ->
                let mutable s = set
                for k in existing do s <- HashSet.remove k s
                s.Count
            setContains = fun () ->
                let mutable c = 0
                for k in hits do
                    if HashSet.contains k set then c <- c + 1
                c
            setOfArray = fun () -> (HashSet.ofArray existing).Count
            setOfList = fun () -> (HashSet.ofList keyList).Count
            setOfSeq = fun () -> (HashSet.ofSeq (Seq.map id existing)).Count
            setToArray = fun () -> (HashSet.toArray set).Length
            setToList = fun () -> (HashSet.toList set).Length
            setIter = fun () ->
                let mutable c = 0
                set |> HashSet.iter (fun k -> c <- c + sel k)
                c
            setExists = fun () -> if HashSet.exists (fun k -> sel k < 0) set then 1 else 0
            setForall = fun () -> if HashSet.forall (fun k -> sel k >= 0) set then 1 else 0
            setFilter = fun () -> (HashSet.filter (fun k -> sel k % 2 = 0) set).Count
            setFilterAll = fun () -> (HashSet.filter (fun k -> sel k >= 0) set).Count
            setFilterFew = fun () -> (HashSet.filter (fun k -> sel k % 64 <> 0) set).Count
            setChoose = fun () -> (HashSet.choose (fun k -> if sel k % 2 = 0 then Some (sel k) else None) set).Count
            setMap = fun () -> (HashSet.map (fun k -> sel k) set).Count
            setCollect = fun () -> (HashSet.collect (fun k -> HashSet.single (sel k)) set).Count
            setHash = fun () -> set.GetHashCode() &&& 1
            setUnionMany = fun () -> (HashSet.unionMany setParts).Count
            mapMap = fun () -> (HashMap.map (fun _ v -> v + 1) map).Count
            mapChoose = fun () -> (HashMap.choose (fun _ v -> if v % 2 = 0 then Some (v + 1) else None) map).Count
            mapFilter = fun () -> (HashMap.filter (fun _ v -> v % 2 = 0) map).Count
            mapFilterAll = fun () -> (HashMap.filter (fun _ v -> v >= 0) map).Count
            mapFilterFew = fun () -> (HashMap.filter (fun _ v -> v % 64 <> 0) map).Count
            mapIter = fun () ->
                let mutable c = 0
                map |> HashMap.iter (fun _ v -> c <- c + v)
                c
            mapExists = fun () -> if HashMap.exists (fun _ v -> v < 0) map then 1 else 0
            mapForall = fun () -> if HashMap.forall (fun _ v -> v >= 0) map then 1 else 0
            mapToList = fun () -> (HashMap.toList map).Length
            mapToSeq = fun () ->
                let mutable c = 0
                for (_, v) in HashMap.toSeq map do c <- c + v
                c
            mapToValueArray = fun () -> (HashMap.toValueArray map).Length
            mapOfList = fun () -> (HashMap.ofList pairList).Count
            mapOfSeq = fun () -> (HashMap.ofSeq (Seq.map id pairs)).Count
            mapHash = fun () -> map.GetHashCode() &&& 1
            mapUnionMany = fun () -> (HashMap.unionMany mapParts).Count
            mapDeltaCombine = fun () -> (HashMapDelta.combine md1 md2).Count
            countingAdd = fun () ->
                let mutable s = counting
                for k in missing do s <- CountingHashSet.add k s
                s.Count
            countingAddExisting = fun () ->
                let mutable s = counting
                for k in existing do s <- CountingHashSet.add k s
                s.Count
            countingRemove = fun () ->
                let mutable s = counting
                for k in existing do s <- CountingHashSet.remove k s
                s.Count
            countingUnion = fun () -> (CountingHashSet.union counting counting2).Count
        }

[<MemoryDiagnoser>]
type PointBenchmark() =
    [<DefaultValue; ParamsSource("Sizes")>]
    val mutable public N : int

    [<DefaultValue; ParamsSource("KeyKinds")>]
    val mutable public Keys : string

    member x.Sizes = BenchParams.sizes
    member x.KeyKinds = BenchParams.keys

    let mutable fda = Unchecked.defaultof<PointOps>
    let mutable hamt = Unchecked.defaultof<PointOps>

    [<GlobalSetup>]
    member x.Setup() =
        let (existing, missing) = Keys.ints x.Keys x.N
        if x.Keys = "string" then
            let str (k : int) = "key" + string k
            let e = Array.map str existing
            let m = Array.map str missing
            let hits = Keys.lookupOrder x.Keys e
            let misses = Keys.lookupOrder x.Keys m
            fda <- FdaOps.point e m hits misses
            hamt <- HamtOps.point e m hits misses
        else
            let hits = Keys.lookupOrder x.Keys existing
            let misses = Keys.lookupOrder x.Keys missing
            fda <- FdaOps.point existing missing hits misses
            hamt <- HamtOps.point existing missing hits misses
        let check (name : string) (a : unit -> int) (b : unit -> int) =
            if a () <> b () then failwithf "%s differs for %s, N = %d" name x.Keys x.N
        check "add" fda.add hamt.add
        check "update" fda.update hamt.update
        check "remove" fda.remove hamt.remove
        check "removeMissing" fda.removeMissing hamt.removeMissing
        check "alter" fda.alter hamt.alter
        check "alterMissing" fda.alterMissing hamt.alterMissing
        check "lookupHit" fda.lookupHit hamt.lookupHit
        check "lookupMiss" fda.lookupMiss hamt.lookupMiss
        check "ofArray" fda.ofArray hamt.ofArray
        check "toArray" fda.toArray hamt.toArray
        check "fold" fda.fold hamt.fold
        check "enumerate" fda.enumerate hamt.enumerate
        check "keys" fda.keys hamt.keys
    [<Benchmark>]
    member x.FDA_add() = fda.add ()
    [<Benchmark>]
    member x.Hamt_add() = hamt.add ()
    [<Benchmark>]
    member x.FDA_update() = fda.update ()
    [<Benchmark>]
    member x.Hamt_update() = hamt.update ()
    [<Benchmark>]
    member x.FDA_remove() = fda.remove ()
    [<Benchmark>]
    member x.Hamt_remove() = hamt.remove ()
    [<Benchmark>]
    member x.FDA_removeMissing() = fda.removeMissing ()
    [<Benchmark>]
    member x.Hamt_removeMissing() = hamt.removeMissing ()
    [<Benchmark>]
    member x.FDA_alter() = fda.alter ()
    [<Benchmark>]
    member x.Hamt_alter() = hamt.alter ()
    [<Benchmark>]
    member x.FDA_alterMissing() = fda.alterMissing ()
    [<Benchmark>]
    member x.Hamt_alterMissing() = hamt.alterMissing ()
    [<Benchmark>]
    member x.FDA_lookupHit() = fda.lookupHit ()
    [<Benchmark>]
    member x.Hamt_lookupHit() = hamt.lookupHit ()
    [<Benchmark>]
    member x.FDA_lookupMiss() = fda.lookupMiss ()
    [<Benchmark>]
    member x.Hamt_lookupMiss() = hamt.lookupMiss ()
    [<Benchmark>]
    member x.FDA_ofArray() = fda.ofArray ()
    [<Benchmark>]
    member x.Hamt_ofArray() = hamt.ofArray ()
    [<Benchmark>]
    member x.FDA_toArray() = fda.toArray ()
    [<Benchmark>]
    member x.Hamt_toArray() = hamt.toArray ()
    [<Benchmark>]
    member x.FDA_fold() = fda.fold ()
    [<Benchmark>]
    member x.Hamt_fold() = hamt.fold ()
    [<Benchmark>]
    member x.FDA_enumerate() = fda.enumerate ()
    [<Benchmark>]
    member x.Hamt_enumerate() = hamt.enumerate ()
    [<Benchmark>]
    member x.FDA_keys() = fda.keys ()
    [<Benchmark>]
    member x.Hamt_keys() = hamt.keys ()

[<MemoryDiagnoser>]
type BinaryBenchmark() =
    [<DefaultValue; ParamsSource("Sizes")>]
    val mutable public N : int

    [<DefaultValue; ParamsSource("KeyKinds")>]
    val mutable public Keys : string

    [<DefaultValue; ParamsSource("Scenarios")>]
    val mutable public Scenario : string

    member x.Sizes = BenchParams.sizes
    member x.KeyKinds = BenchParams.keys
    member x.Scenarios = BenchParams.scenarios

    let mutable fda = Unchecked.defaultof<BinaryOps>
    let mutable hamt = Unchecked.defaultof<BinaryOps>

    [<GlobalSetup>]
    member x.Setup() =
        let (existing, missing) = Keys.ints x.Keys x.N
        if x.Keys = "string" then
            let str (k : int) = "key" + string k
            let e = Array.map str existing
            let m = Array.map str missing
            let (b, edits) = Keys.operand x.Keys x.Scenario e m
            fda <- FdaOps.binary e b edits
            hamt <- HamtOps.binary e b edits
        else
            let (b, edits) = Keys.operand x.Keys x.Scenario existing missing
            fda <- FdaOps.binary existing b edits
            hamt <- HamtOps.binary existing b edits
        let check (name : string) (a : unit -> int) (b : unit -> int) =
            if a () <> b () then failwithf "%s differs for %s, %s, N = %d" name x.Keys x.Scenario x.N
        check "setUnion" fda.setUnion hamt.setUnion
        check "setIntersect" fda.setIntersect hamt.setIntersect
        check "setDifference" fda.setDifference hamt.setDifference
        check "setXor" fda.setXor hamt.setXor
        check "setComputeDelta" fda.setComputeDelta hamt.setComputeDelta
        check "setApplyDelta" fda.setApplyDelta hamt.setApplyDelta
        check "setEquals" fda.setEquals hamt.setEquals
        check "setSubset" fda.setSubset hamt.setSubset
        check "setOverlaps" fda.setOverlaps hamt.setOverlaps
        check "countingComputeDelta" fda.countingComputeDelta hamt.countingComputeDelta
        check "countingApplyDelta" fda.countingApplyDelta hamt.countingApplyDelta
        check "deltaCombine" fda.deltaCombine hamt.deltaCombine
        check "mapUnion" fda.mapUnion hamt.mapUnion
        check "mapUnionWith" fda.mapUnionWith hamt.mapUnionWith
        check "mapChoose2" fda.mapChoose2 hamt.mapChoose2
        check "mapMap2" fda.mapMap2 hamt.mapMap2
        check "mapIntersect" fda.mapIntersect hamt.mapIntersect
        check "mapComputeDelta" fda.mapComputeDelta hamt.mapComputeDelta
        check "mapApplyDelta" fda.mapApplyDelta hamt.mapApplyDelta
        check "mapEquals" fda.mapEquals hamt.mapEquals
    [<Benchmark>]
    member x.FDA_setUnion() = fda.setUnion ()
    [<Benchmark>]
    member x.Hamt_setUnion() = hamt.setUnion ()
    [<Benchmark>]
    member x.FDA_setIntersect() = fda.setIntersect ()
    [<Benchmark>]
    member x.Hamt_setIntersect() = hamt.setIntersect ()
    [<Benchmark>]
    member x.FDA_setDifference() = fda.setDifference ()
    [<Benchmark>]
    member x.Hamt_setDifference() = hamt.setDifference ()
    [<Benchmark>]
    member x.FDA_setXor() = fda.setXor ()
    [<Benchmark>]
    member x.Hamt_setXor() = hamt.setXor ()
    [<Benchmark>]
    member x.FDA_setComputeDelta() = fda.setComputeDelta ()
    [<Benchmark>]
    member x.Hamt_setComputeDelta() = hamt.setComputeDelta ()
    [<Benchmark>]
    member x.FDA_setApplyDelta() = fda.setApplyDelta ()
    [<Benchmark>]
    member x.Hamt_setApplyDelta() = hamt.setApplyDelta ()
    [<Benchmark>]
    member x.FDA_setEquals() = fda.setEquals ()
    [<Benchmark>]
    member x.Hamt_setEquals() = hamt.setEquals ()
    [<Benchmark>]
    member x.FDA_setSubset() = fda.setSubset ()
    [<Benchmark>]
    member x.Hamt_setSubset() = hamt.setSubset ()
    [<Benchmark>]
    member x.FDA_setOverlaps() = fda.setOverlaps ()
    [<Benchmark>]
    member x.Hamt_setOverlaps() = hamt.setOverlaps ()
    [<Benchmark>]
    member x.FDA_countingComputeDelta() = fda.countingComputeDelta ()
    [<Benchmark>]
    member x.Hamt_countingComputeDelta() = hamt.countingComputeDelta ()
    [<Benchmark>]
    member x.FDA_countingApplyDelta() = fda.countingApplyDelta ()
    [<Benchmark>]
    member x.Hamt_countingApplyDelta() = hamt.countingApplyDelta ()
    [<Benchmark>]
    member x.FDA_deltaCombine() = fda.deltaCombine ()
    [<Benchmark>]
    member x.Hamt_deltaCombine() = hamt.deltaCombine ()
    [<Benchmark>]
    member x.FDA_mapUnion() = fda.mapUnion ()
    [<Benchmark>]
    member x.Hamt_mapUnion() = hamt.mapUnion ()
    [<Benchmark>]
    member x.FDA_mapUnionWith() = fda.mapUnionWith ()
    [<Benchmark>]
    member x.Hamt_mapUnionWith() = hamt.mapUnionWith ()
    [<Benchmark>]
    member x.FDA_mapChoose2() = fda.mapChoose2 ()
    [<Benchmark>]
    member x.Hamt_mapChoose2() = hamt.mapChoose2 ()
    [<Benchmark>]
    member x.FDA_mapMap2() = fda.mapMap2 ()
    [<Benchmark>]
    member x.Hamt_mapMap2() = hamt.mapMap2 ()
    [<Benchmark>]
    member x.FDA_mapIntersect() = fda.mapIntersect ()
    [<Benchmark>]
    member x.Hamt_mapIntersect() = hamt.mapIntersect ()
    [<Benchmark>]
    member x.FDA_mapComputeDelta() = fda.mapComputeDelta ()
    [<Benchmark>]
    member x.Hamt_mapComputeDelta() = hamt.mapComputeDelta ()
    [<Benchmark>]
    member x.FDA_mapApplyDelta() = fda.mapApplyDelta ()
    [<Benchmark>]
    member x.Hamt_mapApplyDelta() = hamt.mapApplyDelta ()
    [<Benchmark>]
    member x.FDA_mapEquals() = fda.mapEquals ()
    [<Benchmark>]
    member x.Hamt_mapEquals() = hamt.mapEquals ()

[<MemoryDiagnoser>]
type UnaryBenchmark() =
    [<DefaultValue; ParamsSource("Sizes")>]
    val mutable public N : int

    [<DefaultValue; ParamsSource("KeyKinds")>]
    val mutable public Keys : string

    member x.Sizes = BenchParams.sizes
    member x.KeyKinds = BenchParams.keys

    let mutable fda = Unchecked.defaultof<UnaryOps>
    let mutable hamt = Unchecked.defaultof<UnaryOps>

    [<GlobalSetup>]
    member x.Setup() =
        let (existing, missing) = Keys.ints x.Keys x.N
        if x.Keys = "string" then
            let str (k : int) = "key" + string k
            let e = Array.map str existing
            let m = Array.map str missing
            let hits = Keys.lookupOrder x.Keys e
            let sel (s : string) = int s.[s.Length - 1]
            fda <- FdaOps.unary e m hits sel
            hamt <- HamtOps.unary e m hits sel
        else
            let hits = Keys.lookupOrder x.Keys existing
            let sel (k : int) = k &&& 0x7FFFFFFF
            fda <- FdaOps.unary existing missing hits sel
            hamt <- HamtOps.unary existing missing hits sel
        let check (name : string) (a : unit -> int) (b : unit -> int) =
            if a () <> b () then failwithf "%s differs for %s, N = %d" name x.Keys x.N
        check "setAdd" fda.setAdd hamt.setAdd
        check "setRemove" fda.setRemove hamt.setRemove
        check "setContains" fda.setContains hamt.setContains
        check "setOfArray" fda.setOfArray hamt.setOfArray
        check "setOfList" fda.setOfList hamt.setOfList
        check "setOfSeq" fda.setOfSeq hamt.setOfSeq
        check "setToArray" fda.setToArray hamt.setToArray
        check "setToList" fda.setToList hamt.setToList
        check "setIter" fda.setIter hamt.setIter
        check "setExists" fda.setExists hamt.setExists
        check "setForall" fda.setForall hamt.setForall
        check "setFilter" fda.setFilter hamt.setFilter
        check "setFilterAll" fda.setFilterAll hamt.setFilterAll
        check "setFilterFew" fda.setFilterFew hamt.setFilterFew
        check "setChoose" fda.setChoose hamt.setChoose
        check "setMap" fda.setMap hamt.setMap
        check "setCollect" fda.setCollect hamt.setCollect
        check "setUnionMany" fda.setUnionMany hamt.setUnionMany
        check "mapMap" fda.mapMap hamt.mapMap
        check "mapChoose" fda.mapChoose hamt.mapChoose
        check "mapFilter" fda.mapFilter hamt.mapFilter
        check "mapFilterAll" fda.mapFilterAll hamt.mapFilterAll
        check "mapFilterFew" fda.mapFilterFew hamt.mapFilterFew
        check "mapIter" fda.mapIter hamt.mapIter
        check "mapExists" fda.mapExists hamt.mapExists
        check "mapForall" fda.mapForall hamt.mapForall
        check "mapToList" fda.mapToList hamt.mapToList
        check "mapToSeq" fda.mapToSeq hamt.mapToSeq
        check "mapToValueArray" fda.mapToValueArray hamt.mapToValueArray
        check "mapOfList" fda.mapOfList hamt.mapOfList
        check "mapOfSeq" fda.mapOfSeq hamt.mapOfSeq
        check "mapUnionMany" fda.mapUnionMany hamt.mapUnionMany
        check "mapDeltaCombine" fda.mapDeltaCombine hamt.mapDeltaCombine
        check "countingAdd" fda.countingAdd hamt.countingAdd
        check "countingAddExisting" fda.countingAddExisting hamt.countingAddExisting
        check "countingRemove" fda.countingRemove hamt.countingRemove
        check "countingUnion" fda.countingUnion hamt.countingUnion
    [<Benchmark>]
    member x.FDA_setAdd() = fda.setAdd ()
    [<Benchmark>]
    member x.Hamt_setAdd() = hamt.setAdd ()
    [<Benchmark>]
    member x.FDA_setRemove() = fda.setRemove ()
    [<Benchmark>]
    member x.Hamt_setRemove() = hamt.setRemove ()
    [<Benchmark>]
    member x.FDA_setContains() = fda.setContains ()
    [<Benchmark>]
    member x.Hamt_setContains() = hamt.setContains ()
    [<Benchmark>]
    member x.FDA_setOfArray() = fda.setOfArray ()
    [<Benchmark>]
    member x.Hamt_setOfArray() = hamt.setOfArray ()
    [<Benchmark>]
    member x.FDA_setOfList() = fda.setOfList ()
    [<Benchmark>]
    member x.Hamt_setOfList() = hamt.setOfList ()
    [<Benchmark>]
    member x.FDA_setOfSeq() = fda.setOfSeq ()
    [<Benchmark>]
    member x.Hamt_setOfSeq() = hamt.setOfSeq ()
    [<Benchmark>]
    member x.FDA_setToArray() = fda.setToArray ()
    [<Benchmark>]
    member x.Hamt_setToArray() = hamt.setToArray ()
    [<Benchmark>]
    member x.FDA_setToList() = fda.setToList ()
    [<Benchmark>]
    member x.Hamt_setToList() = hamt.setToList ()
    [<Benchmark>]
    member x.FDA_setIter() = fda.setIter ()
    [<Benchmark>]
    member x.Hamt_setIter() = hamt.setIter ()
    [<Benchmark>]
    member x.FDA_setExists() = fda.setExists ()
    [<Benchmark>]
    member x.Hamt_setExists() = hamt.setExists ()
    [<Benchmark>]
    member x.FDA_setForall() = fda.setForall ()
    [<Benchmark>]
    member x.Hamt_setForall() = hamt.setForall ()
    [<Benchmark>]
    member x.FDA_setFilter() = fda.setFilter ()
    [<Benchmark>]
    member x.Hamt_setFilter() = hamt.setFilter ()
    [<Benchmark>]
    member x.FDA_setFilterAll() = fda.setFilterAll ()
    [<Benchmark>]
    member x.Hamt_setFilterAll() = hamt.setFilterAll ()
    [<Benchmark>]
    member x.FDA_setFilterFew() = fda.setFilterFew ()
    [<Benchmark>]
    member x.Hamt_setFilterFew() = hamt.setFilterFew ()
    [<Benchmark>]
    member x.FDA_setChoose() = fda.setChoose ()
    [<Benchmark>]
    member x.Hamt_setChoose() = hamt.setChoose ()
    [<Benchmark>]
    member x.FDA_setMap() = fda.setMap ()
    [<Benchmark>]
    member x.Hamt_setMap() = hamt.setMap ()
    [<Benchmark>]
    member x.FDA_setCollect() = fda.setCollect ()
    [<Benchmark>]
    member x.Hamt_setCollect() = hamt.setCollect ()
    [<Benchmark>]
    member x.FDA_setHash() = fda.setHash ()
    [<Benchmark>]
    member x.Hamt_setHash() = hamt.setHash ()
    [<Benchmark>]
    member x.FDA_setUnionMany() = fda.setUnionMany ()
    [<Benchmark>]
    member x.Hamt_setUnionMany() = hamt.setUnionMany ()
    [<Benchmark>]
    member x.FDA_mapMap() = fda.mapMap ()
    [<Benchmark>]
    member x.Hamt_mapMap() = hamt.mapMap ()
    [<Benchmark>]
    member x.FDA_mapChoose() = fda.mapChoose ()
    [<Benchmark>]
    member x.Hamt_mapChoose() = hamt.mapChoose ()
    [<Benchmark>]
    member x.FDA_mapFilter() = fda.mapFilter ()
    [<Benchmark>]
    member x.Hamt_mapFilter() = hamt.mapFilter ()
    [<Benchmark>]
    member x.FDA_mapFilterAll() = fda.mapFilterAll ()
    [<Benchmark>]
    member x.Hamt_mapFilterAll() = hamt.mapFilterAll ()
    [<Benchmark>]
    member x.FDA_mapFilterFew() = fda.mapFilterFew ()
    [<Benchmark>]
    member x.Hamt_mapFilterFew() = hamt.mapFilterFew ()
    [<Benchmark>]
    member x.FDA_mapIter() = fda.mapIter ()
    [<Benchmark>]
    member x.Hamt_mapIter() = hamt.mapIter ()
    [<Benchmark>]
    member x.FDA_mapExists() = fda.mapExists ()
    [<Benchmark>]
    member x.Hamt_mapExists() = hamt.mapExists ()
    [<Benchmark>]
    member x.FDA_mapForall() = fda.mapForall ()
    [<Benchmark>]
    member x.Hamt_mapForall() = hamt.mapForall ()
    [<Benchmark>]
    member x.FDA_mapToList() = fda.mapToList ()
    [<Benchmark>]
    member x.Hamt_mapToList() = hamt.mapToList ()
    [<Benchmark>]
    member x.FDA_mapToSeq() = fda.mapToSeq ()
    [<Benchmark>]
    member x.Hamt_mapToSeq() = hamt.mapToSeq ()
    [<Benchmark>]
    member x.FDA_mapToValueArray() = fda.mapToValueArray ()
    [<Benchmark>]
    member x.Hamt_mapToValueArray() = hamt.mapToValueArray ()
    [<Benchmark>]
    member x.FDA_mapOfList() = fda.mapOfList ()
    [<Benchmark>]
    member x.Hamt_mapOfList() = hamt.mapOfList ()
    [<Benchmark>]
    member x.FDA_mapOfSeq() = fda.mapOfSeq ()
    [<Benchmark>]
    member x.Hamt_mapOfSeq() = hamt.mapOfSeq ()
    [<Benchmark>]
    member x.FDA_mapHash() = fda.mapHash ()
    [<Benchmark>]
    member x.Hamt_mapHash() = hamt.mapHash ()
    [<Benchmark>]
    member x.FDA_mapUnionMany() = fda.mapUnionMany ()
    [<Benchmark>]
    member x.Hamt_mapUnionMany() = hamt.mapUnionMany ()
    [<Benchmark>]
    member x.FDA_mapDeltaCombine() = fda.mapDeltaCombine ()
    [<Benchmark>]
    member x.Hamt_mapDeltaCombine() = hamt.mapDeltaCombine ()
    [<Benchmark>]
    member x.FDA_countingAdd() = fda.countingAdd ()
    [<Benchmark>]
    member x.Hamt_countingAdd() = hamt.countingAdd ()
    [<Benchmark>]
    member x.FDA_countingAddExisting() = fda.countingAddExisting ()
    [<Benchmark>]
    member x.Hamt_countingAddExisting() = hamt.countingAddExisting ()
    [<Benchmark>]
    member x.FDA_countingRemove() = fda.countingRemove ()
    [<Benchmark>]
    member x.Hamt_countingRemove() = hamt.countingRemove ()
    [<Benchmark>]
    member x.FDA_countingUnion() = fda.countingUnion ()
    [<Benchmark>]
    member x.Hamt_countingUnion() = hamt.countingUnion ()
