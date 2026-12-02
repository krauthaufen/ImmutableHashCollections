module Invariants

open System
open System.Collections.Generic
open System.Numerics
open NUnit.Framework
open Hamt.Adaptive
open Hamt.Adaptive.HashImplementation

/// A key with few distinct hashes: `spread` distinct values, so tries get deep and buckets get filled.
/// A negative spread also varies the two highest hash bits, which the trie leaves to the buckets.
/// Without a spread the value is the hash, so close values share long paths.
[<CustomEquality; NoComparison>]
type Collide =
    { value : int; spread : int }
    override x.GetHashCode() =
        if x.spread = 0 then x.value
        elif x.spread > 0 then (x.value % x.spread) * 0x01000193
        else ((x.value &&& 3) <<< 30) ||| ((x.value >>> 2) % -x.spread) * 0x00010193
    override x.Equals o =
        match o with
        | :? Collide as o -> x.value = o.value
        | _ -> false

/// The hash the trie is organized by: the hash code rotated left by two bits.
let private trieHash (cmp : IEqualityComparer<'K>) (key : 'K) =
    let h = uint32 (cmp.GetHashCode key)
    (h <<< 2) ||| (h >>> 30)

/// Checks the node n, whose keys must have hashes h with h &&& mask = bits (what the path to n says about them).
/// Returns the bits set in any and in all of the hashes below n.
let rec private validate (cmp : IEqualityComparer<'K>) (isRoot : bool) (mask : uint32) (bits : uint32) (n : SetNode<'K>) : struct(uint32 * uint32) =
    if isNull n then failwith "null node"
    let keyCount = if isNull n.Keys then 0 else n.Keys.Length
    let childCount = if isNull n.Children then 0 else n.Children.Length
    if not (isNull n.Keys) && keyCount = 0 then failwith "empty key array"
    if not (isNull n.Children) && childCount = 0 then failwith "empty child array"
    let mutable any = 0u
    let mutable all = UInt32.MaxValue
    if n.DataMap = 0u && n.NodeMap = 0u then
        // a bucket: at least two keys whose hashes agree in the bits 2..31, which Head holds
        if childCount <> 0 then failwith "bucket with children"
        if n.Count <> keyCount then failwith "bad bucket count"
        if n.Count < 2 then failwithf "bucket with %d keys" n.Count
        if n.Head &&& 3u <> 0u then failwith "bucket head with low bits"
        for k in n.Keys do
            let h = trieHash cmp k
            if h &&& ~~~3u <> n.Head then failwith "bucket key with the wrong hash"
            if h &&& mask <> bits then failwith "bucket key below the wrong path"
            any <- any ||| h
            all <- all &&& h
        for i in 0 .. keyCount - 1 do
            for j in i + 1 .. keyCount - 1 do
                if cmp.Equals(n.Keys.[i], n.Keys.[j]) then failwith "duplicate key in bucket"
    else
        let shift = int (n.Head &&& 31u)
        if shift < 2 || shift > 27 || (shift - 2) % 5 <> 0 then failwithf "bad shift %d" shift
        // the bits from shift + 5 upwards: the prefix
        let prefixMask = uint32 (0xFFFFFFFFUL <<< (shift + 5))
        if n.Head <> ((n.Head &&& prefixMask) ||| uint32 shift) then failwith "head with bits between shift and prefix"
        let prefix = n.Head &&& prefixMask
        if n.DataMap &&& n.NodeMap <> 0u then failwith "slot used twice"
        if BitOperations.PopCount n.DataMap <> keyCount then failwith "DataMap does not match Keys"
        if BitOperations.PopCount n.NodeMap <> childCount then failwith "NodeMap does not match Children"
        if n.Count = 1 then
            // only as a root, at the top level
            if not isRoot then failwith "node with a single key below the root"
            if shift <> 27 || keyCount <> 1 then failwith "root with a single key is not at the top level"
        elif BitOperations.PopCount (n.DataMap ||| n.NodeMap) < 2 then
            failwith "node using a single slot"
        let mutable total = keyCount
        let mutable ki = 0
        let mutable ci = 0
        for slot in 0 .. 31 do
            let bit = 1u <<< slot
            if n.DataMap &&& bit <> 0u then
                let h = trieHash cmp n.Keys.[ki]
                if h &&& mask <> bits then failwith "key below the wrong path"
                if h &&& prefixMask <> prefix then failwith "key below the wrong prefix"
                if (h >>> shift) &&& 31u <> uint32 slot then failwith "key in the wrong slot"
                any <- any ||| h
                all <- all &&& h
                ki <- ki + 1
            elif n.NodeMap &&& bit <> 0u then
                let c = n.Children.[ci]
                if isNull c then failwith "null child"
                if c.Count < 2 then failwithf "child with %d keys" c.Count
                let childShift = if c.DataMap = 0u && c.NodeMap = 0u then -3 else int (c.Head &&& 31u)
                if childShift >= shift then failwith "child not below its parent"
                let slotMask = prefixMask ||| (31u <<< shift)
                let struct(cAny, cAll) = validate cmp false (mask ||| slotMask) (bits ||| prefix ||| (uint32 slot <<< shift)) c
                any <- any ||| cAny
                all <- all &&& cAll
                total <- total + c.Count
                ci <- ci + 1
        if total <> n.Count then failwithf "Count is %d but the node holds %d keys" n.Count total
        // the level is the one of the highest bits in which the hashes below differ
        let diff = any ^^^ all
        if diff &&& prefixMask <> 0u then failwith "hashes differ above the node"
        if n.Count > 1 && (diff >>> shift) &&& 31u = 0u then failwith "hashes do not differ at the level of the node"
    struct(any, all)

let checkSet (s : HashSet<'K>) =
    if not (isNull s.Root) then validate s.Comparer true 0u 0u s.Root |> ignore
    s

let checkMap (m : HashMap<'K, 'V>) =
    if not (isNull m.Root) then
        validate m.Comparer true 0u 0u m.Root |> ignore
        // every node of a map has to carry values
        let rec values (n : SetNode<'K>) =
            match n with
            | :? MapNode<'K, 'V> as n ->
                let kc = if isNull n.Keys then 0 else n.Keys.Length
                let vc = if isNull n.Values then 0 else n.Values.Length
                if kc <> vc then failwith "Values does not match Keys"
                if not (isNull n.Children) then
                    for c in n.Children do values c
            | _ ->
                failwith "set node inside a map"
        values m.Root
    m

let private sameSet (expected : System.Collections.Generic.HashSet<'K>) (s : HashSet<'K>) =
    checkSet s |> ignore
    if s.Count <> expected.Count then failwithf "count %d, expected %d" s.Count expected.Count
    let seen = System.Collections.Generic.HashSet<'K>()
    for k in s do
        if not (expected.Contains k) then failwithf "additional %A" k
        if not (seen.Add k) then failwithf "%A enumerated twice" k
    for k in expected do
        if not (s.Contains k) then failwithf "missing %A" k
    if s.ToArray().Length <> expected.Count || List.length (s.ToList()) <> expected.Count then failwith "bad ToArray or ToList"
    if s.ToList() <> Seq.toList s || List.ofArray (s.ToArray()) <> Seq.toList s then failwith "inconsistent order"

let private sameMap (expected : Dictionary<'K, 'V>) (m : HashMap<'K, 'V>) =
    checkMap m |> ignore
    if m.Count <> expected.Count then failwithf "count %d, expected %d" m.Count expected.Count
    let seen = System.Collections.Generic.HashSet<'K>()
    for (k, v) in m do
        if not (seen.Add k) then failwithf "%A enumerated twice" k
        match expected.TryGetValue k with
        | (true, e) -> if not (Unchecked.equals e v) then failwithf "%A: %A, expected %A" k v e
        | _ -> failwithf "additional %A" k
    for KeyValue(k, v) in expected do
        match m.TryFindV k with
        | ValueSome r -> if not (Unchecked.equals r v) then failwithf "%A: %A, expected %A" k r v
        | ValueNone -> failwithf "missing %A" k
    if m.ToList() <> Seq.toList m || List.ofArray (m.ToArray()) <> Seq.toList m then failwith "inconsistent order"
    if m.ToKeyList() <> (m.ToList() |> List.map fst) || m.ToValueList() <> (m.ToList() |> List.map snd) then failwith "inconsistent key or value order"
    if List.ofArray (m.ToKeyArray()) <> m.ToKeyList() || List.ofArray (m.ToValueArray()) <> m.ToValueList() then failwith "inconsistent key or value array"

let private keyGens : list<string * (Random -> int -> Collide)> =
    [
        "distinct hashes", (fun rnd range -> { value = rnd.Next range; spread = Int32.MaxValue })
        "3 hashes", (fun rnd range -> { value = rnd.Next range; spread = 3 })
        "40 hashes", (fun rnd range -> { value = rnd.Next range; spread = 40 })
        "1000 hashes", (fun rnd range -> { value = rnd.Next range; spread = 1000 })
        "5 hashes and the highest bits", (fun rnd range -> { value = rnd.Next range; spread = -5 })
        "300 hashes and the highest bits", (fun rnd range -> { value = rnd.Next range; spread = -300 })
        "consecutive hashes", (fun rnd range -> { value = rnd.Next range; spread = 0 })
        "clusters of hashes", (fun rnd range -> { value = (rnd.Next 3 <<< (5 * rnd.Next 6 + 3)) + rnd.Next range; spread = 0 })
        "hashes without low bits", (fun rnd range -> { value = rnd.Next range <<< (5 * rnd.Next 3 + 8); spread = 0 })
    ]

[<Test>]
let ``[Hamt] set point operations keep the invariants`` () =
    for (name, gen) in keyGens do
        for seed in 0 .. 19 do
            let rnd = Random(seed)
            let range = [| 8; 60; 500; 5000 |].[seed % 4]
            let reference = System.Collections.Generic.HashSet<Collide>()
            let mutable set = HashSet.empty
            for _ in 0 .. 1500 do
                let k = gen rnd range
                match rnd.Next 4 with
                | 0 | 1 ->
                    reference.Add k |> ignore
                    set <- set.Add k
                | 2 ->
                    reference.Remove k |> ignore
                    set <- set.Remove k
                | _ ->
                    let keep = rnd.Next 2 = 0
                    if keep then reference.Add k |> ignore else reference.Remove k |> ignore
                    set <- set.Alter(k, fun _ -> keep)
                if set.Count <> reference.Count then failwithf "%s: bad count" name
            sameSet reference set
            // removing everything ends at the empty set
            let mutable s = set
            for k in reference do s <- checkSet (s.Remove k)
            if not s.IsEmpty then failwith "not empty"

[<Test>]
let ``[Hamt] map point operations keep the invariants`` () =
    for (name, gen) in keyGens do
        for seed in 0 .. 19 do
            let rnd = Random(seed)
            let range = [| 8; 60; 500; 5000 |].[seed % 4]
            let reference = Dictionary<Collide, int>()
            let mutable map = HashMap.empty
            for i in 0 .. 1500 do
                let k = gen rnd range
                match rnd.Next 4 with
                | 0 | 1 ->
                    reference.[k] <- i
                    map <- map.Add(k, i)
                | 2 ->
                    reference.Remove k |> ignore
                    map <- map.Remove k
                | _ ->
                    match rnd.Next 3 with
                    | 0 ->
                        reference.Remove k |> ignore
                        map <- map.AlterV(k, fun _ -> ValueNone)
                    | 1 ->
                        reference.[k] <- -i
                        map <- map.Alter(k, fun _ -> Some -i)
                    | _ ->
                        match reference.TryGetValue k with
                        | (true, v) -> reference.[k] <- v + 1
                        | _ -> ()
                        map <- map.AlterV(k, fun o -> match o with | ValueSome v -> ValueSome (v + 1) | ValueNone -> ValueNone)
                if map.Count <> reference.Count then failwithf "%s: bad count" name
            sameMap reference map
            let mutable m = map
            for KeyValue(k, _) in reference do m <- checkMap (m.Remove k)
            if not m.IsEmpty then failwith "not empty"

[<Test>]
let ``[Hamt] the keys of a map are its trie`` () =
    let rnd = Random(7)
    for (_, gen) in keyGens do
        let map = HashMap.ofList [ for i in 0 .. 2000 -> gen rnd 3000, i ]
        let keys = map.GetKeys()
        Assert.That(Object.ReferenceEquals(keys.Root, map.Root))
        let reference = System.Collections.Generic.HashSet<Collide>(map.ToKeyArray())
        sameSet reference keys
        // set operations on the key view must not disturb the map
        let more = keys.Add(gen rnd 100000).Remove(map.ToKeyArray().[0])
        checkSet more |> ignore
        checkMap map |> ignore
        Assert.That(HashSet.equals (HashSet.union keys more) (more.Add(map.ToKeyArray().[0])))
        Assert.That(HashSet.equals (HashSet.intersect more keys) (keys.Remove(map.ToKeyArray().[0])))

[<Test>]
let ``[Hamt] set operations keep the invariants`` () =
    for (name, gen) in keyGens do
        for seed in 0 .. 29 do
            let rnd = Random(seed)
            let range = [| 8; 60; 500; 5000 |].[seed % 4]
            let count() = rnd.Next(range * 2)
            let la = [ for _ in 1 .. count() -> gen rnd range ]
            let a = HashSet.ofList la
            // b shares structure with a in half of the cases
            let lb, b =
                if seed % 2 = 0 then
                    let l = [ for _ in 1 .. count() -> gen rnd range ]
                    l, HashSet.ofList l
                else
                    let mutable b = a
                    for _ in 0 .. rnd.Next 12 do
                        let k = gen rnd range
                        b <- if rnd.Next 2 = 0 then b.Add k else b.Remove k
                    Seq.toList b, b
            let ra = System.Collections.Generic.HashSet<Collide>(la)
            let rb = System.Collections.Generic.HashSet<Collide>(lb)
            sameSet ra a
            sameSet rb b
            let run (f : System.Collections.Generic.HashSet<Collide> -> unit) =
                let r = System.Collections.Generic.HashSet<Collide>(ra)
                f r
                r
            sameSet (run (fun r -> r.UnionWith rb)) (HashSet.union a b)
            sameSet (run (fun r -> r.IntersectWith rb)) (HashSet.intersect a b)
            sameSet (run (fun r -> r.ExceptWith rb)) (HashSet.difference a b)
            sameSet (run (fun r -> r.SymmetricExceptWith rb)) (HashSet.xor a b)
            sameSet (run (fun r -> r.RemoveWhere(fun k -> k.value % 3 = 0) |> ignore)) (HashSet.filter (fun k -> k.value % 3 <> 0) a)
            Assert.That(HashSet.intersectionCount a b, Is.EqualTo((run (fun r -> r.IntersectWith rb)).Count), name)
            Assert.That(HashSet.overlaps a b, Is.EqualTo(ra.Overlaps rb), name)
            Assert.That(HashSet.isSubset a b, Is.EqualTo(ra.IsSubsetOf rb), name)
            Assert.That(HashSet.isSuperset a b, Is.EqualTo(ra.IsSupersetOf rb), name)
            Assert.That(HashSet.equals a b, Is.EqualTo(ra.SetEquals rb), name)
            Assert.That(HashSet.equals a (HashSet.ofSeq (List.rev la)), name)
            Assert.That(Object.ReferenceEquals((HashSet.union a a).Root, a.Root), name)
            Assert.That(Object.ReferenceEquals((HashSet.union a HashSet.empty).Root, a.Root), name)
            Assert.That(Object.ReferenceEquals((HashSet.difference a HashSet.empty).Root, a.Root), name)
            if ra.IsSupersetOf rb then
                Assert.That(Object.ReferenceEquals((HashSet.union a b).Root, a.Root), name + ": union with a subset copies")

            // deltas
            let delta = HashSet.computeDelta a b
            checkMap delta.Store |> ignore
            let adds = delta |> Seq.filter (fun op -> op.Count > 0) |> Seq.map (fun op -> op.Value) |> System.Collections.Generic.HashSet
            let rems = delta |> Seq.filter (fun op -> op.Count < 0) |> Seq.map (fun op -> op.Value) |> System.Collections.Generic.HashSet
            Assert.That(adds.SetEquals(HashSet.difference b a), name + ": adds")
            Assert.That(rems.SetEquals(HashSet.difference a b), name + ": removes")
            let (applied, effective) = HashSet.applyDelta a delta
            sameSet rb applied
            checkMap effective.Store |> ignore
            Assert.That(effective, Is.EqualTo delta, name + ": effective delta")
            let (again, nothing) = HashSet.applyDelta applied delta
            Assert.That(nothing.IsEmpty, name + ": second application")
            Assert.That(Object.ReferenceEquals(again.Root, applied.Root), name + ": second application copies")

[<Test>]
let ``[Hamt] map operations keep the invariants`` () =
    for (name, gen) in keyGens do
        for seed in 0 .. 29 do
            let rnd = Random(seed)
            let range = [| 8; 60; 500; 5000 |].[seed % 4]
            let count() = rnd.Next(range * 2)
            let a = HashMap.ofList [ for i in 1 .. count() -> gen rnd range, i ]
            let b =
                if seed % 2 = 0 then
                    HashMap.ofList [ for i in 1 .. count() -> gen rnd range, -i ]
                else
                    let mutable b = a
                    for i in 0 .. rnd.Next 12 do
                        let k = gen rnd range
                        b <- if rnd.Next 2 = 0 then b.Add(k, 1000000 + i) else b.Remove k
                    b
            let ra = Dictionary<Collide, int>()
            for (k, v) in a do ra.[k] <- v
            let rb = Dictionary<Collide, int>()
            for (k, v) in b do rb.[k] <- v
            sameMap ra a
            sameMap rb b

            let union = Dictionary<Collide, int>(ra)
            for KeyValue(k, v) in rb do union.[k] <- v
            sameMap union (HashMap.union a b)

            let unionWith = Dictionary<Collide, int>(ra)
            for KeyValue(k, v) in rb do
                match ra.TryGetValue k with
                | (true, o) -> unionWith.[k] <- o + 2 * v
                | _ -> unionWith.[k] <- v
            sameMap unionWith (HashMap.unionWith (fun _ l r -> l + 2 * r) a b)

            let choose2 = Dictionary<Collide, string>()
            let mapping (k : Collide) (l : option<int>) (r : option<int>) =
                match l, r with
                | Some l, Some r -> if (l + r) % 2 = 0 then Some (sprintf "%d+%d" l r) else None
                | Some l, None -> if k.value % 3 = 0 then None else Some (string l)
                | None, Some r -> if k.value % 5 = 0 then None else Some (string r)
                | None, None -> None
            for k in Seq.append ra.Keys rb.Keys do
                let l = match ra.TryGetValue k with | (true, v) -> Some v | _ -> None
                let r = match rb.TryGetValue k with | (true, v) -> Some v | _ -> None
                match mapping k l r with
                | Some v -> choose2.[k] <- v
                | None -> ()
            sameMap choose2 (HashMap.choose2 mapping a b)

            let intersect = Dictionary<Collide, int * int>()
            for KeyValue(k, v) in ra do
                match rb.TryGetValue k with
                | (true, o) -> intersect.[k] <- (v, o)
                | _ -> ()
            sameMap intersect (HashMap.intersect a b)

            let filtered = Dictionary<Collide, int>()
            for KeyValue(k, v) in ra do
                if k.value % 3 <> 0 then filtered.[k] <- v
            sameMap filtered (HashMap.filter (fun k _ -> k.value % 3 <> 0) a)
            let chosen = Dictionary<Collide, string>()
            for KeyValue(k, v) in ra do
                if v % 2 = 0 then chosen.[k] <- string v
            sameMap chosen (HashMap.choose (fun _ v -> if v % 2 = 0 then Some (string v) else None) a)
            let mapped = Dictionary<Collide, int>()
            for KeyValue(k, v) in ra do mapped.[k] <- v * 3
            sameMap mapped (HashMap.map (fun _ v -> v * 3) a)

            Assert.That(HashMap.equals a b, Is.EqualTo(ra.Count = rb.Count && ra |> Seq.forall (fun (KeyValue(k, v)) -> match rb.TryGetValue k with | (true, o) -> o = v | _ -> false)), name)
            Assert.That(HashMap.equals a (HashMap.ofList (List.rev (HashMap.toList a))), name)
            Assert.That(Object.ReferenceEquals((HashMap.union a a).Root, a.Root), name)

            let delta = HashMap.computeDelta a b
            checkMap delta.Store |> ignore
            let (applied, effective) = HashMap.applyDelta a delta
            sameMap rb applied
            checkMap effective.Store |> ignore
            Assert.That(effective, Is.EqualTo delta, name + ": effective delta")
            let (again, nothing) = HashMap.applyDelta applied delta
            sameMap rb again
            Assert.That(nothing.IsEmpty, name + ": second application")
