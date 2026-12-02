namespace Hamt.Adaptive

open Hamt.Adaptive
open System.Runtime.CompilerServices
open System.Collections.Generic
open System.Diagnostics

open HashImplementation

[<Struct>]
type HashSetEnumerator<'K> =
    val mutable internal Root : SetNode<'K>
    val mutable internal Node : SetNode<'K>
    val mutable internal Keys : 'K[]
    val mutable internal Index : int
    val mutable internal Stack : SetNode<'K>[]
    val mutable internal Positions : int[]
    val mutable internal Depth : int
    val mutable internal Value : 'K

    member private x.MoveNextNode() =
        // the keys of the current node are exhausted: continue with its children
        let n = x.Node
        if not (isNull n) && not (isNull n.Children) then
            if isNull x.Stack then
                // only trie nodes are pushed, and every child is at a lower level than its parent
                x.Stack <- Array.zeroCreate HashImplementation.Levels
                x.Positions <- Array.zeroCreate HashImplementation.Levels
            x.Stack.[x.Depth] <- n
            x.Positions.[x.Depth] <- 0
            x.Depth <- x.Depth + 1

        let mutable found = false
        while not found && x.Depth > 0 do
            let top = x.Stack.[x.Depth - 1]
            let i = x.Positions.[x.Depth - 1]
            if i < top.Children.Length then
                x.Positions.[x.Depth - 1] <- i + 1
                let c = top.Children.[i]
                if isNull c.Keys then
                    x.Stack.[x.Depth] <- c
                    x.Positions.[x.Depth] <- 0
                    x.Depth <- x.Depth + 1
                else
                    x.Node <- c
                    x.Keys <- c.Keys
                    x.Index <- 0
                    found <- true
            else
                x.Depth <- x.Depth - 1
        if not found then
            x.Node <- null
            x.Keys <- null
            x.Index <- 0
        found

    member x.MoveNext() =
        let keys = x.Keys
        if not (isNull keys) && x.Index < keys.Length then
            x.Value <- keys.[x.Index]
            x.Index <- x.Index + 1
            true
        elif x.MoveNextNode() then
            x.Value <- x.Keys.[0]
            x.Index <- 1
            true
        else
            false

    member x.Current = x.Value

    member x.Reset() =
        x.Node <- x.Root
        x.Keys <- if isNull x.Root then null else x.Root.Keys
        x.Index <- 0
        x.Depth <- 0
        x.Value <- Unchecked.defaultof<_>

    member x.Dispose() =
        x.Root <- null
        x.Node <- null
        x.Keys <- null
        x.Stack <- null
        x.Positions <- null
        x.Depth <- 0
        x.Value <- Unchecked.defaultof<_>

    interface System.Collections.IEnumerator with
        member x.MoveNext() = x.MoveNext()
        member x.Reset() = x.Reset()
        member x.Current = x.Current :> obj

    interface System.Collections.Generic.IEnumerator<'K> with
        member x.Current = x.Current
        member x.Dispose() = x.Dispose()

    internal new(root : SetNode<'K>) =
        {
            Root = root
            Node = root
            Keys = if isNull root then null else root.Keys
            Index = 0
            Stack = null
            Positions = null
            Depth = 0
            Value = Unchecked.defaultof<_>
        }

[<Struct>]
type HashMapEnumerator<'K, 'V, 'T> =
    val mutable internal Inner : HashSetEnumerator<'K>
    val mutable internal Mapping : OptimizedClosures.FSharpFunc<'K, 'V, 'T>
    val mutable internal Value : 'T

    member x.MoveNext() =
        if x.Inner.MoveNext() then
            let node = asMap<'K, 'V> x.Inner.Node
            let i = x.Inner.Index - 1
            x.Value <- x.Mapping.Invoke(node.Keys.[i], node.Values.[i])
            true
        else
            false

    member x.Current = x.Value

    member x.Reset() =
        x.Inner.Reset()
        x.Value <- Unchecked.defaultof<_>

    member x.Dispose() =
        x.Inner.Dispose()
        x.Value <- Unchecked.defaultof<_>

    interface System.Collections.IEnumerator with
        member x.MoveNext() = x.MoveNext()
        member x.Reset() = x.Reset()
        member x.Current = x.Current :> obj

    interface System.Collections.Generic.IEnumerator<'T> with
        member x.Current = x.Current
        member x.Dispose() = x.Dispose()

    internal new(root : SetNode<'K>, mapping : OptimizedClosures.FSharpFunc<'K, 'V, 'T>) =
        {
            Inner = new HashSetEnumerator<'K>(root)
            Mapping = mapping
            Value = Unchecked.defaultof<_>
        }

type internal HashMapEnumerable<'K, 'V, 'T>(root : SetNode<'K>, mapping : OptimizedClosures.FSharpFunc<'K, 'V, 'T>) =
    member x.GetEnumerator() = new HashMapEnumerator<_,_,_>(root, mapping)
    interface System.Collections.IEnumerable with member x.GetEnumerator() = x.GetEnumerator() :> _
    interface System.Collections.Generic.IEnumerable<'T> with member x.GetEnumerator() = x.GetEnumerator() :> _
        

[<Struct; DebuggerDisplay("Count = {Count}"); DebuggerTypeProxy(typedefof<HashSetProxy<_>>); CustomEquality; NoComparison; StructuredFormatDisplay("{AsString}"); CompiledName("FSharpHashSet`1");>]
type HashSet<'K> internal(comparer : IEqualityComparer<'K>, root : SetNode<'K>) =
        
    static let addOp = fun (v : 'K) -> ValueSome 1
    static let remOp = fun (v : 'K) -> ValueSome -1
    static let applyOp = 
        OptimizedClosures.FSharpFunc<'K, bool, int, struct(bool * voption<int>)>.Adapt(
            fun (v : 'K) (o : bool) (d : int) ->
                if o then
                    if d < 0 then struct(false, ValueSome -1)
                    else struct(true, ValueNone)
                else
                    if d > 0 then struct(true, ValueSome 1)
                    else struct(false, ValueNone)
        )

    new(elements : seq<'K>) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let b = BulkBuilder.set cmp 0
        let e = elements.GetEnumerator()
        while e.MoveNext() do
            let item = e.Current
            b.Add(item)
        e.Dispose()
        HashSet(cmp, b.Build())

    // ====================================================================================
    // Properties: Count/IsEmpty/etc.
    // ====================================================================================
    member internal x.Root = root
    member internal x.Comparer = comparer
    member x.Count = size root
    member x.IsEmpty = isNull root

    member private x.AsString = x.ToString()

    override x.GetHashCode() =
        SetNode.hash 0 root

    override x.Equals(o : obj) =
        match o with
        | :? HashSet<'K> as o -> SetNode.equals comparer root o.Root
        | _ -> false

    override x.ToString() =
        if x.Count > 8 then
            x |> Seq.take 8 |> Seq.map (sprintf "%A") |> String.concat "; " |> sprintf "HashSet [%s; ...]"
        else
            x |> Seq.map (sprintf "%A") |> String.concat "; " |> sprintf "HashSet [%s]"

    // ====================================================================================
    // Queries: contains/etc.
    // ====================================================================================
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Contains(key : 'K) =
        if isNull root then
            false
        else
            let hash = hashOf comparer key
            SetNode.contains comparer hash key root
        
    // ====================================================================================
    // Modifications: add/remove/etc.
    // ====================================================================================
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Add(key) = 
        let hash = hashOf comparer key
        HashSet<'K>(comparer, SetNode.add comparer hash key root)

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Alter(key : 'K, update : bool -> bool) = 
        let hash = hashOf comparer key
        HashSet<'K>(comparer, SetNode.alter comparer hash key update root)

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Remove(key) = 
        let hash = hashOf comparer key
        let res = SetNode.remove comparer hash key root
        if System.Object.ReferenceEquals(res, root) then x
        else HashSet<'K>(comparer, res)
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.TryRemove(key) = 
        let hash = hashOf comparer key
        let struct(ok, root) = SetNode.tryRemove comparer hash key root
        if ok then
            HashSet<'K>(comparer, root) |> Some
        else
            None
             
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.TryRemoveV(key) = 
        let hash = hashOf comparer key
        let struct(ok, root) = SetNode.tryRemove comparer hash key root
        if ok then
            HashSet<'K>(comparer, root) |> ValueSome
        else
            ValueNone

    // ====================================================================================
    // Unary Operations: map/choose/filter/etc.
    // ====================================================================================
    
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Iter(action : 'K -> unit) =
        SetNode.iter action root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Fold(folder : 'S -> 'K -> 'S, state : 'S) =
        if isNull root then
            state
        else
            let folder = OptimizedClosures.FSharpFunc<_,_,_>.Adapt folder
            SetNode.fold folder state root
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Exists(predicate : 'K -> bool) =
        SetNode.exists predicate root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Forall(predicate : 'K -> bool) =
        SetNode.forall predicate root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Map(mapping : 'K -> 'T) =
        let cmp = DefaultEqualityComparer<'T>.Instance
        let b = BulkBuilder.set cmp x.Count
        for e in x do
            let n = mapping e
            b.Add(n)

        HashSet<'T>(cmp, b.Build())
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.MapToMap(mapping : 'K -> 'V) =
        let root = SetNode.mapToMap mapping root
        HashMap<'K, 'V>(comparer, root)
        

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ChooseToMap(mapping : 'K -> option<'V>) =  
        let vmapping v =
            match mapping v with
            | Some v -> ValueSome v
            | None -> ValueNone

        let root = SetNode.chooseToMapV vmapping root
        HashMap<'K, 'V>(comparer, root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ChooseToMapV(mapping : 'K -> voption<'V>) =  
        let root = SetNode.chooseToMapV mapping root
        HashMap<'K, 'V>(comparer, root)
        

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ChooseV(mapping : 'K -> voption<'T>) =
        let cmp = DefaultEqualityComparer<'T>.Instance
        let b = BulkBuilder.set cmp x.Count
        for e in x do
            match mapping e with
            | ValueSome n ->
                b.Add(n)
            | ValueNone ->
                ()
        HashSet<'T>(cmp, b.Build())
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Choose(mapping : 'K -> option<'T>) =
        let cmp = DefaultEqualityComparer<'T>.Instance
        let b = BulkBuilder.set cmp x.Count
        let mutable cnt = 0
        for e in x do
            match mapping e with
            | Some n ->
                b.Add(n)
            | None ->
                ()
        HashSet<'T>(cmp, b.Build())
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Filter(predicate : 'K -> bool) =
        HashSet(comparer, SetNode.filter predicate root)

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.First() : 'K =
        SetNode.head root

    // ====================================================================================
    // Binary Operations: overlaps/union/computeDelta/etc.
    // ====================================================================================
    
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member ApplyDelta(a : HashSet<'K>, b : HashMap<'K, 'D>, apply : 'K -> bool -> 'D -> struct(bool * voption<'DOut>)) =
        let state = a.Root
        let struct(delta, state) = SetNode.applyDelta a.Comparer (OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt apply) state b.Root
        let state = HashSet<'K>(a.Comparer, state)
        let delta = HashMap<'K, 'DOut>(a.Comparer, delta)
        state, delta
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Overlaps(other : HashSet<'K>) =
        SetNode.overlaps comparer root other.Root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.SetEquals(other : HashSet<'K>) =
        x.Count = other.Count &&
        SetNode.equals comparer root other.Root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IsSubsetOf(other : HashSet<'K>) =
        x.Count <= other.Count &&
        SetNode.subset comparer root other.Root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IsSupersetOf(other : HashSet<'K>) =
        x.Count >= other.Count &&
        SetNode.subset comparer other.Root root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IsProperSubsetOf(other : HashSet<'K>) =
        x.Count < other.Count &&
        SetNode.subset comparer root other.Root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IsProperSupersetOf(other : HashSet<'K>) =
        other.Count < x.Count &&
        SetNode.subset comparer other.Root root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Overlaps(other : seq<'K>) =
        match other with
        | :? HashSet<'K> as o -> x.Overlaps o
        | :? ISet<'K> as o -> x.Exists o.Contains 
        | :? array<'K> as o -> o |> Array.exists x.Contains
        | :? list<'K> as o -> o |> List.exists x.Contains
        | o -> o |> Seq.exists x.Contains
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.SetEquals(other : seq<'K>) =
        match other with
        | :? HashSet<'K> as o -> x.SetEquals o
        | :? array<'K> as o -> x.SetEquals (HashSet.OfArray o)
        | :? list<'K> as o -> x.SetEquals (HashSet.OfList o)
        | o -> x.SetEquals (HashSet.OfSeq o)
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IsSubsetOf (other : seq<'K>) =
        match other with
        | :? HashSet<'K> as o -> x.IsSubsetOf o
        | :? ISet<'K> as o -> x.Forall o.Contains
        | :? array<'K> as o -> x.IsSubsetOf (HashSet.OfArray o)
        | :? list<'K> as o -> x.IsSubsetOf (HashSet.OfList o)
        | o -> x.IsSubsetOf (HashSet.OfSeq o)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IsProperSubsetOf (other : seq<'K>) =
        match other with
        | :? HashSet<'K> as o -> x.IsProperSubsetOf o
        | :? array<'K> as o -> x.IsProperSubsetOf (HashSet.OfArray o)
        | :? list<'K> as o -> x.IsProperSubsetOf (HashSet.OfList o)
        | o -> x.IsProperSubsetOf (HashSet.OfSeq o)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IsSupersetOf (other : seq<'K>) =
        match other with
        | :? HashSet<'K> as o -> x.IsSupersetOf o
        | :? array<'K> as o -> o |> Array.forall x.Contains
        | :? list<'K> as o -> o |> List.forall x.Contains
        | o -> o |> Seq.forall x.Contains
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IsProperSupersetOf (other : seq<'K>) =
        match other with
        | :? HashSet<'K> as o -> x.IsProperSupersetOf o
        | :? array<'K> as o -> x.IsProperSupersetOf (HashSet.OfArray o)
        | :? list<'K> as o -> x.IsProperSupersetOf (HashSet.OfList o)
        | o -> x.IsProperSupersetOf (HashSet.OfSeq o)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.UnionWith(other : HashSet<'K>) =
        HashSet<'K>(comparer, SetNode.union comparer root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.SymmetricExceptWith(other : HashSet<'K>) =
        HashSet<'K>(comparer, SetNode.xor comparer root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ExceptWith(other : HashSet<'K>) =
        HashSet<'K>(comparer, SetNode.difference comparer root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IntersectWith(other : HashSet<'K>) =
        HashSet<'K>(comparer, SetNode.intersect comparer root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IntersectionCount(other : HashSet<'K>) =
        SetNode.intersectionCount comparer 0 root other.Root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ComputeDeltaAsHashMap(other : HashSet<'K>) =
        let delta = SetNode.computeDelta comparer remOp addOp root other.Root
        HashMap<'K, int>(comparer, delta)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ComputeDeltaAsHashMap(other : HashSet<'K>, remOp : 'K -> bool, addOp : 'K -> bool) =
        let rem = fun k -> if remOp k then ValueSome -1 else ValueNone
        let add = fun k -> if addOp k then ValueSome  1 else ValueNone
        let delta = SetNode.computeDelta comparer rem add root other.Root
        HashMap<'K, int>(comparer, delta)

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ApplyDeltaAsHashMap(delta : HashMap<'K, int>) =
        let state = root
        let struct(delta, state) = SetNode.applyDelta comparer applyOp state delta.Root
        HashSet<'K>(comparer, state), HashMap<'K, int>(comparer, delta)

    // ====================================================================================
    // Creators: Empty/Singleton/OfList/OfSeq/etc.
    // ====================================================================================
    static member Empty = HashSet<'K>(DefaultEqualityComparer<'K>.Instance, null)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member Single(key : 'K) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let hash = hashOf cmp key
        HashSet(cmp, SetNode.add cmp hash key null)

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfSeq(elements : seq<'K>) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let b = BulkBuilder.set cmp 0
        for e in elements do 
            b.Add(e)
        HashSet(cmp, b.Build())

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfList(elements : list<'K>) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let b = BulkBuilder.set cmp (List.length elements)
        for e in elements do 
            b.Add(e)
        HashSet(cmp, b.Build())
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfArray(elements : 'K[]) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let b = BulkBuilder.set cmp elements.Length
        for e in elements do 
            b.Add(e)
        HashSet(cmp, b.Build())
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfArrayRange(elements: array<'K>, offset: int, length: int) =  
        let cmp = DefaultEqualityComparer<'K>.Instance
        let mutable i = offset
        let b = BulkBuilder.set cmp length
        let ee = offset + length
        while i < ee do
            let e = elements.[i]
            b.Add(e)
            i <- i + 1
        HashSet(cmp, b.Build())
        
    // ====================================================================================
    // Accessors: CopyTo/ToList/etc.
    // ====================================================================================
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToList() = SetNode.toList [] root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.CopyTo(array : 'K[], startIndex : int) =
        SetNode.copyTo array startIndex root |> ignore
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToArray() =
        let arr = Array.zeroCreate (size root)
        x.CopyTo(arr, 0)
        arr
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.GetEnumerator() = new HashSetEnumerator<'K>(root)

    interface System.Collections.IEnumerable with
        member x.GetEnumerator() = x.GetEnumerator() :> _
            
    interface System.Collections.Generic.IEnumerable<'K> with
        member x.GetEnumerator() = x.GetEnumerator() :> _

    interface System.Collections.Generic.IReadOnlyCollection<'K> with
        member x.Count = x.Count
        
    interface System.Collections.Generic.ICollection<'K> with
        member x.Count = x.Count
        member x.IsReadOnly = true
        member x.Add _ = failwith "readonly"
        member x.Remove _ = failwith "readonly"
        member x.Clear() = failwith "readonly"
        member x.Contains(item : 'K) = x.Contains item
        member x.CopyTo(arr : 'K[], index : int) = x.CopyTo(arr, index)

    interface System.Collections.Generic.ISet<'K> with
        member x.Add(_) = failwith "readonly"
        member x.ExceptWith(_) = failwith "readonly"
        member x.UnionWith(_) = failwith "readonly"
        member x.IntersectWith(_) = failwith "readonly"
        member x.SymmetricExceptWith(_) = failwith "readonly"
        member x.Overlaps(other : seq<'K>) = x.Overlaps other
        member x.SetEquals(other : seq<'K>) = x.SetEquals other
        member x.IsSubsetOf (other : seq<'K>) = x.IsSubsetOf other
        member x.IsProperSubsetOf (other : seq<'K>) = x.IsProperSubsetOf other
        member x.IsSupersetOf (other : seq<'K>) = x.IsSupersetOf other
        member x.IsProperSupersetOf (other : seq<'K>) = x.IsProperSupersetOf other

    interface System.IEquatable<HashSet<'K>> with
        member x.Equals(o : HashSet<'K>) = 
            SetNode.equals comparer root o.Root


and internal HashSetProxy<'K>(set : HashSet<'K>) =
    let items = set |> Seq.truncate 10000 |> Seq.toArray

    [<DebuggerBrowsable(DebuggerBrowsableState.RootHidden)>]
    member x.Items = items

and [<Struct; DebuggerDisplay("Count = {Count}"); DebuggerTypeProxy(typedefof<HashMapProxy<_, _>>); CustomEquality; NoComparison; StructuredFormatDisplay("{AsString}"); CompiledName("FSharpHashMap`2")>] 
    HashMap<'K, [<EqualityConditionalOn>] 'V> internal(comparer : IEqualityComparer<'K>, root : SetNode<'K>) =
    static let tupleGetter = OptimizedClosures.FSharpFunc<'K, 'V, _>.Adapt(fun k v -> (k,v))
    static let valueTupleGetter = OptimizedClosures.FSharpFunc<'K, 'V, _>.Adapt(fun k v -> struct(k,v))
    static let keyGetter = OptimizedClosures.FSharpFunc<'K, 'V, _>.Adapt(fun k _ -> k)
    static let valueGetter = OptimizedClosures.FSharpFunc<'K, 'V, _>.Adapt(fun _ v -> v)
    static let kvpGetter = OptimizedClosures.FSharpFunc<'K, 'V, _>.Adapt(fun k v -> KeyValuePair(k, v))



    // ====================================================================================
    // Properties: Count/IsEmpty/etc.
    // ====================================================================================
    member internal x.Root : SetNode<'K> = root
    member internal x.Comparer = comparer
    member x.Count = size root
    member x.IsEmpty = isNull root
        
    override x.GetHashCode() =
        MapNode.hash<'K, 'V> 0 root

    override x.Equals(o : obj) =
        match o with
        | :? HashMap<'K, 'V> as o -> MapNode.equals<'K, 'V> comparer root o.Root
        | _ -> false
        
    member x.Equals(o : HashMap<'K, 'V>) =
        MapNode.equals<'K, 'V> comparer root o.Root
        
    override x.ToString() =
        if x.Count > 8 then
            x |> Seq.take 8 |> Seq.map (sprintf "%A") |> String.concat "; " |> sprintf "HashMap [%s; ...]"
        else
            x |> Seq.map (sprintf "%A") |> String.concat "; " |> sprintf "HashMap [%s]"

    member private x.AsString = x.ToString()

    // ====================================================================================
    // Modifications: add/remove/etc.
    // ====================================================================================
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Add(key : 'K, value : 'V) = 
        let hash = hashOf comparer key
        HashMap<'K, 'V>(comparer, MapNode.add comparer hash key value root)
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Alter(key : 'K, update : option<'V> -> option<'V>) = 
        let hash = hashOf comparer key
        HashMap<'K, 'V>(comparer, MapNode.alter comparer hash key update root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.AlterV(key : 'K, update : voption<'V> -> voption<'V>) = 
        let hash = hashOf comparer key
        HashMap<'K, 'V>(comparer, MapNode.alterV comparer hash key update root)

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Remove(key : 'K) = 
        let hash = hashOf comparer key
        let res = MapNode.remove<'K, 'V> comparer hash key root
        if System.Object.ReferenceEquals(res, root) then x
        else HashMap<'K, 'V>(comparer, res)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.TryRemove(key : 'K) = 
        let hash = hashOf comparer key
        let struct(res, root) = MapNode.tryRemove<'K, 'V> comparer hash key root
        match res with
        | ValueNone -> None
        | ValueSome v -> Some (v, HashMap<'K, 'V>(comparer, root))
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.TryRemoveV(key : 'K) = 
        let hash = hashOf comparer key
        let struct(res, root) = MapNode.tryRemove<'K, 'V> comparer hash key root
        match res with
        | ValueNone -> ValueNone
        | ValueSome v -> ValueSome struct(v, HashMap<'K, 'V>(comparer, root))


    // ====================================================================================
    // Unary Operations: map/choose/filter/etc.
    // ====================================================================================
    
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ContainsKey(key : 'K) = 
        let hash = hashOf comparer key
        MapNode.containsKey<'K, 'V> comparer hash key root

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.TryFindV(key : 'K) = 
        let hash = hashOf comparer key
        MapNode.tryFindV<'K, 'V> comparer hash key root
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.TryFind(key : 'K) = 
        let hash = hashOf comparer key
        MapNode.tryFind<'K, 'V> comparer hash key root

    member x.Item
        with get(key : 'K) : 'V = 
            let hash = hashOf comparer key
            match MapNode.tryFindV<'K, 'V> comparer hash key root with
            | ValueSome v -> v
            | ValueNone -> raise <| KeyNotFoundException()

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Fold(folder : 'S -> 'K -> 'V -> 'S, state : 'S) =
        let folder = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt folder
        MapNode.fold folder state root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Exists(predicate : 'K -> 'V -> bool) =
        let predicate = OptimizedClosures.FSharpFunc<_,_,_>.Adapt predicate
        MapNode.exists predicate root

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Forall(predicate : 'K -> 'V -> bool) =
        let predicate = OptimizedClosures.FSharpFunc<_,_,_>.Adapt predicate
        MapNode.forall predicate root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Iter(action : 'K -> 'V -> unit) =
        let action = OptimizedClosures.FSharpFunc<_,_,_>.Adapt action
        MapNode.iter action root

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Map(mapping : 'K -> 'V -> 'T) =
        let mapping = OptimizedClosures.FSharpFunc<_,_,_>.Adapt mapping
        HashMap<'K, 'T>(comparer, MapNode.map mapping root)

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Choose(mapping : 'K -> 'V -> option<'T>) =
        let mapping = OptimizedClosures.FSharpFunc<_,_,_>.Adapt mapping
        HashMap<'K, 'T>(comparer, MapNode.choose mapping root)

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ChooseV(mapping : 'K -> 'V -> voption<'T>) =
        let mapping = OptimizedClosures.FSharpFunc<_,_,_>.Adapt mapping
        HashMap<'K, 'T>(comparer, MapNode.chooseV mapping root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Filter(predicate : 'K -> 'V -> bool) =
        let predicate = OptimizedClosures.FSharpFunc<_,_,_>.Adapt predicate
        HashMap<'K, 'V>(comparer, MapNode.filter predicate root)

    // ====================================================================================
    // Binary Operations: computeDelta/etc.
    // ====================================================================================
    
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member ApplyDelta(a : HashMap<'K, 'V>, b : HashMap<'K, 'T>, apply : 'K -> voption<'V> -> 'T -> struct(voption<'V> * voption<'U>)) =
        let state = a.Root
        let struct(delta, state) = MapNode.applyDelta a.Comparer (OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt apply) state b.Root
        let state = HashMap<'K, 'V>(a.Comparer, state)
        let delta = HashMap<'K, 'U>(a.Comparer, delta)
        state, delta

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member ApplyDeltaV(a : HashMap<'K, 'V>, b : HashMap<'K, 'T>, apply : 'K -> voption<'V> -> 'T -> struct(voption<'V> * voption<'U>)) =
        let state = a.Root
        let struct(delta, state) = MapNode.applyDelta a.Comparer (OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt apply) state b.Root
        let state = HashMap<'K, 'V>(a.Comparer, state)
        let delta = HashMap<'K, 'U>(a.Comparer, delta)
        struct(state, delta)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Choose2V(other : HashMap<'K, 'T>, mapping : 'K -> voption<'V> -> voption<'T> -> voption<'U>) =
        let mapping = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt mapping
        HashMap<'K, 'U>(comparer, MapNode.choose2V comparer mapping root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IntersectWith(other : HashMap<'K, 'T>, resolve : 'K -> 'V -> 'T -> 'U) =
        let mapping = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt resolve
        HashMap<'K, 'U>(comparer, MapNode.intersect comparer mapping root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Intersect(other : HashMap<'K, 'T>) =
        let mapping = OptimizedClosures.FSharpFunc<'K,'V,'T,_>.Adapt (fun _ a b -> (a, b))
        HashMap<'K, 'V * 'T>(comparer, MapNode.intersect comparer mapping root other.Root)
        
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.IntersectionCount(other : HashMap<'K, 'T>) =
        SetNode.intersectionCount comparer 0 root other.Root
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Choose2(other : HashMap<'K, 'T>, mapping : 'K -> option<'V> -> option<'T> -> option<'U>) =
        let mapping = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt mapping
        let inline o v = match v with | ValueSome v -> Some v | ValueNone -> None
        let inline vo v = match v with | Some v -> ValueSome v | None -> ValueNone
        let realMapping = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt(fun k l r -> mapping.Invoke(k, o l, o r) |> vo)
        HashMap<'K, 'U>(comparer, MapNode.choose2V comparer realMapping root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Map2V(other : HashMap<'K, 'T>, mapping : 'K -> voption<'V> -> voption<'T> -> 'U) =
        let mapping = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt mapping
        let realMapping = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt(fun k l r -> mapping.Invoke(k, l, r) |> ValueSome)
        HashMap<'K, 'U>(comparer, MapNode.choose2V comparer realMapping root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.Map2(other : HashMap<'K, 'T>, mapping : 'K -> option<'V> -> option<'T> -> 'U) =
        let mapping = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt mapping
        let inline o v = match v with | ValueSome v -> Some v | ValueNone -> None
        let inline vo v = match v with | Some v -> ValueSome v | None -> ValueNone
        let realMapping = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt(fun k l r -> mapping.Invoke(k, o l, o r) |> ValueSome)
        HashMap<'K, 'U>(comparer, MapNode.choose2V comparer realMapping root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.UnionWith(other : HashMap<'K, 'V>) =
        HashMap<'K, 'V>(comparer, MapNode.union<'K, 'V> comparer root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.UnionWith(other : HashMap<'K, 'V>, resolve : 'K -> 'V -> 'V -> 'V) =
        let resolve = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt resolve
        HashMap<'K, 'V>(comparer, MapNode.unionWith<'K, 'V> comparer resolve root other.Root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.UnionWithV(other : HashMap<'K, 'V>, resolve : 'K -> 'V -> 'V -> voption<'V>) =
        let resolve = OptimizedClosures.FSharpFunc<_,_,_,_>.Adapt resolve
        HashMap<'K, 'V>(comparer, MapNode.unionWithV<'K, 'V> comparer resolve root other.Root)

    // ====================================================================================
    // Creators: Empty/Singleton/OfList/OfSeq/etc.
    // ====================================================================================
    static member Empty = HashMap<'K, 'V>(DefaultEqualityComparer<'K>.Instance, null)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member Single(key : 'K, value : 'V) : HashMap<'K, 'V> =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let hash = hashOf cmp key
        HashMap(cmp, MapNode.add cmp hash key value null)

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfSeq(elements : seq<'K * 'V>) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let b = BulkBuilder.map cmp 0
        for (k, v) in elements do
            b.Add(k, v)
        HashMap<'K, 'V>(cmp, b.Build())

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfList(elements : list<'K * 'V>) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let b = BulkBuilder.map cmp (List.length elements)
        for (k, v) in elements do 
            b.Add(k, v)
        HashMap<'K, 'V>(cmp, b.Build())
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfArray(elements : ('K * 'V)[]) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let b = BulkBuilder.map cmp elements.Length
        for (k, v) in elements do 
            b.Add(k, v)
        HashMap<'K, 'V>(cmp, b.Build())
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfArrayRange(elements: array<'K * 'V>, offset: int, length: int) =  
        let cmp = DefaultEqualityComparer<'K>.Instance
        let mutable i = offset
        let b = BulkBuilder.map cmp length
        let ee = offset + length
        while i < ee do
            let (k, v) = elements.[i]
            b.Add(k, v)
            i <- i + 1
        HashMap<'K, 'V>(cmp, b.Build())
        
    #if !FABLE_COMPILER
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfArrayRange(elements: array<struct('K * 'V)>, offset: int, length: int) =  
        let cmp = DefaultEqualityComparer<'K>.Instance
        let mutable i = offset
        let b = BulkBuilder.map cmp length
        let ee = offset + length
        while i < ee do
            let struct(k, v) = elements.[i]
            b.Add(k, v)
            i <- i + 1
        HashMap<'K, 'V>(cmp, b.Build())

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfSeq(elements : seq<struct('K * 'V)>) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let b = BulkBuilder.map cmp 0
        for struct(k, v) in elements do 
            b.Add(k, v)
        HashMap<'K, 'V>(cmp, b.Build())

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfList(elements : list<struct('K * 'V)>) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let b = BulkBuilder.map cmp (List.length elements)
        for struct(k, v) in elements do 
            b.Add(k, v)
        HashMap<'K, 'V>(cmp, b.Build())
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    static member OfArray(elements : struct('K * 'V)[]) =
        let cmp = DefaultEqualityComparer<'K>.Instance
        let b = BulkBuilder.map cmp elements.Length
        for struct(k, v) in elements do 
            b.Add(k, v)
        HashMap<'K, 'V>(cmp, b.Build())
        
    #endif

    // ====================================================================================
    // Accessors: GetKeys/CopyTo/ToList/etc.
    // ====================================================================================
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.GetKeys() = HashSet<'K>(comparer, root)
        
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToList() : list<'K * 'V> = MapNode.toList [] root

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToListV() : list<struct('K * 'V)> = MapNode.toListV [] root

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToKeyList() = SetNode.toList [] root

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToValueList() : list<'V> = MapNode.toValueList [] root

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.CopyTo(array : ('K * 'V)[], startIndex : int) =
        MapNode.copyTo array startIndex root |> ignore
            
    #if !FABLE_COMPILER

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.CopyTo(array : struct('K * 'V)[], startIndex : int) =
        MapNode.copyToV array startIndex root |> ignore
            
    #endif

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.CopyKeysTo(array : 'K[], startIndex : int) =
        SetNode.copyTo array startIndex root |> ignore
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.CopyValuesTo(array : 'V[], startIndex : int) =
        MapNode.copyValuesTo array startIndex root |> ignore

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToArray() =
        let array = Array.zeroCreate<'K * 'V> (size root)
        MapNode.copyTo array 0 root |> ignore
        array
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToArrayV() =
        let array = Array.zeroCreate<struct('K * 'V)> (size root)
        MapNode.copyToV array 0 root |> ignore
        array

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToValueArray() =
        let array = Array.zeroCreate<'V> (size root)
        MapNode.copyValuesTo array 0 root |> ignore
        array
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToKeyArray() =
        let array = Array.zeroCreate<'K> (size root)
        SetNode.copyTo array 0 root |> ignore
        array
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToSeq() =
        HashMapEnumerable(root, tupleGetter) :> seq<_>
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToSeqV() =
        HashMapEnumerable(root, valueTupleGetter) :> seq<_>
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToValueSeq() =
        HashMapEnumerable(root, valueGetter) :> seq<_>
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToKeySeq() =
        HashMapEnumerable(root, keyGetter) :> seq<_>
            
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.ToKeyValueSeq() =
        HashMapEnumerable(root, kvpGetter) :> seq<_>
         
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.GetEnumerator() = new HashMapEnumerator<'K, 'V, _>(root, tupleGetter)
    
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member x.GetStructEnumerator() = new HashMapEnumerator<'K, 'V, _>(root, valueTupleGetter)

    interface System.Collections.IEnumerable with
        member x.GetEnumerator() = x.GetEnumerator() :> _
            
    interface System.Collections.Generic.IEnumerable<'K * 'V> with
        member x.GetEnumerator() = x.GetEnumerator() :> _
        
    interface System.Collections.Generic.IReadOnlyCollection<'K * 'V> with
        member x.Count = x.Count
        
    interface System.Collections.Generic.ICollection<'K * 'V> with
        member x.IsReadOnly = true
        member x.Add(_) = failwith "readonly"
        member x.Remove(_) = failwith "readonly"
        member x.Clear() = failwith "readonly"
        member x.Contains((k, v)) =
            match x.TryFindV k with
            | ValueSome vv -> DefaultEquality.equals vv v
            | ValueNone -> false
        member x.Count = x.Count
        member x.CopyTo(dst : ('K * 'V)[], index : int) = x.CopyTo(dst, index)

and [<Sealed>] internal HashMapProxy<'K, 'V>(map : HashMap<'K, 'V>) =
    [<DebuggerBrowsable(DebuggerBrowsableState.RootHidden)>]
    member x.Items = 
        map.ToSeqV() 
        |> Seq.map (fun struct(k,v) -> KeyValuePairDebugFriendly(KeyValuePair(k, v))) 
        |> Seq.truncate 10000 
        |> Seq.toArray

and 
    [<Sealed; DebuggerDisplay("{keyValue.Value}", Name = "[{keyValue.Key}]", Type = "")>]
    internal KeyValuePairDebugFriendly<'K, 'V>(keyValue : KeyValuePair<'K, 'V>) =

        [<DebuggerBrowsable(DebuggerBrowsableState.RootHidden)>]
        member x.KeyValue = keyValue

/// The union of any number of sets, taken in their order. Consecutive sets with a single element are gathered
/// and built at once: that costs a fraction of a union (or an add) per element.
[<Sealed>]
type internal HashSetUnion<'K>() =
    let cmp = DefaultEqualityComparer<'K>.Instance
    let mutable res : SetNode<'K> = null
    // the first single element is kept as it is: a builder is only worth it from the second one on
    let mutable first : SetNode<'K> = null
    let mutable more : BulkBuilder<'K, int> = null

    member private x.Flush() =
        if not (isNull more) then
            res <- SetNode.union cmp res (more.Build())
            more <- null
        elif not (isNull first) then
            res <- SetNode.union cmp res first
        first <- null

    member x.Add(set : HashSet<'K>) =
        let root = set.Root
        if not (isNull root) then
            if root.Count > 1 then
                x.Flush()
                res <- SetNode.union cmp res root
            elif not (isNull more) then
                more.Add root.Keys.[0]
            elif isNull first then
                first <- root
            else
                more <- BulkBuilder.set cmp 16
                more.Add first.Keys.[0]
                more.Add root.Keys.[0]

    member x.Result =
        x.Flush()
        HashSet<'K>(cmp, res)

/// The union of any number of maps, taken in their order (later values win). See HashSetUnion.
[<Sealed>]
type internal HashMapUnion<'K, 'V>() =
    let cmp = DefaultEqualityComparer<'K>.Instance
    let mutable res : SetNode<'K> = null
    let mutable first : SetNode<'K> = null
    let mutable more : BulkBuilder<'K, 'V> = null

    member private x.Flush() =
        if not (isNull more) then
            res <- MapNode.union<'K, 'V> cmp res (more.Build())
            more <- null
        elif not (isNull first) then
            res <- MapNode.union<'K, 'V> cmp res first
        first <- null

    member x.Add(map : HashMap<'K, 'V>) =
        let root = map.Root
        if not (isNull root) then
            if root.Count > 1 then
                x.Flush()
                res <- MapNode.union<'K, 'V> cmp res root
            elif not (isNull more) then
                more.Add(root.Keys.[0], (asMap<'K, 'V> root).Values.[0])
            elif isNull first then
                first <- root
            else
                more <- BulkBuilder.map cmp 16
                more.Add(first.Keys.[0], (asMap<'K, 'V> first).Values.[0])
                more.Add(root.Keys.[0], (asMap<'K, 'V> root).Values.[0])

    member x.Result =
        x.Flush()
        HashMap<'K, 'V>(cmp, res)

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
[<RequireQualifiedAccess>]
module HashSet =
    
    /// The empty set.
    [<GeneralizableValue>]
    let empty<'T> = HashSet<'T>.Empty

    /// The number of elements in the set `O(1)`
    let inline count (set : HashSet<'T>) = set.Count
    
    /// Is the set empty? `O(1)`
    let inline isEmpty (set : HashSet<'T>) = set.IsEmpty
    
    /// Creates a set with a single entry.
    /// `O(1)`
    let inline single (element : 'T) = HashSet.Single(element)
    
    /// Creates a set with all entries from the seq.
    /// `O(N)`
    let inline ofSeq (elements : seq<'T>) = HashSet.OfSeq elements
    
    /// Creates a set with all entries from the Set.
    /// `O(N)`
    let inline ofSet (set: Set<'T>) = HashSet.OfSeq set
    
    /// Creates a set with all entries from the list.
    /// `O(N)`
    let inline ofList (elements : list<'T>) = HashSet.OfList elements
    
    /// Creates a set with all entries from the array.
    /// `O(N)`
    let inline ofArray (elements : 'T[]) = HashSet.OfArray elements
    
    /// Adds the given value. `O(1)`
    let inline add (value : 'T) (set : HashSet<'T>) = set.Add(value)
    
    /// Removes the given value. `O(1)`
    let inline remove (value : 'T) (set : HashSet<'T>) = set.Remove value
    
    /// Tries to remove the given value from the set and returns the rest of the set.
    /// `O(1)`       
    let inline tryRemove (value : 'T) (set : HashSet<'T>) = set.TryRemove value
    let inline tryRemoveV (value : 'T) (set : HashSet<'T>) = set.TryRemoveV value
    let inline alter (value : 'T) (update : bool -> bool) (m : HashSet<'T>) = m.Alter(value, update)
        
        
    /// Applies the iter function to all entries of the set.
    /// `O(N)`
    let inline iter (action : 'T -> unit) (set : HashSet<'T>) = set.Iter action

    /// Folds over all entries of the set.
    /// Note that the order for elements is undefined.
    /// `O(N)`
    let inline fold (folder : 'S -> 'T -> 'S) (state : 'S) (set : HashSet<'T>) = set.Fold(folder, state)
    
    /// Tests whether an entry making the predicate true exists.
    /// `O(N)`
    let inline exists (predicate : 'T -> bool) (set : HashSet<'T>) = set.Exists predicate

    /// Tests whether all entries fulfil the given predicate.
    /// `O(N)`
    let inline forall (predicate : 'T -> bool) (set : HashSet<'T>) = set.Forall predicate
    
    /// Creates a new set by applying the given function to all entries.
    /// `O(N)`
    let inline map (mapping : 'T -> 'U) (set : HashSet<'T>) = set.Map mapping

    /// Creates a new set by applying the given function to all entries.
    /// `O(N)`
    let inline choose (mapping : 'T -> option<'U>) (set : HashSet<'T>) = set.Choose mapping
    
    /// Creates a new set by applying the given function to all entries.
    /// `O(N)`
    let inline chooseV (mapping : 'T -> voption<'U>) (set : HashSet<'T>) = set.ChooseV mapping
    
    /// Creates a new set that contains all entries for which predicate was true.
    /// `O(N)`
    let inline filter (predicate : 'T -> bool) (set : HashSet<'T>) = set.Filter predicate

    /// Creates a new set by applying the given function to all entries and unions the results.
    let collect (mapping : 'T -> HashSet<'U>) (set : HashSet<'T>) =
        let res = HashSetUnion<'U>()
        SetNode.iter (fun k -> res.Add(mapping k)) set.Root
        res.Result

    /// Tests if an entry for the given key exists. `O(1)`
    let inline contains (value : 'T) (set : HashSet<'T>) = set.Contains value
            
    /// Returns the first element in the set
    let inline head (set : HashSet<'T>) : 'T = set.First()

    /// Creates a seq holding all values.
    /// `O(N)`
    let inline toSeq (set : HashSet<'K>) = set :> seq<_>
    
    /// Creates a list holding all values.
    /// `O(N)`
    let inline toList (set : HashSet<'K>) = set.ToList()
    
    /// Creates an array holding all values.
    /// `O(N)`
    let inline toArray (set : HashSet<'K>) = set.ToArray()
        
    /// Creates a Set holding all entries contained in the HashSet.
    /// `O(N * log N)`
    let inline toSet (set: HashSet<'T>) =
        set |> Set.ofSeq

    /// Creates a new set containing all elements from set1 and set2.
    /// `O(N + M)`  
    let inline union (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.UnionWith set2
 
    /// Creates a new set containing all elements that are in set1 AND set2.
    /// `O(N + M)`  
    let inline intersect (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.IntersectWith set2
    
    /// Creates a new set containing all elements that are either in set1 or set2 (but not in both)
    /// `O(N + M)`  
    let inline xor (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.SymmetricExceptWith set2
    
    /// Creates a new set containing all elements from set1 that are not int set2.
    /// `O(N + M)`  
    let inline difference (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.ExceptWith set2
    
    /// Returns the number of elements that are in both sets.
    let inline intersectionCount (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.IntersectionCount set2
    
    /// Creates a new set containing all elements that are in at least one of the given sets.
    let unionMany (sets : #seq<HashSet<'T>>) =
        let res = HashSetUnion<'T>()
        for s in sets do res.Add s
        res.Result
            
    /// Creates a new set containing all elements that are in all the given sets.
    let intersectMany (sets : #seq<HashSet<'T>>) =
        use e = sets.GetEnumerator()
        if e.MoveNext() then
            let mutable s = e.Current
            while e.MoveNext() do s <- intersect s e.Current
            s
        else
            empty

    /// Checks if the two sets are equal. `O(N)`
    let inline equals (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.SetEquals set2
    
    /// Checks if the two sets have at least one element in common. `O(N)`
    let inline overlaps (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.Overlaps set2

    /// Checks if all elements from `set1` are in `set2`. `O(N)`
    let inline isSubset (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.IsSubsetOf set2

    /// Checks if all elements from `set1` are in `set2` and `set2` contains at least one element that is not in `set1`. `O(N)`
    let inline isProperSubset (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.IsProperSubsetOf set2

    /// Checks if all elements from `set2` are in `set1`. `O(N)`
    let inline isSuperset (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.IsSupersetOf set2

    /// Checks if all elements from `set2` are in `set1` and `set1` contains at least one element that is not in `set3`. `O(N)`
    let inline isProperSuperset (set1 : HashSet<'T>) (set2 : HashSet<'T>) = set1.IsProperSupersetOf set2

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
[<RequireQualifiedAccess>]
module HashMap =
    /// the empty map.
    [<GeneralizableValue>]
    let empty<'K, 'V> = HashMap<'K, 'V>.Empty

    /// The number of elements in the map `O(1)`
    let inline count (map : HashMap<'K, 'V>) = map.Count
    
    /// Is the map empty? `O(1)`
    let inline isEmpty (map : HashMap<'K, 'V>) = map.IsEmpty

    /// Are the two maps equal? `O(min(N, M))`
    let inline equals (map1 : HashMap<'K, 'V>) (map2 : HashMap<'K, 'V>) = map1.Equals map2
    
    /// Creates a map with a single entry. `O(1)`
    let inline single (key : 'K) (value : 'V) : HashMap<'K, 'V> = HashMap.Single(key, value)
    
    /// Creates a map with all entries from the seq. `O(N)`
    let inline ofSeq (elements : seq<'K * 'V>) = HashMap.OfSeq elements
    
    /// Creates a map with all entries from the list. `O(N)`
    let inline ofList (elements : list<'K * 'V>) = HashMap.OfList elements
    
    /// Creates a map with all entries from the array. `O(N)`
    let inline ofArray (elements : ('K * 'V)[]) = HashMap.OfArray elements
    
    #if !FABLE_COMPILER
    /// Creates a map with all entries from the seq. `O(N)`
    let inline ofSeqV (elements : seq<struct('K * 'V)>) = HashMap.OfSeq elements
    
    /// Creates a map with all entries from the list. `O(N)`
    let inline ofListV (elements : list<struct('K * 'V)>) = HashMap.OfList elements
    
    /// Creates a map with all entries from the array. `O(N)`
    let inline ofArrayV (elements : struct('K * 'V)[]) = HashMap.OfArray elements
    #endif

    /// Creates a map with all entries from the map. `O(N)`
    let inline ofMap (elements : Map<'K, 'V>) = elements |> Map.toSeq |> HashMap.OfSeq

    /// Adds or updates the entry for the given key. `O(1)`
    let inline add k v (m : HashMap<'K, 'V>) = m.Add(k, v)

    /// Removes the entry for the given key. `O(1)`
    let inline remove k (m : HashMap<'K, 'V>) = m.Remove k
 
    /// Tries to remove the entry for the given key from the map and returns its value and the rest of the map.
    /// `O(1)`
    let inline tryRemove k (m : HashMap<'K, 'V>) = m.TryRemove k

    /// Tries to remove the entry for the given key from the map and returns its value and the rest of the map.
    /// `O(1)`
    let inline tryRemoveV k (m : HashMap<'K, 'V>) = m.TryRemoveV k

    
    /// Adds, deletes or updates the entry for the given key.
    /// The update functions gets the optional old value and may optionally return
    /// A new value (or None for deleting the entry).
    /// `O(1)`
    let inline alter k update (m : HashMap<'K, 'V>) = m.Alter(k, update)
    
    /// Adds, deletes or updates the entry for the given key.
    /// The update functions gets the optional old value and may optionally return
    /// A new value (or None for deleting the entry).
    /// `O(1)`
    let inline alterV k update (m : HashMap<'K, 'V>) = m.AlterV(k, update)
    
    /// Adds or updates the entry for the given key.
    /// The update functions gets the optional old value and returns a new value for the key.
    /// `O(1)`
    let inline update k update (m : HashMap<'K, 'V>) = m.Alter(k, update >> Some)
    
    /// Adds or updates the entry for the given key.
    /// The update functions gets the optional old value and returns a new value for the key.
    /// `O(1)`
    let inline updateV k update (m : HashMap<'K, 'V>) = m.AlterV(k, update >> ValueSome)
    
    /// Tests if an entry for the given key exists. `O(1)`
    let inline containsKey k (m : HashMap<'K, 'V>) = m.ContainsKey k

    /// Tries to find the value for the given key.
    /// `O(1)`
    let inline tryFind k (m : HashMap<'K, 'V>) = m.TryFind k

    /// Tries to find the value for the given key.
    /// `O(1)`
    let inline tryFindV k (m : HashMap<'K, 'V>) = m.TryFindV k
    
    /// Finds the value for the given key and raises KeyNotFoundException on failure.
    /// `O(1)`
    let inline find k (m : HashMap<'K, 'V>) = 
        match m.TryFindV k with
        | ValueSome v -> v
        | ValueNone -> raise <| KeyNotFoundException()

    /// Tests whether all entries fulfil the given predicate.
    /// `O(N)`
    let inline forall predicate (m : HashMap<'K, 'V>) = m.Forall predicate
    
    /// Tests whether an entry making the predicate true exists.
    /// `O(N)`
    let inline exists predicate (m : HashMap<'K, 'V>) = m.Exists predicate
    
    /// Creates a new map (with the same keys) by applying the given function to all entries.
    /// `O(N)`
    let inline map mapping (m : HashMap<'K, 'V>) = m.Map mapping
    
    /// Creates a new map (with the same keys) by applying the given function to all entries.
    /// `O(N)`
    let inline choose mapping (m : HashMap<'K, 'V>) = m.Choose mapping
    
    /// Creates a new map (with the same keys) by applying the given function to all entries.
    /// `O(N)`
    let inline chooseV mapping (m : HashMap<'K, 'V>) = m.ChooseV mapping
    
    /// Creates a new map (with the same keys) that contains all entries for which predicate was true.
    /// `O(N)`
    let inline filter predicate (m : HashMap<'K, 'V>) = m.Filter predicate
    
    /// Applies the iter function to all entries of the map.
    /// `O(N)`
    let inline iter (action : 'K -> 'V -> unit) (m : HashMap<'K, 'V>) = m.Iter(action)
    
    /// Folds over all entries of the map.
    /// Note that the order for elements is undefined.
    /// `O(N)`
    let inline fold (folder : 'S -> 'K -> 'V -> 'S) (state : 'S) (m : HashMap<'K, 'V>) = m.Fold(folder, state)

    /// Creates a list holding all tuples contained in the map. `O(N)`
    let inline toList (m : HashMap<'K, 'V>) = m.ToList()
    
    /// Creates a list holding all tuples contained in the map. `O(N)`
    let inline toListV (m : HashMap<'K, 'V>) = m.ToListV()

    /// Creates a list holding all keys contained in the map. `O(N)`
    let inline toKeyList (m : HashMap<'K, 'V>) = m.ToKeyList()    
    
    /// Creates a list holding all values contained in the map. `O(N)`
    let inline toValueList (m : HashMap<'K, 'V>) = m.ToValueList()

    /// Creates an array holding all tuples contained in the map. `O(N)`
    let inline toArray (m : HashMap<'K, 'V>) = m.ToArray()

    /// Creates an array holding all tuples contained in the map. `O(N)`
    let inline toArrayV (m : HashMap<'K, 'V>) = m.ToArrayV()

    /// Creates an array holding all keys contained in the map. `O(N)`
    let inline toKeyArray (m : HashMap<'K, 'V>) = m.ToKeyArray()

    /// Creates an array holding all values contained in the map. `O(N)`
    let inline toValueArray (m : HashMap<'K, 'V>) = m.ToValueArray()

    /// Creates a seq holding all tuples contained in the map. `O(N)`
    let inline toSeq (m : HashMap<'K, 'V>) = m.ToSeq()

    /// Creates a seq holding all tuples contained in the map. `O(N)`
    let inline toSeqV (m : HashMap<'K, 'V>) = m.ToSeqV()

    /// Creates a seq holding all keys contained in the map. `O(N)`
    let inline toKeySeq (m : HashMap<'K, 'V>) = m.ToKeySeq()

    /// Creates a seq holding all values contained in the map. `O(N)`
    let inline toValueSeq (m : HashMap<'K, 'V>) = m.ToValueSeq()

    /// Creates a Map holding all tuples contained in the map. `O(N * log N)`
    let inline toMap (m : HashMap<'K, 'V>) = m.ToSeq() |> Map.ofSeq
    
    /// Creates a HashSet holding all keys contained in the map. `O(1)`
    let inline keys (m : HashMap<'K, 'V>) = m.GetKeys()

    /// Applies the given mapping function to all elements of the two maps. `O(N + M)`
    let inline choose2V (mapping : 'K -> voption<'T1> -> voption<'T2> -> voption<'R>) (l : HashMap<'K, 'T1>) (r : HashMap<'K, 'T2>) = l.Choose2V(r, mapping)
    
    /// Applies the given mapping function to all elements of the two maps. `O(N + M)`
    let inline choose2 (mapping : 'K -> option<'T1> -> option<'T2> -> option<'R>) (l : HashMap<'K, 'T1>) (r : HashMap<'K, 'T2>) = l.Choose2(r, mapping)
    
    /// returns only the keys that are in both maps together with their tuples values. `O(N + M)`
    let inline intersect (l : HashMap<'K, 'T1>) (r : HashMap<'K, 'T2>) = l.Intersect(r)
    
    /// Applies the given mapping function to overlapping elements of the two maps. `O(N + M)`
    let inline intersectWith (mapping : 'K -> 'T1 -> 'T2 -> 'R) (l : HashMap<'K, 'T1>) (r : HashMap<'K, 'T2>) = l.IntersectWith(r, mapping)
    
    /// Returns the number of elements that are in both sets.
    let inline intersectionCount (map1 : HashMap<'K, 'T1>) (map2 : HashMap<'K, 'T2>) = map1.IntersectionCount map2
    
    /// Applies the given mapping function to all elements of the two maps. `O(N + M)`
    let inline map2V (mapping : 'K -> voption<'T1> -> voption<'T2> -> 'R) (l : HashMap<'K, 'T1>) (r : HashMap<'K, 'T2>) = l.Map2V(r, mapping)
    
    /// Applies the given mapping function to all elements of the two maps. `O(N + M)`
    let inline map2 (mapping : 'K -> option<'T1> -> option<'T2> -> 'R) (l : HashMap<'K, 'T1>) (r : HashMap<'K, 'T2>) = l.Map2(r, mapping)

    
    /// Creates a new map containing all elements from l and r.
    /// Colliding entries are taken from r.
    /// `O(N + M)`  
    let inline union (map1 : HashMap<'K, 'V>) (map2 : HashMap<'K, 'V>) = map1.UnionWith(map2)
    
    /// Creates a new map containing all elements from l and r.
    /// Colliding entries are resolved using the given function.
    /// `O(N + M)`  
    let inline unionWith (resolve : 'K -> 'V -> 'V -> 'V) (map1 : HashMap<'K, 'V>) (map2 : HashMap<'K, 'V>) = map1.UnionWith(map2, resolve)
    
    /// Creates a new map by unioning all the given maps.
    let unionMany (maps : #seq<HashMap<'K, 'V>>) = 
        let res = HashMapUnion<'K, 'V>()
        for m in maps do res.Add m
        res.Result


    //let inline computeDelta (a : HashMap<'K, 'V>) (b : HashMap<'K, 'V>) = a.ComputeDeltaTo b
    //let inline applyDelta (state : HashMap<'K, 'V>) (delta : HashMap<'K, ElementOperation<'V>>) = state.ApplyDelta delta

