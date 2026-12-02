namespace Hamt.Adaptive

open System
open System.Collections.Generic
open System.Numerics
open System.Runtime.CompilerServices

// Path compressed hash trie with 32 slots per level.
//
// The hash of a key is its comparer's hash code rotated left by two bits. The trie consumes five bits of it per
// level, highest bits first: the levels have the shifts 27, 22, 17, 12, 7 and 2. Keys whose hashes agree in the
// bits 2..31 end up in a bucket node (a plain list of keys). In terms of the comparer's hash code the bits 25..29
// are consumed first and the bits 0..4 last, so keys with consecutive hash codes are neighbours in one leaf, and
// its two highest bits only tell keys inside a bucket apart.
//
// A node stores its inline entries (Keys, and Values for maps) and its child nodes in separate compact arrays
// that are indexed via the popcount of DataMap / NodeMap. A bucket has DataMap = NodeMap = 0.
//
// A node sits at the level of the highest five bit group in which the hashes of its keys differ, so a child can
// be any number of levels below its parent. Head tells where it is:
//  * trie node: the lowest five bits hold the shift, the bits from shift + 5 upwards hold the hash bits shared
//    by all of its keys (the prefix), the bits in between are zero
//  * bucket: the bits 2..31 hold the hash bits shared by all of its keys, the bits 0 and 1 are zero
//
// Invariants (they make the structure canonical for a given set of keys):
//  * the empty collection is represented by null
//  * every node except the root holds at least two keys
//  * a trie node with at least two keys uses at least two slots (otherwise its only child takes its place)
//  * a root with a single key is a trie node at the top level (which needs no prefix)
//  * arrays are null instead of empty
//
// MapNode inherits SetNode and only adds the Values array, so the trie of a map is a valid set
// of its keys (HashMap.GetKeys is O(1)).
module internal HashImplementation =

    /// hash bits per trie level (a node has Width = 2^Bits slots)
    [<Literal>]
    let Bits = 5
    [<Literal>]
    let Width = 32
    [<Literal>]
    let SlotMask = 31u
    /// the number of trie levels
    [<Literal>]
    let Levels = 6
    /// the shift of the highest trie level
    [<Literal>]
    let TopShift = 27
    /// the shift buckets would have as a level below the lowest one: their prefix starts at bit BucketShift + Bits
    [<Literal>]
    let BucketShift = -3

    let inline combineHash (a : int) (b : int) =
        uint32 a ^^^ uint32 b + 0x9e3779b9u + ((uint32 a) <<< 6) + ((uint32 a) >>> 2) |> int

    /// The hash all nodes are organized by.
    let inline hashOf (cmp : IEqualityComparer<'K>) (key : 'K) = BitOperations.RotateLeft(uint32 (cmp.GetHashCode key), 2)
    /// The slot of a hash at the level with the given shift. Only the lowest five bits of the shift count, so
    /// the Head of a trie node can be passed as it is.
    let inline slotBit (hash : uint32) (shift : int) = 1u <<< int ((hash >>> shift) &&& SlotMask)
    /// The head of the trie node with the given shift above the hash.
    let inline headOf (hash : uint32) (shift : int) = (hash &&& ~~~((2u <<< (shift + 4)) - 1u)) ||| uint32 shift
    /// Does the hash differ from the prefix of the node with the given head and shift? Instead of a hash, the
    /// head of a node at a lower level tells whether that node is outside as a whole.
    let inline outside (hash : uint32) (head : uint32) (shift : int) = uint64 (hash ^^^ head) >>> (shift + Bits) <> 0UL
    /// The shift of the level at which a hash leaves the prefix of the node with the given head and shift:
    /// the level of the highest differing bit (diff holds the differing bits and has one above the node).
    let inline splitShift (diff : uint32) (shift : int) = shift + Bits + (BitOperations.Log2 (diff >>> (shift + Bits)) / Bits) * Bits
    let inline indexOf (bitmap : uint32) (bit : uint32) = BitOperations.PopCount (bitmap &&& (bit - 1u))
    let inline same (a : 'T) (b : 'T) = Object.ReferenceEquals(a, b)
    /// Physical identity: equal references or equal values of a value type.
    let inline identical (isValue : bool) (a : 'T) (b : 'T) =
        if isValue then EqualityComparer<'T>.Default.Equals(a, b)
        else Object.ReferenceEquals(a, b)

    [<AllowNullLiteral>]
    type SetNode<'K> =
        val mutable public Head : uint32
        val mutable public DataMap : uint32
        val mutable public NodeMap : uint32
        val mutable public Count : int
        val mutable public Keys : 'K[]
        val mutable public Children : SetNode<'K>[]

        new(head : uint32, dataMap : uint32, nodeMap : uint32, count : int, keys : 'K[], children : SetNode<'K>[]) =
            { Head = head; DataMap = dataMap; NodeMap = nodeMap; Count = count; Keys = keys; Children = children }

    [<AllowNullLiteral; Sealed>]
    type MapNode<'K, 'V> =
        inherit SetNode<'K>
        val mutable public Values : 'V[]

        new(head : uint32, dataMap : uint32, nodeMap : uint32, count : int, keys : 'K[], values : 'V[], children : SetNode<'K>[]) =
            { inherit SetNode<'K>(head, dataMap, nodeMap, count, keys, children); Values = values }

    let inline asMap<'K, 'V> (n : SetNode<'K>) : MapNode<'K, 'V> = Unsafe.As<MapNode<'K, 'V>> n
    let inline size (n : SetNode<'K>) = if isNull n then 0 else n.Count
    let inline isBucket (n : SetNode<'K>) = (n.DataMap ||| n.NodeMap) = 0u
    let inline shiftOf (n : SetNode<'K>) = if isBucket n then BucketShift else int (n.Head &&& SlotMask)
    /// The top level slot of the hashes below a node with the given head: its only data slot when the node
    /// is at the top level itself, otherwise the prefix tells.
    let inline topSlot (head : uint32) (dataMap : uint32) = if head = uint32 TopShift then dataMap else 1u <<< int (head >>> TopShift)

    module Arr =
        let outOfRange () = raise (IndexOutOfRangeException())

        /// arr.[index] <- value without the type check of a store into an array of references. That check is a
        /// call per store, and it takes its slow path whenever the stored object is not exactly of the element
        /// type (every MapNode stored in an array of SetNodes). All arrays here are created with exactly the
        /// element type they are used with, so it cannot fail.
        let inline put (arr : 'T[]) (index : int) (value : 'T) =
            if uint32 index >= uint32 arr.Length then outOfRange ()
            let slot = &Unsafe.Add(&System.Runtime.InteropServices.MemoryMarshal.GetArrayDataReference arr, index)
            slot <- value

        /// The first count elements.
        let take (arr : 'T[]) (count : int) : 'T[] =
            let res = Array.zeroCreate count
            ReadOnlySpan<'T>(arr, 0, count).CopyTo(Span<'T>(res))
            res

        /// The elements of a followed by those of b.
        let append (a : 'T[]) (b : 'T[]) : 'T[] =
            let res = Array.zeroCreate (a.Length + b.Length)
            ReadOnlySpan<'T>(a).CopyTo(Span<'T>(res))
            ReadOnlySpan<'T>(b).CopyTo(Span<'T>(res, a.Length, b.Length))
            res

        /// Two arrays whose elements belong to the bits of two disjoint maps as one array for the bits of both.
        let merge (aMap : uint32) (a : 'T[]) (bMap : uint32) (b : 'T[]) : 'T[] =
            // often the elements of one array come first as a whole
            if aMap < (bMap &&& (0u - bMap)) then
                append a b
            elif bMap < (aMap &&& (0u - aMap)) then
                append b a
            else
                let res = Array.zeroCreate (a.Length + b.Length)
                let mutable rest = aMap ||| bMap
                let mutable ai = 0
                let mutable bi = 0
                while rest <> 0u do
                    let bit = rest &&& (0u - rest)
                    rest <- rest ^^^ bit
                    if aMap &&& bit <> 0u then
                        put res (ai + bi) a.[ai]
                        ai <- ai + 1
                    else
                        put res (ai + bi) b.[bi]
                        bi <- bi + 1
                res

        let insert (arr : 'T[]) (index : int) (value : 'T) : 'T[] =
            if isNull arr then
                let res = Array.zeroCreate 1
                put res 0 value
                res
            else
                let res = Array.zeroCreate (arr.Length + 1)
                if index > 0 then ReadOnlySpan<'T>(arr, 0, index).CopyTo(Span<'T>(res))
                put res index value
                let r = arr.Length - index
                if r > 0 then ReadOnlySpan<'T>(arr, index, r).CopyTo(Span<'T>(res, index + 1, r))
                res

        let remove (arr : 'T[]) (index : int) : 'T[] =
            let len = arr.Length - 1
            if len = 0 then
                null
            else
                let res = Array.zeroCreate len
                if index > 0 then ReadOnlySpan<'T>(arr, 0, index).CopyTo(Span<'T>(res))
                let r = len - index
                if r > 0 then ReadOnlySpan<'T>(arr, index + 1, r).CopyTo(Span<'T>(res, index, r))
                res

        let set (arr : 'T[]) (index : int) (value : 'T) : 'T[] =
            let res = Array.zeroCreate arr.Length
            ReadOnlySpan<'T>(arr).CopyTo(Span<'T>(res))
            put res index value
            res

        let pair (a : 'T) (b : 'T) : 'T[] =
            let res = Array.zeroCreate 2
            put res 0 a
            put res 1 b
            res

        let single (a : 'T) : 'T[] =
            let res = Array.zeroCreate 1
            put res 0 a
            res

        let indexOfKey (cmp : IEqualityComparer<'K>) (key : 'K) (keys : 'K[]) (offset : int) (count : int) =
            let mutable i = offset
            let e = offset + count
            let mutable res = -1
            while i < e do
                if cmp.Equals(keys.[i], key) then
                    res <- i
                    i <- e
                else
                    i <- i + 1
            res

    /// Collects the content of one trie node. Slots have to be added in ascending order.
    [<AllowNullLiteral; Sealed>]
    type NodeBuilder<'K, 'V>() =
        let keys : 'K[] = Array.zeroCreate Width
        let values : 'V[] = Array.zeroCreate Width
        let nodes : SetNode<'K>[] = Array.zeroCreate Width
        let mutable dataMap = 0u
        let mutable nodeMap = 0u
        let mutable keyCount = 0
        let mutable nodeCount = 0
        let mutable count = 0

        member x.Count = count

        member x.Reset() =
            dataMap <- 0u
            nodeMap <- 0u
            keyCount <- 0
            nodeCount <- 0
            count <- 0

        member x.Clear() =
            if keyCount > 0 then
                if RuntimeHelpers.IsReferenceOrContainsReferences<'K>() then Array.Clear(keys, 0, keyCount)
                if RuntimeHelpers.IsReferenceOrContainsReferences<'V>() then Array.Clear(values, 0, keyCount)
            if nodeCount > 0 then Array.Clear(nodes, 0, nodeCount)
            x.Reset()

        member x.AddKey(bit : uint32, key : 'K) =
            Arr.put keys keyCount key
            keyCount <- keyCount + 1
            dataMap <- dataMap ||| bit
            count <- count + 1

        member x.AddEntry(bit : uint32, key : 'K, value : 'V) =
            Arr.put keys keyCount key
            Arr.put values keyCount value
            keyCount <- keyCount + 1
            dataMap <- dataMap ||| bit
            count <- count + 1

        /// Adds a child that is known to hold at least two keys.
        member x.AddNode(bit : uint32, node : SetNode<'K>) =
            Arr.put nodes nodeCount node
            nodeCount <- nodeCount + 1
            nodeMap <- nodeMap ||| bit
            count <- count + node.Count

        member x.AddSetChild(bit : uint32, node : SetNode<'K>) =
            if not (isNull node) then
                if node.Count = 1 then x.AddKey(bit, node.Keys.[0])
                else x.AddNode(bit, node)

        member x.AddMapChild(bit : uint32, node : SetNode<'K>) =
            if not (isNull node) then
                if node.Count = 1 then x.AddEntry(bit, node.Keys.[0], (asMap<'K, 'V> node).Values.[0])
                else x.AddNode(bit, node)

        /// Removes the only entry (Count = 1).
        member x.TakeSingle(key : byref<'K>, value : byref<'V>) =
            key <- keys.[0]
            value <- values.[0]
            x.Clear()

        /// The node with the given head holding the collected content. A single child is the result itself.
        member x.ToSetNode(head : uint32) : SetNode<'K> =
            if count = 0 then
                null
            elif keyCount = 0 && nodeCount = 1 then
                let res = nodes.[0]
                x.Clear()
                res
            else
                let k = if keyCount > 0 then Arr.take keys keyCount else null
                let c = if nodeCount > 0 then Arr.take nodes nodeCount else null
                let res = SetNode<'K>(head, dataMap, nodeMap, count, k, c)
                x.Clear()
                res

        /// The node with the given head holding the collected content. A single child is the result itself.
        member x.ToMapNode(head : uint32) : SetNode<'K> =
            if count = 0 then
                null
            elif keyCount = 0 && nodeCount = 1 then
                let res = nodes.[0]
                x.Clear()
                res
            else
                let k = if keyCount > 0 then Arr.take keys keyCount else null
                let v = if keyCount > 0 then Arr.take values keyCount else null
                let c = if nodeCount > 0 then Arr.take nodes nodeCount else null
                let res = MapNode<'K, 'V>(head, dataMap, nodeMap, count, k, v, c) :> SetNode<'K>
                x.Clear()
                res

        /// The node holding the collected content plus the entries (slots dKeys) and children (slots dNodes)
        /// of a, which are taken over as they are. The slots must not overlap the collected ones and there has
        /// to be more than a single entry. A single child is the result itself.
        member x.ToNodeWith(isMap : bool, head : uint32, a : SetNode<'K>, dKeys : uint32, dNodes : uint32) : SetNode<'K> =
            let newData = dataMap ||| dKeys
            let newNode = nodeMap ||| dNodes
            if newData = 0u && (newNode &&& (newNode - 1u)) = 0u then
                let res = if nodeCount > 0 then nodes.[0] else a.Children.[indexOf a.NodeMap dNodes]
                x.Clear()
                res
            else
                let mutable cnt = count
                let mutable k : 'K[] = null
                let mutable v : 'V[] = null
                let mutable c : SetNode<'K>[] = null
                if dKeys = 0u then
                    if keyCount > 0 then
                        k <- Arr.take keys keyCount
                        if isMap then v <- Arr.take values keyCount
                else
                    let aData = a.DataMap
                    let ak = a.Keys
                    let av = if isMap then (asMap<'K, 'V> a).Values else null
                    cnt <- cnt + BitOperations.PopCount dKeys
                    if dataMap = 0u && dKeys = aData then
                        k <- ak
                        v <- av
                    elif dataMap = 0u then
                        // a selection of the entries of a
                        k <- Array.zeroCreate (BitOperations.PopCount dKeys)
                        if isMap then v <- Array.zeroCreate k.Length
                        let mutable rest = dKeys
                        let mutable o = 0
                        while rest <> 0u do
                            let ai = indexOf aData (rest &&& (0u - rest))
                            rest <- rest &&& (rest - 1u)
                            Arr.put k o ak.[ai]
                            if isMap then Arr.put v o av.[ai]
                            o <- o + 1
                    else
                        let n = BitOperations.PopCount newData
                        k <- Array.zeroCreate n
                        if isMap then v <- Array.zeroCreate n
                        let mutable rest = newData
                        let mutable o = 0
                        let mutable bi = 0
                        while rest <> 0u do
                            let bit = rest &&& (0u - rest)
                            rest <- rest ^^^ bit
                            if dKeys &&& bit <> 0u then
                                let ai = indexOf aData bit
                                Arr.put k o ak.[ai]
                                if isMap then Arr.put v o av.[ai]
                            else
                                Arr.put k o keys.[bi]
                                if isMap then Arr.put v o values.[bi]
                                bi <- bi + 1
                            o <- o + 1
                if dNodes = 0u then
                    if nodeCount > 0 then c <- Arr.take nodes nodeCount
                else
                    let aNode = a.NodeMap
                    let ac = a.Children
                    if nodeMap = 0u && dNodes = aNode then
                        c <- ac
                        cnt <- cnt + a.Count - (if isNull a.Keys then 0 else a.Keys.Length)
                    else
                        // the keys below the deferred children, touching as few children as possible
                        let others = aNode &&& ~~~dNodes
                        if BitOperations.PopCount others < BitOperations.PopCount dNodes then
                            let mutable sum = a.Count - (if isNull a.Keys then 0 else a.Keys.Length)
                            let mutable r = others
                            while r <> 0u do
                                let bit = r &&& (0u - r)
                                r <- r ^^^ bit
                                sum <- sum - ac.[indexOf aNode bit].Count
                            cnt <- cnt + sum
                        else
                            let mutable r = dNodes
                            while r <> 0u do
                                let bit = r &&& (0u - r)
                                r <- r ^^^ bit
                                cnt <- cnt + ac.[indexOf aNode bit].Count
                        if newNode = aNode then
                            // same layout: a's children with a few replaced
                            c <- Array.zeroCreate ac.Length
                            ReadOnlySpan<SetNode<'K>>(ac).CopyTo(Span<SetNode<'K>>(c))
                            let mutable r = nodeMap
                            let mutable bi = 0
                            while r <> 0u do
                                let bit = r &&& (0u - r)
                                r <- r ^^^ bit
                                Arr.put c (indexOf aNode bit) nodes.[bi]
                                bi <- bi + 1
                        else
                            let n = BitOperations.PopCount newNode
                            c <- Array.zeroCreate n
                            let mutable rest = newNode
                            let mutable o = 0
                            let mutable bi = 0
                            while rest <> 0u do
                                let bit = rest &&& (0u - rest)
                                rest <- rest ^^^ bit
                                if dNodes &&& bit <> 0u then
                                    Arr.put c o ac.[indexOf aNode bit]
                                else
                                    Arr.put c o nodes.[bi]
                                    bi <- bi + 1
                                o <- o + 1
                let res =
                    if isMap then MapNode<'K, 'V>(head, newData, newNode, cnt, k, v, c) :> SetNode<'K>
                    else SetNode<'K>(head, newData, newNode, cnt, k, c)
                x.Clear()
                res

        /// Like ToNodeWith, with entries (slots bKeys) and children (slots bNodes) of b taken over as well.
        /// No array of b becomes a part of the result.
        member x.ToNodeWith(isMap : bool, head : uint32, a : SetNode<'K>, aKeys : uint32, aNodes : uint32, b : SetNode<'K>, bKeys : uint32, bNodes : uint32) : SetNode<'K> =
            let newData = dataMap ||| aKeys ||| bKeys
            let newNode = nodeMap ||| aNodes ||| bNodes
            if newData = 0u && (newNode &&& (newNode - 1u)) = 0u then
                let res =
                    if nodeCount > 0 then nodes.[0]
                    elif aNodes <> 0u then a.Children.[indexOf a.NodeMap aNodes]
                    else b.Children.[indexOf b.NodeMap bNodes]
                x.Clear()
                res
            else
                let mutable cnt = count
                let mutable k : 'K[] = null
                let mutable v : 'V[] = null
                let mutable c : SetNode<'K>[] = null
                if newData = aKeys && aKeys = a.DataMap then
                    // all entries are the ones of a
                    k <- a.Keys
                    if isMap then v <- (asMap<'K, 'V> a).Values
                    cnt <- cnt + BitOperations.PopCount aKeys
                elif newData = (aKeys ||| bKeys) && aKeys = a.DataMap && bKeys = b.DataMap && aKeys <> 0u then
                    // all entries of both nodes
                    cnt <- cnt + a.Keys.Length + b.Keys.Length
                    k <- Arr.merge aKeys a.Keys bKeys b.Keys
                    if isMap then v <- Arr.merge aKeys (asMap<'K, 'V> a).Values bKeys (asMap<'K, 'V> b).Values
                elif newData <> 0u then
                    let n = BitOperations.PopCount newData
                    cnt <- cnt + n - keyCount
                    k <- Array.zeroCreate n
                    if isMap then v <- Array.zeroCreate n
                    let mutable rest = newData
                    let mutable o = 0
                    let mutable i = 0
                    while rest <> 0u do
                        let bit = rest &&& (0u - rest)
                        rest <- rest ^^^ bit
                        if aKeys &&& bit <> 0u then
                            let ai = indexOf a.DataMap bit
                            Arr.put k o a.Keys.[ai]
                            if isMap then Arr.put v o (asMap<'K, 'V> a).Values.[ai]
                        elif bKeys &&& bit <> 0u then
                            let bi = indexOf b.DataMap bit
                            Arr.put k o b.Keys.[bi]
                            if isMap then Arr.put v o (asMap<'K, 'V> b).Values.[bi]
                        else
                            Arr.put k o keys.[i]
                            if isMap then Arr.put v o values.[i]
                            i <- i + 1
                        o <- o + 1
                if newNode = aNodes && aNodes = a.NodeMap then
                    // all children are the ones of a
                    c <- a.Children
                    cnt <- cnt + a.Count - (if isNull a.Keys then 0 else a.Keys.Length)
                elif newNode = (aNodes ||| bNodes) && aNodes = a.NodeMap && bNodes = b.NodeMap && aNodes <> 0u then
                    // all children of both nodes
                    c <- Arr.merge aNodes a.Children bNodes b.Children
                    cnt <- cnt + a.Count - (if isNull a.Keys then 0 else a.Keys.Length) + b.Count - (if isNull b.Keys then 0 else b.Keys.Length)
                elif newNode <> 0u then
                    c <- Array.zeroCreate (BitOperations.PopCount newNode)
                    let mutable rest = newNode
                    let mutable o = 0
                    let mutable i = 0
                    while rest <> 0u do
                        let bit = rest &&& (0u - rest)
                        rest <- rest ^^^ bit
                        if aNodes &&& bit <> 0u then
                            let n = a.Children.[indexOf a.NodeMap bit]
                            cnt <- cnt + n.Count
                            Arr.put c o n
                        elif bNodes &&& bit <> 0u then
                            let n = b.Children.[indexOf b.NodeMap bit]
                            cnt <- cnt + n.Count
                            Arr.put c o n
                        else
                            Arr.put c o nodes.[i]
                            i <- i + 1
                        o <- o + 1
                let res =
                    if isMap then MapNode<'K, 'V>(head, newData, newNode, cnt, k, v, c) :> SetNode<'K>
                    else SetNode<'K>(head, newData, newNode, cnt, k, c)
                x.Clear()
                res

    /// One NodeBuilder and one temporary node per trie level (created when first needed), cached per thread.
    [<AllowNullLiteral; Sealed>]
    type BuilderStack<'K, 'V>() =
        [<ThreadStatic; DefaultValue>]
        static val mutable private cached : BuilderStack<'K, 'V>

        let builders : NodeBuilder<'K, 'V>[] = Array.zeroCreate Levels
        let wrappers : SetNode<'K>[] = Array.zeroCreate Levels
        let singleSet = SetNode<'K>(0u, 0u, 0u, 1, Array.zeroCreate 1, null)
        let singleMap = MapNode<'K, 'V>(0u, 0u, 0u, 1, Array.zeroCreate 1, Array.zeroCreate 1, null)

        [<MethodImpl(MethodImplOptions.NoInlining)>]
        member private x.NewBuilder(level : int) =
            let b = NodeBuilder<'K, 'V>()
            builders.[level] <- b
            b

        [<MethodImpl(MethodImplOptions.NoInlining)>]
        member private x.NewWrapper(level : int) =
            let w = SetNode<'K>(0u, 0u, 0u, 0, null, Array.zeroCreate 1)
            wrappers.[level] <- w
            w

        /// The (empty) builder for the trie level with the given shift. Every user leaves it empty again;
        /// a stack that was abandoned by an exception is never used again.
        /// Whoever fills a builder may use the builders of all lower levels meanwhile: children are always
        /// at a lower level than their parent.
        member x.Get(shift : int) =
            let b = builders.[shift / Bits]
            if isNull b then x.NewBuilder(shift / Bits) else b

        /// The temporary node of the level with the given shift (see Wrap), null when there has been none yet.
        member x.Wrapper(shift : int) = wrappers.[shift / Bits]

        /// Makes the node n the only child of the temporary node of a level above it, so that it can be handled
        /// like a node at that level. The temporary node and its child array must not end up in a result.
        member x.Wrap(shift : int, head : uint32, n : SetNode<'K>) : SetNode<'K> =
            let w = wrappers.[shift / Bits]
            let w = if isNull w then x.NewWrapper(shift / Bits) else w
            w.Head <- head
            w.NodeMap <- slotBit n.Head shift
            w.Count <- n.Count
            w.Children.[0] <- n
            w

        /// Nodes that carry a single entry from a child merge to its parent (which inlines it right away).
        member x.SingleSet = singleSet
        member x.SingleMap = singleMap

        /// Moves the only entry of a builder to SingleSet / SingleMap.
        member x.TakeSingle(isMap : bool, b : NodeBuilder<'K, 'V>) : SetNode<'K> =
            let mutable k = Unchecked.defaultof<'K>
            let mutable v = Unchecked.defaultof<'V>
            b.TakeSingle(&k, &v)
            if isMap then
                singleMap.Keys.[0] <- k
                singleMap.Values.[0] <- v
                singleMap :> SetNode<'K>
            else
                singleSet.Keys.[0] <- k
                singleSet

        static member Rent() =
            let c = BuilderStack<'K, 'V>.cached
            if isNull c then
                BuilderStack<'K, 'V>()
            else
                BuilderStack<'K, 'V>.cached <- null
                c

        /// Drops the references that are left from the last use.
        member x.Release() =
            if RuntimeHelpers.IsReferenceOrContainsReferences<'K>() then
                singleSet.Keys.[0] <- Unchecked.defaultof<'K>
                singleMap.Keys.[0] <- Unchecked.defaultof<'K>
            if RuntimeHelpers.IsReferenceOrContainsReferences<'V>() then
                singleMap.Values.[0] <- Unchecked.defaultof<'V>

        static member Return(s : BuilderStack<'K, 'V>) =
            s.Release()
            BuilderStack<'K, 'V>.cached <- s

    // =====================================================================================
    // sets
    // =====================================================================================
    module SetImpl =

        /// The node holding two keys with different hashes or (in a bucket) different keys with equal ones.
        let pair (k0 : 'K) (h0 : uint32) (k1 : 'K) (h1 : uint32) : SetNode<'K> =
            let diff = h0 ^^^ h1
            if diff >>> 2 = 0u then
                SetNode<'K>(h0 &&& ~~~3u, 0u, 0u, 2, Arr.pair k0 k1, null)
            else
                let shift = splitShift diff BucketShift
                let b0 = slotBit h0 shift
                let b1 = slotBit h1 shift
                if b0 < b1 then SetNode<'K>(headOf h0 shift, b0 ||| b1, 0u, 2, Arr.pair k0 k1, null)
                else SetNode<'K>(headOf h0 shift, b0 ||| b1, 0u, 2, Arr.pair k1 k0, null)

        /// The node holding the node n (with the given shift and at least two keys) and a key whose hash is
        /// outside of n: they are the two slots of a node at the level where the hash leaves the prefix of n.
        let join (n : SetNode<'K>) (shift : int) (hash : uint32) (key : 'K) : SetNode<'K> =
            let head = n.Head
            let s = splitShift (hash ^^^ head) shift
            SetNode<'K>(headOf hash s, slotBit hash s, slotBit head s, n.Count + 1, Arr.single key, Arr.single n)

        /// The canonical root holding the key of a node with a single key.
        let toRoot (n : SetNode<'K>) : SetNode<'K> =
            SetNode<'K>(uint32 TopShift, topSlot n.Head n.DataMap, 0u, 1, n.Keys, null)

        /// A node with a single key only exists as a root, in its canonical form at the top level. Any other
        /// node with a single key (the leftover of an operation) knows the top hash bits from its prefix.
        let inline asRoot (n : SetNode<'K>) : SetNode<'K> =
            if isNull n || n.Count <> 1 || n.Head = uint32 TopShift then n
            else toRoot n

        // Lookups do not look at prefixes: wherever the walk ends, the comparison with the key found there decides.
        //
        // All walks along the path of a hash guess that a child is one level below its parent (which is the rule),
        // and only then look at its head. So the processor can go on with the guessed slot while the head is
        // still being loaded, like in a trie with fixed levels. (A bucket gets any shift: it does not use it.)
        let contains (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (node : SetNode<'K>) =
            let mutable n = node
            let mutable res = false
            let mutable shift = if isNull n then 0 else int n.Head
            while not (isNull n) do
                let dataMap = n.DataMap
                let nodeMap = n.NodeMap
                let bit = slotBit hash shift
                if dataMap &&& bit <> 0u then
                    res <- cmp.Equals(n.Keys.[indexOf dataMap bit], key)
                    n <- null
                elif nodeMap &&& bit <> 0u then
                    n <- n.Children.[indexOf nodeMap bit]
                    shift <- shift - Bits
                    if (n.Head ^^^ uint32 shift) &&& SlotMask <> 0u then shift <- int n.Head
                else
                    // nothing in the slot, or a bucket
                    if (dataMap ||| nodeMap) = 0u then res <- Arr.indexOfKey cmp key n.Keys 0 n.Keys.Length >= 0
                    n <- null
            res

        /// Finds the node and the index holding the key (null when it does not exist).
        let locate (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (node : SetNode<'K>) : struct(SetNode<'K> * int) =
            let mutable n = node
            let mutable res = null
            let mutable index = -1
            let mutable shift = if isNull n then 0 else int n.Head
            while not (isNull n) do
                let dataMap = n.DataMap
                let nodeMap = n.NodeMap
                let bit = slotBit hash shift
                if dataMap &&& bit <> 0u then
                    let i = indexOf dataMap bit
                    if cmp.Equals(n.Keys.[i], key) then
                        res <- n
                        index <- i
                    n <- null
                elif nodeMap &&& bit <> 0u then
                    n <- n.Children.[indexOf nodeMap bit]
                    shift <- shift - Bits
                    if (n.Head ^^^ uint32 shift) &&& SlotMask <> 0u then shift <- int n.Head
                else
                    // nothing in the slot, or a bucket
                    if (dataMap ||| nodeMap) = 0u then
                        index <- Arr.indexOfKey cmp key n.Keys 0 n.Keys.Length
                        if index >= 0 then res <- n
                    n <- null
            struct(res, index)

        /// Adds the key to the (non-null) node with the given shift. Returns the node itself when it already
        /// contains the key.
        let rec addAt (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (shift : int) (n : SetNode<'K>) : SetNode<'K> =
            let head = n.Head
            let dataMap = n.DataMap
            let nodeMap = n.NodeMap
            if (dataMap ||| nodeMap) = 0u then
                if (hash ^^^ head) >>> 2 <> 0u then join n BucketShift hash key
                elif Arr.indexOfKey cmp key n.Keys 0 n.Keys.Length >= 0 then n
                else SetNode<'K>(head, 0u, 0u, n.Count + 1, Arr.insert n.Keys n.Keys.Length key, null)
            else
                if outside hash head shift then
                    join n shift hash key
                else
                    let bit = slotBit hash shift
                    if dataMap &&& bit <> 0u then
                        let i = indexOf dataMap bit
                        let k = n.Keys.[i]
                        if cmp.Equals(k, key) then
                            n
                        else
                            let child = pair k (hashOf cmp k) key hash
                            // a root with a single key would be left with nothing but the child
                            if n.Count = 1 then child
                            else SetNode<'K>(head, dataMap ^^^ bit, nodeMap ||| bit, n.Count + 1, Arr.remove n.Keys i, Arr.insert n.Children (indexOf nodeMap bit) child)
                    elif nodeMap &&& bit <> 0u then
                        let ci = indexOf nodeMap bit
                        let c = n.Children.[ci]
                        let c1 =
                            if (c.Head ^^^ uint32 (shift - Bits)) &&& SlotMask = 0u then addAt cmp hash key (shift - Bits) c
                            else addAt cmp hash key (int (c.Head &&& SlotMask)) c
                        if same c c1 then n
                        else SetNode<'K>(head, dataMap, nodeMap, n.Count + 1, n.Keys, Arr.set n.Children ci c1)
                    else
                        SetNode<'K>(head, dataMap ||| bit, nodeMap, n.Count + 1, Arr.insert n.Keys (indexOf dataMap bit) key, n.Children)

        // A trie node that is left with a single key by a removal is not built: removeAt returns null for it, and
        // whoever holds the node takes the remaining key out of it. The hash of the removed key tells which one
        // that is.

        /// The index of the key that is left in a trie node with two keys after removing the one with the hash.
        let inline remaining (hash : uint32) (n : SetNode<'K>) =
            1 - indexOf n.DataMap (slotBit hash (int n.Head))

        /// The top level slot of the key with the given index in a trie node with two keys.
        let topSlotOf (n : SetNode<'K>) (index : int) =
            let d = n.DataMap
            topSlot n.Head (if index = 0 then d &&& (0u - d) else d &&& (d - 1u))

        /// The node n after its child in the given slot lost the key with the hash: the child was a trie node
        /// with two keys, the other one takes its place.
        let pullUp (hash : uint32) (n : SetNode<'K>) (bit : uint32) : SetNode<'K> =
            let ci = indexOf n.NodeMap bit
            let c = n.Children.[ci]
            let k = c.Keys.[remaining hash c]
            SetNode<'K>(n.Head, n.DataMap ||| bit, n.NodeMap ^^^ bit, n.Count - 1, Arr.insert n.Keys (indexOf n.DataMap bit) k, Arr.remove n.Children ci)

        /// Removes the key from the (non-null) node with the given shift. Returns the node itself when it does
        /// not contain the key, and null when a trie node is left with less than two keys. A bucket that is left
        /// with a single key becomes a root holding it (a parent only takes the key out of it).
        let rec removeAt (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (shift : int) (n : SetNode<'K>) : SetNode<'K> =
            let dataMap = n.DataMap
            let nodeMap = n.NodeMap
            let bit = slotBit hash shift
            if dataMap &&& bit <> 0u then
                let i = indexOf dataMap bit
                if cmp.Equals(n.Keys.[i], key) then
                    if n.Count <= 2 then null
                    elif dataMap = bit && (nodeMap &&& (nodeMap - 1u)) = 0u then n.Children.[0]
                    else SetNode<'K>(n.Head, dataMap ^^^ bit, nodeMap, n.Count - 1, Arr.remove n.Keys i, n.Children)
                else
                    n
            elif nodeMap &&& bit <> 0u then
                let ci = indexOf nodeMap bit
                let c = n.Children.[ci]
                let c1 =
                    if (c.Head ^^^ uint32 (shift - Bits)) &&& SlotMask = 0u then removeAt cmp hash key (shift - Bits) c
                    else removeAt cmp hash key (int (c.Head &&& SlotMask)) c
                if same c c1 then n
                elif isNull c1 then pullUp hash n bit
                elif c1.Count = 1 then SetNode<'K>(n.Head, dataMap ||| bit, nodeMap ^^^ bit, n.Count - 1, Arr.insert n.Keys (indexOf dataMap bit) c1.Keys.[0], Arr.remove n.Children ci)
                else SetNode<'K>(n.Head, dataMap, nodeMap, n.Count - 1, n.Keys, Arr.set n.Children ci c1)
            elif (dataMap ||| nodeMap) = 0u then
                // a bucket
                let i = Arr.indexOfKey cmp key n.Keys 0 n.Keys.Length
                if i < 0 then n
                elif n.Count = 2 then SetNode<'K>(uint32 TopShift, topSlot n.Head 0u, 0u, 1, Arr.remove n.Keys i, null)
                else SetNode<'K>(n.Head, 0u, 0u, n.Count - 1, Arr.remove n.Keys i, null)
            else
                n

        /// The canonical root for the key that is left of a root with two keys.
        let rootOfRemaining (hash : uint32) (root : SetNode<'K>) : SetNode<'K> =
            let i = remaining hash root
            SetNode<'K>(uint32 TopShift, topSlotOf root i, 0u, 1, Arr.single root.Keys.[i], null)

        /// Removes the key from the (non-null) root. Returns the root itself when it does not contain the key.
        let inline remove (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) : SetNode<'K> =
            let res = removeAt cmp hash key (int (root.Head &&& SlotMask)) root
            if isNull res && root.Count = 2 then rootOfRemaining hash root else res

        let add (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) : SetNode<'K> =
            if isNull root then SetNode<'K>(uint32 TopShift, slotBit hash TopShift, 0u, 1, Arr.single key, null)
            else addAt cmp hash key (int (root.Head &&& SlotMask)) root

        let rec iter (action : 'K -> unit) (n : SetNode<'K>) =
            if not (isNull n) then
                let keys = n.Keys
                if not (isNull keys) then
                    for i in 0 .. keys.Length - 1 do action keys.[i]
                let children = n.Children
                if not (isNull children) then
                    for i in 0 .. children.Length - 1 do iter action children.[i]

        let rec fold (folder : OptimizedClosures.FSharpFunc<'S, 'K, 'S>) (state : 'S) (n : SetNode<'K>) =
            if isNull n then
                state
            else
                let mutable s = state
                let keys = n.Keys
                if not (isNull keys) then
                    for i in 0 .. keys.Length - 1 do s <- folder.Invoke(s, keys.[i])
                let children = n.Children
                if not (isNull children) then
                    for i in 0 .. children.Length - 1 do s <- fold folder s children.[i]
                s

        let rec exists (predicate : 'K -> bool) (n : SetNode<'K>) =
            if isNull n then
                false
            else
                let mutable res = false
                let keys = n.Keys
                if not (isNull keys) then
                    let mutable i = 0
                    while not res && i < keys.Length do
                        res <- predicate keys.[i]
                        i <- i + 1
                let children = n.Children
                if not res && not (isNull children) then
                    let mutable i = 0
                    while not res && i < children.Length do
                        res <- exists predicate children.[i]
                        i <- i + 1
                res

        let rec forall (predicate : 'K -> bool) (n : SetNode<'K>) =
            if isNull n then
                true
            else
                let mutable res = true
                let keys = n.Keys
                if not (isNull keys) then
                    let mutable i = 0
                    while res && i < keys.Length do
                        res <- predicate keys.[i]
                        i <- i + 1
                let children = n.Children
                if res && not (isNull children) then
                    let mutable i = 0
                    while res && i < children.Length do
                        res <- forall predicate children.[i]
                        i <- i + 1
                res

        let rec head (n : SetNode<'K>) =
            if isNull n then failwith "HashSet does not contain any elements"
            elif not (isNull n.Keys) then n.Keys.[0]
            else head n.Children.[0]

        let rec toList (acc : list<'K>) (n : SetNode<'K>) =
            if isNull n then
                acc
            else
                let mutable acc = acc
                let children = n.Children
                if not (isNull children) then
                    for i in 1 .. children.Length do
                        acc <- toList acc children.[children.Length - i]
                let keys = n.Keys
                if not (isNull keys) then
                    for i in 1 .. keys.Length do
                        acc <- keys.[keys.Length - i] :: acc
                acc

        let rec copyTo (dst : 'K[]) (index : int) (n : SetNode<'K>) =
            if isNull n then
                index
            else
                let mutable index = index
                let keys = n.Keys
                if not (isNull keys) then
                    Array.Copy(keys, 0, dst, index, keys.Length)
                    index <- index + keys.Length
                let children = n.Children
                if not (isNull children) then
                    for i in 0 .. children.Length - 1 do
                        index <- copyTo dst index children.[i]
                index

        /// The sum of the hash codes of all keys. No hashes are stored, so every key is hashed: the comparer is
        /// handed in, because looking it up per key costs more than hashing a short string.
        let rec hash (cmp : IEqualityComparer<'K>) (acc : int) (n : SetNode<'K>) =
            if isNull n then
                acc
            else
                let mutable acc = acc
                let keys = n.Keys
                if not (isNull keys) then
                    for i in 0 .. keys.Length - 1 do acc <- acc + cmp.GetHashCode keys.[i]
                let children = n.Children
                if not (isNull children) then
                    for i in 0 .. children.Length - 1 do acc <- hash cmp acc children.[i]
                acc

        let rec mapToMap (mapping : 'K -> 'V) (n : SetNode<'K>) : SetNode<'K> =
            if isNull n then
                null
            else
                let keys = n.Keys
                let values =
                    if isNull keys then
                        null
                    else
                        let values = Array.zeroCreate keys.Length
                        for i in 0 .. keys.Length - 1 do values.[i] <- mapping keys.[i]
                        values
                let children = n.Children
                let newChildren =
                    if isNull children then
                        null
                    else
                        let res = Array.zeroCreate children.Length
                        for i in 0 .. children.Length - 1 do Arr.put res i (mapToMap mapping children.[i])
                        res
                MapNode<'K, 'V>(n.Head, n.DataMap, n.NodeMap, n.Count, keys, values, newChildren) :> SetNode<'K>

        // filterAt and the like build a node per node they visit. One that is left with a single entry below
        // another node (nested) is not built: its parent inlines the entry anyway and gets it in the transient
        // node of the stack instead. A child with two entries (in two slots or in a bucket; the usual child of
        // a node with hashed keys) is handled without a builder, in a function of its own: the loop over the
        // slots of a node gets slower with any code added to it.

        let filterPair (b : NodeBuilder<'K, int>) (predicate : 'K -> bool) (bit : uint32) (c : SetNode<'K>) =
            let k0 = predicate c.Keys.[0]
            let k1 = predicate c.Keys.[1]
            if k0 && k1 then b.AddNode(bit, c)
            elif k0 then b.AddKey(bit, c.Keys.[0])
            elif k1 then b.AddKey(bit, c.Keys.[1])

        let chooseToMapPair (b : NodeBuilder<'K, 'V>) (mapping : 'K -> voption<'V>) (bit : uint32) (c : SetNode<'K>) =
            let r0 = mapping c.Keys.[0]
            let r1 = mapping c.Keys.[1]
            if r0.IsSome && r1.IsSome then b.AddNode(bit, MapNode<'K, 'V>(c.Head, c.DataMap, 0u, 2, c.Keys, Arr.pair r0.Value r1.Value, null))
            elif r0.IsSome then b.AddEntry(bit, c.Keys.[0], r0.Value)
            elif r1.IsSome then b.AddEntry(bit, c.Keys.[1], r1.Value)

        let rec filterAt (stack : BuilderStack<'K, int>) (predicate : 'K -> bool) (nested : bool) (n : SetNode<'K>) : SetNode<'K> =
            if isBucket n then
                let keys = n.Keys
                let res = List<'K>(keys.Length)
                for i in 0 .. keys.Length - 1 do
                    if predicate keys.[i] then res.Add keys.[i]
                if res.Count = keys.Length then n
                elif res.Count = 0 then null
                else SetNode<'K>(n.Head, 0u, 0u, res.Count, res.ToArray(), null)
            else
                let b = stack.Get (int (n.Head &&& SlotMask))
                let dataMap = n.DataMap
                let mutable rest = dataMap ||| n.NodeMap
                let mutable i = 0
                let mutable ci = 0
                while rest <> 0u do
                    let bit = rest &&& (0u - rest)
                    rest <- rest ^^^ bit
                    if dataMap &&& bit <> 0u then
                        let k = n.Keys.[i]
                        if predicate k then b.AddKey(bit, k)
                        i <- i + 1
                    else
                        let c = n.Children.[ci]
                        if c.Count = 2 then
                            filterPair b predicate bit c
                        else
                            b.AddSetChild(bit, filterAt stack predicate true c)
                        ci <- ci + 1
                if b.Count = n.Count then
                    b.Clear()
                    n
                elif nested && b.Count = 1 then
                    stack.TakeSingle(false, b)
                else
                    b.ToSetNode n.Head

        let rec chooseToMapAt (stack : BuilderStack<'K, 'V>) (mapping : 'K -> voption<'V>) (nested : bool) (n : SetNode<'K>) : SetNode<'K> =
            if isBucket n then
                let keys = n.Keys
                let rk = List<'K>(keys.Length)
                let rv = List<'V>(keys.Length)
                for i in 0 .. keys.Length - 1 do
                    match mapping keys.[i] with
                    | ValueSome v ->
                        rk.Add keys.[i]
                        rv.Add v
                    | ValueNone ->
                        ()
                if rk.Count = 0 then null
                else MapNode<'K, 'V>(n.Head, 0u, 0u, rk.Count, rk.ToArray(), rv.ToArray(), null) :> SetNode<'K>
            else
                let b = stack.Get (int (n.Head &&& SlotMask))
                let dataMap = n.DataMap
                if n.NodeMap = 0u then
                    // most keys are in nodes without children: these get the plain loop
                    let keys = n.Keys
                    let mutable rest = dataMap
                    for i in 0 .. keys.Length - 1 do
                        let bit = rest &&& (0u - rest)
                        rest <- rest ^^^ bit
                        match mapping keys.[i] with
                        | ValueSome v -> b.AddEntry(bit, keys.[i], v)
                        | ValueNone -> ()
                else
                    let mutable rest = dataMap ||| n.NodeMap
                    let mutable i = 0
                    let mutable ci = 0
                    while rest <> 0u do
                        let bit = rest &&& (0u - rest)
                        rest <- rest ^^^ bit
                        if dataMap &&& bit <> 0u then
                            let k = n.Keys.[i]
                            match mapping k with
                            | ValueSome v -> b.AddEntry(bit, k, v)
                            | ValueNone -> ()
                            i <- i + 1
                        else
                            let c = n.Children.[ci]
                            if c.Count = 2 then
                                chooseToMapPair b mapping bit c
                            else
                                b.AddMapChild(bit, chooseToMapAt stack mapping true c)
                            ci <- ci + 1
                if nested && b.Count = 1 then stack.TakeSingle(true, b) else b.ToMapNode n.Head

        // Equal sets have equal tries, node by node.
        let rec equals (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) =
            if same a b then true
            elif isNull a || isNull b then false
            elif a.Count <> b.Count || a.Head <> b.Head || a.DataMap <> b.DataMap || a.NodeMap <> b.NodeMap then false
            elif isBucket a then
                let ak = a.Keys
                let bk = b.Keys
                let mutable res = true
                let mutable i = 0
                while res && i < ak.Length do
                    res <- Arr.indexOfKey cmp ak.[i] bk 0 bk.Length >= 0
                    i <- i + 1
                res
            else
                let mutable res = true
                let ak = a.Keys
                let bk = b.Keys
                if not (same ak bk) then
                    let mutable i = 0
                    while res && i < ak.Length do
                        res <- cmp.Equals(ak.[i], bk.[i])
                        i <- i + 1
                let ac = a.Children
                if res && not (isNull ac) then
                    let bc = b.Children
                    let mutable i = 0
                    while res && i < ac.Length do
                        res <- equals cmp ac.[i] bc.[i]
                        i <- i + 1
                res

        // The following walks over two tries have to deal with nodes at different places: at every step the
        // nodes either cover the same hashes (equal shift and prefix), one of them lies within a single slot
        // of the other one, or they have nothing in common. Both nodes hold at least two keys, so each one
        // spreads over at least two of its slots (or is a bucket).
        // Two trie nodes at the same place have equal heads; a bucket can have the head of a trie node though.

        /// Are all keys of a contained in b?
        let rec subsetAt (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) =
            if same a b then
                true
            elif a.Count > b.Count then
                false
            else
                let aData = a.DataMap
                let aNode = a.NodeMap
                let bData = b.DataMap
                let bNode = b.NodeMap
                if a.Head <> b.Head || (aData ||| aNode) = 0u || (bData ||| bNode) = 0u then
                    let sa = shiftOf a
                    let sb = shiftOf b
                    if outside a.Head b.Head (max sa sb) || sa > sb then
                        // a holds keys outside of b, or keys in several slots of the node that is above b
                        false
                    elif sa < sb then
                        let bit = slotBit a.Head sb
                        bNode &&& bit <> 0u && subsetAt cmp a b.Children.[indexOf bNode bit]
                    else
                        // two buckets for the same hashes
                        let ak = a.Keys
                        let bk = b.Keys
                        let mutable res = true
                        let mutable i = 0
                        while res && i < ak.Length do
                            res <- Arr.indexOfKey cmp ak.[i] bk 0 bk.Length >= 0
                            i <- i + 1
                        res
                else
                    if (aData ||| aNode) &&& ~~~(bData ||| bNode) <> 0u || aNode &&& ~~~bNode <> 0u then
                        false
                    else
                        let mutable res = true
                        // children of a that hold more keys than their counterpart settle it without a walk
                        let mutable rest = aNode
                        let mutable i = 0
                        while res && rest <> 0u do
                            let bit = rest &&& (0u - rest)
                            rest <- rest ^^^ bit
                            let ac = a.Children.[i]
                            let bc = b.Children.[indexOf bNode bit]
                            if not (same ac bc) && ac.Count > bc.Count then res <- false
                            i <- i + 1
                        rest <- aData
                        i <- 0
                        while res && rest <> 0u do
                            let bit = rest &&& (0u - rest)
                            rest <- rest ^^^ bit
                            let k = a.Keys.[i]
                            if bData &&& bit <> 0u then
                                res <- cmp.Equals(k, b.Keys.[indexOf bData bit])
                            else
                                res <- contains cmp (hashOf cmp k) k b.Children.[indexOf bNode bit]
                            i <- i + 1
                        rest <- aNode
                        i <- 0
                        while res && rest <> 0u do
                            let bit = rest &&& (0u - rest)
                            rest <- rest ^^^ bit
                            res <- subsetAt cmp a.Children.[i] b.Children.[indexOf bNode bit]
                            i <- i + 1
                        res

        let rec overlapsAt (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) =
            if same a b then
                true
            else
                let aData = a.DataMap
                let aNode = a.NodeMap
                let bData = b.DataMap
                let bNode = b.NodeMap
                if a.Head <> b.Head || (aData ||| aNode) = 0u || (bData ||| bNode) = 0u then
                    let sa = shiftOf a
                    let sb = shiftOf b
                    if outside a.Head b.Head (max sa sb) then
                        false
                    elif sa <> sb then
                        // l lies within one slot of h
                        let h = if sa > sb then a else b
                        let l = if sa > sb then b else a
                        let bit = slotBit l.Head (int h.Head)
                        if h.NodeMap &&& bit <> 0u then
                            overlapsAt cmp h.Children.[indexOf h.NodeMap bit] l
                        elif h.DataMap &&& bit <> 0u then
                            let k = h.Keys.[indexOf h.DataMap bit]
                            contains cmp (hashOf cmp k) k l
                        else
                            false
                    else
                        // two buckets for the same hashes
                        let ak = a.Keys
                        let bk = b.Keys
                        let mutable res = false
                        let mutable i = 0
                        while not res && i < ak.Length do
                            res <- Arr.indexOfKey cmp ak.[i] bk 0 bk.Length >= 0
                            i <- i + 1
                        res
                else
                    let mutable rest = (aData ||| aNode) &&& (bData ||| bNode)
                    let mutable res = false
                    while not res && rest <> 0u do
                        let bit = rest &&& (0u - rest)
                        rest <- rest ^^^ bit
                        if aData &&& bit <> 0u then
                            let k = a.Keys.[indexOf aData bit]
                            if bData &&& bit <> 0u then
                                res <- cmp.Equals(k, b.Keys.[indexOf bData bit])
                            else
                                res <- contains cmp (hashOf cmp k) k b.Children.[indexOf bNode bit]
                        elif bData &&& bit <> 0u then
                            let k = b.Keys.[indexOf bData bit]
                            res <- contains cmp (hashOf cmp k) k a.Children.[indexOf aNode bit]
                        else
                            res <- overlapsAt cmp a.Children.[indexOf aNode bit] b.Children.[indexOf bNode bit]
                    res

        let rec intersectionCountAt (cmp : IEqualityComparer<'K>) (acc : int) (a : SetNode<'K>) (b : SetNode<'K>) =
            if same a b then
                acc + a.Count
            else
                let aData = a.DataMap
                let aNode = a.NodeMap
                let bData = b.DataMap
                let bNode = b.NodeMap
                if a.Head <> b.Head || (aData ||| aNode) = 0u || (bData ||| bNode) = 0u then
                    let sa = shiftOf a
                    let sb = shiftOf b
                    if outside a.Head b.Head (max sa sb) then
                        acc
                    elif sa <> sb then
                        // l lies within one slot of h
                        let h = if sa > sb then a else b
                        let l = if sa > sb then b else a
                        let bit = slotBit l.Head (int h.Head)
                        if h.NodeMap &&& bit <> 0u then
                            intersectionCountAt cmp acc h.Children.[indexOf h.NodeMap bit] l
                        elif h.DataMap &&& bit <> 0u then
                            let k = h.Keys.[indexOf h.DataMap bit]
                            if contains cmp (hashOf cmp k) k l then acc + 1 else acc
                        else
                            acc
                    else
                        // two buckets for the same hashes
                        let ak = a.Keys
                        let bk = b.Keys
                        let mutable res = acc
                        for i in 0 .. ak.Length - 1 do
                            if Arr.indexOfKey cmp ak.[i] bk 0 bk.Length >= 0 then res <- res + 1
                        res
                else
                    let mutable rest = (aData ||| aNode) &&& (bData ||| bNode)
                    let mutable res = acc
                    while rest <> 0u do
                        let bit = rest &&& (0u - rest)
                        rest <- rest ^^^ bit
                        if aData &&& bit <> 0u then
                            let k = a.Keys.[indexOf aData bit]
                            if bData &&& bit <> 0u then
                                if cmp.Equals(k, b.Keys.[indexOf bData bit]) then res <- res + 1
                            else
                                if contains cmp (hashOf cmp k) k b.Children.[indexOf bNode bit] then res <- res + 1
                        elif bData &&& bit <> 0u then
                            let k = b.Keys.[indexOf bData bit]
                            if contains cmp (hashOf cmp k) k a.Children.[indexOf aNode bit] then res <- res + 1
                        else
                            res <- intersectionCountAt cmp res a.Children.[indexOf aNode bit] b.Children.[indexOf bNode bit]
                    res

        /// Whatever two (non-null) tries have in common lies where both have keys. Walks down while that is a
        /// single slot which holds a child in both tries, and replaces a and b by the nodes it ends at: their
        /// intersection is the one of the tries. Returns false when there is no such place at all.
        let commonPart (a : byref<SetNode<'K>>) (b : byref<SetNode<'K>>) : bool =
            let mutable res = true
            let mutable walk = true
            while walk do
                let x = a
                let y = b
                let sx = shiftOf x
                let sy = shiftOf y
                if same x y then
                    walk <- false
                elif outside x.Head y.Head (max sx sy) then
                    res <- false
                    walk <- false
                elif sx > sy then
                    let bit = slotBit y.Head sx
                    if x.NodeMap &&& bit <> 0u then
                        a <- x.Children.[indexOf x.NodeMap bit]
                    else
                        res <- x.DataMap &&& bit <> 0u
                        walk <- false
                elif sx < sy then
                    let bit = slotBit x.Head sy
                    if y.NodeMap &&& bit <> 0u then
                        b <- y.Children.[indexOf y.NodeMap bit]
                    else
                        res <- y.DataMap &&& bit <> 0u
                        walk <- false
                elif sx = BucketShift then
                    walk <- false
                else
                    let common = (x.DataMap ||| x.NodeMap) &&& (y.DataMap ||| y.NodeMap)
                    if common <> 0u && (common &&& (common - 1u)) = 0u && x.NodeMap &&& y.NodeMap &&& common <> 0u then
                        a <- x.Children.[indexOf x.NodeMap common]
                        b <- y.Children.[indexOf y.NodeMap common]
                    else
                        res <- common <> 0u
                        walk <- false
            res

        // A root with a single key is the one node that does not spread over two slots: the walks above
        // never see it.

        let subset (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) =
            if isNull a then true
            elif isNull b then false
            elif a.Count = 1 then contains cmp (hashOf cmp a.Keys.[0]) a.Keys.[0] b
            else subsetAt cmp a b

        let overlaps (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) =
            if isNull a || isNull b then false
            elif a.Count = 1 then contains cmp (hashOf cmp a.Keys.[0]) a.Keys.[0] b
            elif b.Count = 1 then contains cmp (hashOf cmp b.Keys.[0]) b.Keys.[0] a
            else overlapsAt cmp a b

        let intersectionCount (cmp : IEqualityComparer<'K>) (acc : int) (a : SetNode<'K>) (b : SetNode<'K>) =
            if isNull a || isNull b then acc
            elif a.Count = 1 then (if contains cmp (hashOf cmp a.Keys.[0]) a.Keys.[0] b then acc + 1 else acc)
            elif b.Count = 1 then (if contains cmp (hashOf cmp b.Keys.[0]) b.Keys.[0] a then acc + 1 else acc)
            else intersectionCountAt cmp acc a b

    // =====================================================================================
    // maps
    // =====================================================================================
    module MapImpl =

        /// The node holding two entries with different hashes or (in a bucket) different keys with equal ones.
        let pair (k0 : 'K) (h0 : uint32) (v0 : 'V) (k1 : 'K) (h1 : uint32) (v1 : 'V) : SetNode<'K> =
            let diff = h0 ^^^ h1
            if diff >>> 2 = 0u then
                MapNode<'K, 'V>(h0 &&& ~~~3u, 0u, 0u, 2, Arr.pair k0 k1, Arr.pair v0 v1, null) :> SetNode<'K>
            else
                let shift = splitShift diff BucketShift
                let b0 = slotBit h0 shift
                let b1 = slotBit h1 shift
                if b0 < b1 then MapNode<'K, 'V>(headOf h0 shift, b0 ||| b1, 0u, 2, Arr.pair k0 k1, Arr.pair v0 v1, null) :> SetNode<'K>
                else MapNode<'K, 'V>(headOf h0 shift, b0 ||| b1, 0u, 2, Arr.pair k1 k0, Arr.pair v1 v0, null) :> SetNode<'K>

        /// The node holding the node n (with the given shift and at least two keys) and an entry whose hash is
        /// outside of n: they are the two slots of a node at the level where the hash leaves the prefix of n.
        let join (n : SetNode<'K>) (shift : int) (hash : uint32) (key : 'K) (value : 'V) : SetNode<'K> =
            let head = n.Head
            let s = splitShift (hash ^^^ head) shift
            MapNode<'K, 'V>(headOf hash s, slotBit hash s, slotBit head s, n.Count + 1, Arr.single key, Arr.single value, Arr.single n) :> SetNode<'K>

        /// The canonical root holding the entry of a node with a single entry.
        let toRoot<'K, 'V> (n : SetNode<'K>) : SetNode<'K> =
            MapNode<'K, 'V>(uint32 TopShift, topSlot n.Head n.DataMap, 0u, 1, n.Keys, (asMap<'K, 'V> n).Values, null) :> SetNode<'K>

        /// The canonical form of a root with a single entry (see SetImpl.asRoot).
        let inline asRoot<'K, 'V> (n : SetNode<'K>) : SetNode<'K> =
            if isNull n || n.Count <> 1 || n.Head = uint32 TopShift then n
            else toRoot<'K, 'V> n

        let tryFindV<'K, 'V> (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) : voption<'V> =
            let mutable n = root
            let mutable res = ValueNone
            let mutable shift = if isNull n then 0 else int n.Head
            while not (isNull n) do
                let dataMap = n.DataMap
                let nodeMap = n.NodeMap
                let bit = slotBit hash shift
                if dataMap &&& bit <> 0u then
                    let i = indexOf dataMap bit
                    if cmp.Equals(n.Keys.[i], key) then res <- ValueSome (asMap<'K, 'V> n).Values.[i]
                    n <- null
                elif nodeMap &&& bit <> 0u then
                    n <- n.Children.[indexOf nodeMap bit]
                    shift <- shift - Bits
                    if (n.Head ^^^ uint32 shift) &&& SlotMask <> 0u then shift <- int n.Head
                else
                    // nothing in the slot, or a bucket
                    if (dataMap ||| nodeMap) = 0u then
                        let i = Arr.indexOfKey cmp key n.Keys 0 n.Keys.Length
                        if i >= 0 then res <- ValueSome (asMap<'K, 'V> n).Values.[i]
                    n <- null
            res

        /// Adds or replaces the entry in the (non-null) node with the given shift.
        let rec addAt (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (value : 'V) (shift : int) (node : SetNode<'K>) : SetNode<'K> =
            let n = asMap<'K, 'V> node
            let head = n.Head
            let dataMap = n.DataMap
            let nodeMap = n.NodeMap
            if (dataMap ||| nodeMap) = 0u then
                if (hash ^^^ head) >>> 2 <> 0u then
                    join node BucketShift hash key value
                else
                    let i = Arr.indexOfKey cmp key n.Keys 0 n.Keys.Length
                    if i >= 0 then MapNode<'K, 'V>(head, 0u, 0u, n.Count, n.Keys, Arr.set n.Values i value, null) :> SetNode<'K>
                    else MapNode<'K, 'V>(head, 0u, 0u, n.Count + 1, Arr.insert n.Keys n.Keys.Length key, Arr.insert n.Values n.Keys.Length value, null) :> SetNode<'K>
            else
                if outside hash head shift then
                    join node shift hash key value
                else
                    let bit = slotBit hash shift
                    if dataMap &&& bit <> 0u then
                        let i = indexOf dataMap bit
                        let k = n.Keys.[i]
                        if cmp.Equals(k, key) then
                            MapNode<'K, 'V>(head, dataMap, nodeMap, n.Count, n.Keys, Arr.set n.Values i value, n.Children) :> SetNode<'K>
                        else
                            let child = pair k (hashOf cmp k) n.Values.[i] key hash value
                            // a root with a single entry would be left with nothing but the child
                            if n.Count = 1 then child
                            else MapNode<'K, 'V>(head, dataMap ^^^ bit, nodeMap ||| bit, n.Count + 1, Arr.remove n.Keys i, Arr.remove n.Values i, Arr.insert n.Children (indexOf nodeMap bit) child) :> SetNode<'K>
                    elif nodeMap &&& bit <> 0u then
                        let ci = indexOf nodeMap bit
                        let c = n.Children.[ci]
                        let c1 =
                            if (c.Head ^^^ uint32 (shift - Bits)) &&& SlotMask = 0u then addAt cmp hash key value (shift - Bits) c
                            else addAt cmp hash key value (int (c.Head &&& SlotMask)) c
                        MapNode<'K, 'V>(head, dataMap, nodeMap, n.Count + c1.Count - c.Count, n.Keys, n.Values, Arr.set n.Children ci c1) :> SetNode<'K>
                    else
                        let i = indexOf dataMap bit
                        MapNode<'K, 'V>(head, dataMap ||| bit, nodeMap, n.Count + 1, Arr.insert n.Keys i key, Arr.insert n.Values i value, n.Children) :> SetNode<'K>

        let add (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (value : 'V) (root : SetNode<'K>) : SetNode<'K> =
            if isNull root then MapNode<'K, 'V>(uint32 TopShift, slotBit hash TopShift, 0u, 1, Arr.single key, Arr.single value, null) :> SetNode<'K>
            else addAt cmp hash key value (int (root.Head &&& SlotMask)) root

        /// The node after its child in the given slot lost the entry with the hash: the child was a trie node with
        /// two entries, the other one takes its place (see SetImpl.removeAt).
        let pullUp<'K, 'V> (hash : uint32) (node : SetNode<'K>) (bit : uint32) : SetNode<'K> =
            let n = asMap<'K, 'V> node
            let ci = indexOf n.NodeMap bit
            let c = asMap<'K, 'V> n.Children.[ci]
            let j = SetImpl.remaining hash c
            let i = indexOf n.DataMap bit
            MapNode<'K, 'V>(n.Head, n.DataMap ||| bit, n.NodeMap ^^^ bit, n.Count - 1, Arr.insert n.Keys i c.Keys.[j], Arr.insert n.Values i c.Values.[j], Arr.remove n.Children ci) :> SetNode<'K>

        /// Removes the key from the (non-null) node with the given shift. Returns the node itself when it does
        /// not contain the key, and null when a trie node is left with less than two entries. A bucket that is
        /// left with a single entry becomes a root holding it (a parent only takes the entry out of it).
        let rec removeAt<'K, 'V> (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (shift : int) (node : SetNode<'K>) : SetNode<'K> =
            let n = asMap<'K, 'V> node
            let dataMap = n.DataMap
            let nodeMap = n.NodeMap
            let bit = slotBit hash shift
            if dataMap &&& bit <> 0u then
                let i = indexOf dataMap bit
                if cmp.Equals(n.Keys.[i], key) then
                    if n.Count <= 2 then null
                    elif dataMap = bit && (nodeMap &&& (nodeMap - 1u)) = 0u then n.Children.[0]
                    else MapNode<'K, 'V>(n.Head, dataMap ^^^ bit, nodeMap, n.Count - 1, Arr.remove n.Keys i, Arr.remove n.Values i, n.Children) :> SetNode<'K>
                else
                    node
            elif nodeMap &&& bit <> 0u then
                let ci = indexOf nodeMap bit
                let c = n.Children.[ci]
                let c1 =
                    if (c.Head ^^^ uint32 (shift - Bits)) &&& SlotMask = 0u then removeAt<'K, 'V> cmp hash key (shift - Bits) c
                    else removeAt<'K, 'V> cmp hash key (int (c.Head &&& SlotMask)) c
                if same c c1 then
                    node
                elif isNull c1 then
                    pullUp<'K, 'V> hash node bit
                elif c1.Count = 1 then
                    let i = indexOf dataMap bit
                    MapNode<'K, 'V>(n.Head, dataMap ||| bit, nodeMap ^^^ bit, n.Count - 1, Arr.insert n.Keys i c1.Keys.[0], Arr.insert n.Values i (asMap<'K, 'V> c1).Values.[0], Arr.remove n.Children ci) :> SetNode<'K>
                else
                    MapNode<'K, 'V>(n.Head, dataMap, nodeMap, n.Count - 1, n.Keys, n.Values, Arr.set n.Children ci c1) :> SetNode<'K>
            elif (dataMap ||| nodeMap) = 0u then
                // a bucket
                let i = Arr.indexOfKey cmp key n.Keys 0 n.Keys.Length
                if i < 0 then node
                elif n.Count = 2 then MapNode<'K, 'V>(uint32 TopShift, topSlot n.Head 0u, 0u, 1, Arr.remove n.Keys i, Arr.remove n.Values i, null) :> SetNode<'K>
                else MapNode<'K, 'V>(n.Head, 0u, 0u, n.Count - 1, Arr.remove n.Keys i, Arr.remove n.Values i, null) :> SetNode<'K>
            else
                node

        /// The canonical root for the entry that is left of a root with two entries.
        let rootOfRemaining<'K, 'V> (hash : uint32) (root : SetNode<'K>) : SetNode<'K> =
            let i = SetImpl.remaining hash root
            MapNode<'K, 'V>(uint32 TopShift, SetImpl.topSlotOf root i, 0u, 1, Arr.single root.Keys.[i], Arr.single (asMap<'K, 'V> root).Values.[i], null) :> SetNode<'K>

        /// Removes the key from the (non-null) root. Returns the root itself when it does not contain the key.
        let inline remove<'K, 'V> (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) : SetNode<'K> =
            let res = removeAt<'K, 'V> cmp hash key (int (root.Head &&& SlotMask)) root
            if isNull res && root.Count = 2 then rootOfRemaining<'K, 'V> hash root else res

        let rec iter<'K, 'V> (action : OptimizedClosures.FSharpFunc<'K, 'V, unit>) (n : SetNode<'K>) =
            if not (isNull n) then
                let keys = n.Keys
                if not (isNull keys) then
                    let values = (asMap<'K, 'V> n).Values
                    for i in 0 .. keys.Length - 1 do action.Invoke(keys.[i], values.[i])
                let children = n.Children
                if not (isNull children) then
                    for i in 0 .. children.Length - 1 do iter action children.[i]

        let rec fold<'K, 'V, 'S> (folder : OptimizedClosures.FSharpFunc<'S, 'K, 'V, 'S>) (state : 'S) (n : SetNode<'K>) =
            if isNull n then
                state
            else
                let mutable s = state
                let keys = n.Keys
                if not (isNull keys) then
                    let values = (asMap<'K, 'V> n).Values
                    for i in 0 .. keys.Length - 1 do s <- folder.Invoke(s, keys.[i], values.[i])
                let children = n.Children
                if not (isNull children) then
                    for i in 0 .. children.Length - 1 do s <- fold folder s children.[i]
                s

        let rec exists<'K, 'V> (predicate : OptimizedClosures.FSharpFunc<'K, 'V, bool>) (n : SetNode<'K>) =
            if isNull n then
                false
            else
                let mutable res = false
                let keys = n.Keys
                if not (isNull keys) then
                    let values = (asMap<'K, 'V> n).Values
                    let mutable i = 0
                    while not res && i < keys.Length do
                        res <- predicate.Invoke(keys.[i], values.[i])
                        i <- i + 1
                let children = n.Children
                if not res && not (isNull children) then
                    let mutable i = 0
                    while not res && i < children.Length do
                        res <- exists predicate children.[i]
                        i <- i + 1
                res

        let rec forall<'K, 'V> (predicate : OptimizedClosures.FSharpFunc<'K, 'V, bool>) (n : SetNode<'K>) =
            if isNull n then
                true
            else
                let mutable res = true
                let keys = n.Keys
                if not (isNull keys) then
                    let values = (asMap<'K, 'V> n).Values
                    let mutable i = 0
                    while res && i < keys.Length do
                        res <- predicate.Invoke(keys.[i], values.[i])
                        i <- i + 1
                let children = n.Children
                if res && not (isNull children) then
                    let mutable i = 0
                    while res && i < children.Length do
                        res <- forall predicate children.[i]
                        i <- i + 1
                res

        let rec toList<'K, 'V> (acc : list<'K * 'V>) (n : SetNode<'K>) =
            if isNull n then
                acc
            else
                let mutable acc = acc
                let children = n.Children
                if not (isNull children) then
                    for i in 1 .. children.Length do
                        acc <- toList acc children.[children.Length - i]
                let keys = n.Keys
                if not (isNull keys) then
                    let values = (asMap<'K, 'V> n).Values
                    for i in 1 .. keys.Length do
                        acc <- (keys.[keys.Length - i], values.[keys.Length - i]) :: acc
                acc

        let rec toListV<'K, 'V> (acc : list<struct('K * 'V)>) (n : SetNode<'K>) =
            if isNull n then
                acc
            else
                let mutable acc = acc
                let children = n.Children
                if not (isNull children) then
                    for i in 1 .. children.Length do
                        acc <- toListV acc children.[children.Length - i]
                let keys = n.Keys
                if not (isNull keys) then
                    let values = (asMap<'K, 'V> n).Values
                    for i in 1 .. keys.Length do
                        acc <- struct(keys.[keys.Length - i], values.[keys.Length - i]) :: acc
                acc

        let rec toValueList<'K, 'V> (acc : list<'V>) (n : SetNode<'K>) =
            if isNull n then
                acc
            else
                let mutable acc = acc
                let children = n.Children
                if not (isNull children) then
                    for i in 1 .. children.Length do
                        acc <- toValueList acc children.[children.Length - i]
                let keys = n.Keys
                if not (isNull keys) then
                    let values = (asMap<'K, 'V> n).Values
                    for i in 1 .. keys.Length do
                        acc <- values.[keys.Length - i] :: acc
                acc

        let rec copyTo<'K, 'V> (dst : ('K * 'V)[]) (index : int) (n : SetNode<'K>) =
            if isNull n then
                index
            else
                let mutable index = index
                let keys = n.Keys
                if not (isNull keys) then
                    let values = (asMap<'K, 'V> n).Values
                    for i in 0 .. keys.Length - 1 do
                        dst.[index] <- (keys.[i], values.[i])
                        index <- index + 1
                let children = n.Children
                if not (isNull children) then
                    for i in 0 .. children.Length - 1 do
                        index <- copyTo dst index children.[i]
                index

        let rec copyToV<'K, 'V> (dst : struct('K * 'V)[]) (index : int) (n : SetNode<'K>) =
            if isNull n then
                index
            else
                let mutable index = index
                let keys = n.Keys
                if not (isNull keys) then
                    let values = (asMap<'K, 'V> n).Values
                    for i in 0 .. keys.Length - 1 do
                        dst.[index] <- struct(keys.[i], values.[i])
                        index <- index + 1
                let children = n.Children
                if not (isNull children) then
                    for i in 0 .. children.Length - 1 do
                        index <- copyToV dst index children.[i]
                index

        let rec copyValuesTo<'K, 'V> (dst : 'V[]) (index : int) (n : SetNode<'K>) =
            if isNull n then
                index
            else
                let mutable index = index
                let keys = n.Keys
                if not (isNull keys) then
                    Array.Copy((asMap<'K, 'V> n).Values, 0, dst, index, keys.Length)
                    index <- index + keys.Length
                let children = n.Children
                if not (isNull children) then
                    for i in 0 .. children.Length - 1 do
                        index <- copyValuesTo dst index children.[i]
                index

        /// The sum of the combined hash codes of all entries (see SetImpl.hash).
        let rec hash<'K, 'V> (cmp : IEqualityComparer<'K>) (valueCmp : IEqualityComparer<'V>) (acc : int) (n : SetNode<'K>) =
            if isNull n then
                acc
            else
                let mutable acc = acc
                let keys = n.Keys
                if not (isNull keys) then
                    let values = (asMap<'K, 'V> n).Values
                    for i in 0 .. keys.Length - 1 do
                        acc <- acc + combineHash (cmp.GetHashCode keys.[i]) (valueCmp.GetHashCode values.[i])
                let children = n.Children
                if not (isNull children) then
                    for i in 0 .. children.Length - 1 do acc <- hash<'K, 'V> cmp valueCmp acc children.[i]
                acc

        let rec map<'K, 'V, 'T> (mapping : OptimizedClosures.FSharpFunc<'K, 'V, 'T>) (n : SetNode<'K>) : SetNode<'K> =
            if isNull n then
                null
            else
                let keys = n.Keys
                let newValues =
                    if isNull keys then
                        null
                    else
                        let values = (asMap<'K, 'V> n).Values
                        let res = Array.zeroCreate keys.Length
                        for i in 0 .. keys.Length - 1 do res.[i] <- mapping.Invoke(keys.[i], values.[i])
                        res
                let children = n.Children
                let newChildren =
                    if isNull children then
                        null
                    else
                        let res = Array.zeroCreate children.Length
                        for i in 0 .. children.Length - 1 do Arr.put res i (map mapping children.[i])
                        res
                MapNode<'K, 'T>(n.Head, n.DataMap, n.NodeMap, n.Count, keys, newValues, newChildren) :> SetNode<'K>

        /// chooseVAt for a child with two entries (see SetImpl.filterAt).
        let choosePair<'K, 'V, 'T> (b : NodeBuilder<'K, 'T>) (mapping : OptimizedClosures.FSharpFunc<'K, 'V, voption<'T>>) (bit : uint32) (c : SetNode<'K>) =
            let cv = (asMap<'K, 'V> c).Values
            let r0 = mapping.Invoke(c.Keys.[0], cv.[0])
            let r1 = mapping.Invoke(c.Keys.[1], cv.[1])
            if r0.IsSome && r1.IsSome then b.AddNode(bit, MapNode<'K, 'T>(c.Head, c.DataMap, 0u, 2, c.Keys, Arr.pair r0.Value r1.Value, null))
            elif r0.IsSome then b.AddEntry(bit, c.Keys.[0], r0.Value)
            elif r1.IsSome then b.AddEntry(bit, c.Keys.[1], r1.Value)

        let rec chooseVAt<'K, 'V, 'T> (stack : BuilderStack<'K, 'T>) (mapping : OptimizedClosures.FSharpFunc<'K, 'V, voption<'T>>) (nested : bool) (n : SetNode<'K>) : SetNode<'K> =
            let values = (asMap<'K, 'V> n).Values
            if isBucket n then
                let keys = n.Keys
                let rk = List<'K>(keys.Length)
                let rv = List<'T>(keys.Length)
                for i in 0 .. keys.Length - 1 do
                    match mapping.Invoke(keys.[i], values.[i]) with
                    | ValueSome v ->
                        rk.Add keys.[i]
                        rv.Add v
                    | ValueNone ->
                        ()
                if rk.Count = 0 then null
                else MapNode<'K, 'T>(n.Head, 0u, 0u, rk.Count, rk.ToArray(), rv.ToArray(), null) :> SetNode<'K>
            else
                let b = stack.Get (int (n.Head &&& SlotMask))
                let dataMap = n.DataMap
                if n.NodeMap = 0u then
                    // most entries are in nodes without children: these get the plain loop
                    let keys = n.Keys
                    let mutable rest = dataMap
                    for i in 0 .. keys.Length - 1 do
                        let bit = rest &&& (0u - rest)
                        rest <- rest ^^^ bit
                        match mapping.Invoke(keys.[i], values.[i]) with
                        | ValueSome v -> b.AddEntry(bit, keys.[i], v)
                        | ValueNone -> ()
                else
                    let mutable rest = dataMap ||| n.NodeMap
                    let mutable i = 0
                    let mutable ci = 0
                    while rest <> 0u do
                        let bit = rest &&& (0u - rest)
                        rest <- rest ^^^ bit
                        if dataMap &&& bit <> 0u then
                            let k = n.Keys.[i]
                            match mapping.Invoke(k, values.[i]) with
                            | ValueSome v -> b.AddEntry(bit, k, v)
                            | ValueNone -> ()
                            i <- i + 1
                        else
                            let c = n.Children.[ci]
                            if c.Count = 2 then
                                choosePair<'K, 'V, 'T> b mapping bit c
                            else
                                b.AddMapChild(bit, chooseVAt stack mapping true c)
                            ci <- ci + 1
                if nested && b.Count = 1 then stack.TakeSingle(true, b) else b.ToMapNode n.Head
        /// filterAt for a child with two entries (see SetImpl.filterAt).
        let filterPair<'K, 'V> (b : NodeBuilder<'K, 'V>) (predicate : OptimizedClosures.FSharpFunc<'K, 'V, bool>) (bit : uint32) (c : SetNode<'K>) =
            let cv = (asMap<'K, 'V> c).Values
            let k0 = predicate.Invoke(c.Keys.[0], cv.[0])
            let k1 = predicate.Invoke(c.Keys.[1], cv.[1])
            if k0 && k1 then b.AddNode(bit, c)
            elif k0 then b.AddEntry(bit, c.Keys.[0], cv.[0])
            elif k1 then b.AddEntry(bit, c.Keys.[1], cv.[1])

        let rec filterAt<'K, 'V> (stack : BuilderStack<'K, 'V>) (predicate : OptimizedClosures.FSharpFunc<'K, 'V, bool>) (nested : bool) (n : SetNode<'K>) : SetNode<'K> =
            let values = (asMap<'K, 'V> n).Values
            if isBucket n then
                let keys = n.Keys
                let rk = List<'K>(keys.Length)
                let rv = List<'V>(keys.Length)
                for i in 0 .. keys.Length - 1 do
                    if predicate.Invoke(keys.[i], values.[i]) then
                        rk.Add keys.[i]
                        rv.Add values.[i]
                if rk.Count = keys.Length then n
                elif rk.Count = 0 then null
                else MapNode<'K, 'V>(n.Head, 0u, 0u, rk.Count, rk.ToArray(), rv.ToArray(), null) :> SetNode<'K>
            else
                let b = stack.Get (int (n.Head &&& SlotMask))
                let dataMap = n.DataMap
                let mutable rest = dataMap ||| n.NodeMap
                let mutable i = 0
                let mutable ci = 0
                while rest <> 0u do
                    let bit = rest &&& (0u - rest)
                    rest <- rest ^^^ bit
                    if dataMap &&& bit <> 0u then
                        let k = n.Keys.[i]
                        let v = values.[i]
                        if predicate.Invoke(k, v) then b.AddEntry(bit, k, v)
                        i <- i + 1
                    else
                        let c = n.Children.[ci]
                        if c.Count = 2 then
                            filterPair<'K, 'V> b predicate bit c
                        else
                            b.AddMapChild(bit, filterAt stack predicate true c)
                        ci <- ci + 1
                if b.Count = n.Count then
                    b.Clear()
                    n
                elif nested && b.Count = 1 then
                    stack.TakeSingle(true, b)
                else
                    b.ToMapNode n.Head

        let rec equals<'K, 'V> (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) =
            if same a b then true
            elif isNull a || isNull b then false
            elif a.Count <> b.Count || a.Head <> b.Head || a.DataMap <> b.DataMap || a.NodeMap <> b.NodeMap then false
            else
                let av = (asMap<'K, 'V> a).Values
                let bv = (asMap<'K, 'V> b).Values
                if isBucket a then
                    let ak = a.Keys
                    let bk = b.Keys
                    let mutable res = true
                    let mutable i = 0
                    while res && i < ak.Length do
                        let j = Arr.indexOfKey cmp ak.[i] bk 0 bk.Length
                        res <- j >= 0 && DefaultEquality.equals av.[i] bv.[j]
                        i <- i + 1
                    res
                else
                    let mutable res = true
                    let ak = a.Keys
                    let bk = b.Keys
                    if not (isNull ak) && not (same ak bk && same av bv) then
                        let sameKeys = same ak bk
                        let mutable i = 0
                        while res && i < ak.Length do
                            res <- (sameKeys || cmp.Equals(ak.[i], bk.[i])) && DefaultEquality.equals av.[i] bv.[i]
                            i <- i + 1
                    let ac = a.Children
                    if res && not (isNull ac) then
                        let bc = b.Children
                        let mutable i = 0
                        while res && i < ac.Length do
                            res <- equals<'K, 'V> cmp ac.[i] bc.[i]
                            i <- i + 1
                    res

    // =====================================================================================
    // binary operations
    // =====================================================================================

    module MergeFlags =
        /// the result has the node type of a, and whatever is kept of a is kept unchanged
        [<Literal>]
        let AIdentity = 1
        /// the result has the node type of b, and whatever is kept of b is kept unchanged
        [<Literal>]
        let BIdentity = 2
        /// AIdentity, and everything of a that has no counterpart in b is kept
        [<Literal>]
        let KeepA = 5
        /// BIdentity, and everything of b that has no counterpart in a is kept
        [<Literal>]
        let KeepB = 10
        /// subtrees shared by both inputs are dropped
        [<Literal>]
        let SameDrop = 16
        /// subtrees shared by both inputs are the result
        [<Literal>]
        let SameKeep = 32
        /// entries that are physically identical in both inputs are dropped (see IdenticalEntries)
        [<Literal>]
        let DropIdentical = 64
        /// nothing of a survives without a counterpart in b
        [<Literal>]
        let DropA = 128
        /// nothing of b survives without a counterpart in a
        [<Literal>]
        let DropB = 256
        /// entries that are physically identical in both inputs are the result (requires AIdentity)
        [<Literal>]
        let KeepIdentical = 512

    /// The lowest n set bits of map.
    let inline lowBits (map : uint32) (n : int) =
        if System.Runtime.Intrinsics.X86.Bmi2.IsSupported then
            System.Runtime.Intrinsics.X86.Bmi2.ParallelBitDeposit(uint32 ((1UL <<< n) - 1UL), map)
        else
            let mutable r = map
            for _ in 1 .. n do r <- r &&& (r - 1u)
            map ^^^ r

    /// The n-th (zero based) set bit of map.
    let inline nthBit (map : uint32) (n : int) =
        if System.Runtime.Intrinsics.X86.Bmi2.IsSupported then
            System.Runtime.Intrinsics.X86.Bmi2.ParallelBitDeposit(1u <<< n, map)
        else
            let mutable r = map
            for _ in 1 .. n do r <- r &&& (r - 1u)
            r &&& (0u - r)

    /// The number of leading elements that are physically identical.
    let inline commonPrefix (a : 'T[]) (b : 'T[]) : int =
        if typeof<'T>.IsValueType then
            MemoryExtensions.CommonPrefixLength(ReadOnlySpan<'T>(a), ReadOnlySpan<'T>(b))
        else
            let m = min a.Length b.Length
            let mutable p = 0
            while p < m && Object.ReferenceEquals(a.[p], b.[p]) do p <- p + 1
            p

    /// The number of trailing elements that are physically identical (at most limit).
    let inline commonSuffix (a : 'T[]) (b : 'T[]) (limit : int) : int =
        let isValue = typeof<'T>.IsValueType
        let la = a.Length - 1
        let lb = b.Length - 1
        let mutable s = 0
        while s < limit && identical isValue a.[la - s] b.[lb - s] do s <- s + 1
        s

    /// Up to this number of common slots, looking at each one is cheaper than looking for a common prefix and
    /// suffix of the arrays first (unless the nodes use the same slots: then they are likely to be equal).
    [<Literal>]
    let SmallCommon = 8

    /// The data slots (out of common) whose keys are physically identical in both nodes.
    [<MethodImpl(MethodImplOptions.NoInlining)>]
    let identicalKeys (a : SetNode<'K>) (b : SetNode<'K>) (common : uint32) : uint32 =
        let ak = a.Keys
        let bk = b.Keys
        if same ak bk then
            common
        else
            let isValue = typeof<'K>.IsValueType
            let aData = a.DataMap
            let bData = b.DataMap
            let mutable res = 0u
            let mutable rest = common
            if aData = bData || BitOperations.PopCount common > SmallCommon then
                // nodes that differ by a few edits share a long prefix and suffix
                let p = commonPrefix ak bk
                let s = commonSuffix ak bk (min ak.Length bk.Length - p)
                let aLow = lowBits aData p
                let aHigh = aData ^^^ lowBits aData (ak.Length - s)
                let bLow = lowBits bData p
                let bHigh = bData ^^^ lowBits bData (bk.Length - s)
                if aLow = bLow && aHigh = bHigh then
                    res <- (aLow ||| aHigh) &&& common
                    rest <- common ^^^ res
            while rest <> 0u do
                let bit = rest &&& (0u - rest)
                rest <- rest ^^^ bit
                if identical isValue ak.[indexOf aData bit] bk.[indexOf bData bit] then res <- res ||| bit
            res

    /// The data slots (out of common) whose keys and values are physically identical in both nodes.
    [<MethodImpl(MethodImplOptions.NoInlining)>]
    let identicalEntries<'K, 'V> (a : SetNode<'K>) (b : SetNode<'K>) (common : uint32) : uint32 =
        let ak = a.Keys
        let bk = b.Keys
        let av = (asMap<'K, 'V> a).Values
        let bv = (asMap<'K, 'V> b).Values
        let sameKeys = same ak bk
        let sameValues = same av bv
        if sameKeys && sameValues then
            common
        else
            let keyIsValue = typeof<'K>.IsValueType
            let valueIsValue = typeof<'V>.IsValueType
            let aData = a.DataMap
            let bData = b.DataMap
            let mutable res = 0u
            let mutable rest = common
            if aData = bData || BitOperations.PopCount common > SmallCommon then
                let m = min ak.Length bk.Length
                let mutable p = m
                if not sameValues then p <- commonPrefix av bv
                if not sameKeys && p > 0 then p <- min p (commonPrefix ak bk)
                let mutable s = m - p
                if not sameValues then s <- commonSuffix av bv s
                if not sameKeys && s > 0 then s <- commonSuffix ak bk s
                let aLow = lowBits aData p
                let aHigh = aData ^^^ lowBits aData (ak.Length - s)
                let bLow = lowBits bData p
                let bHigh = bData ^^^ lowBits bData (bk.Length - s)
                if aLow = bLow && aHigh = bHigh then
                    res <- (aLow ||| aHigh) &&& common
                    rest <- common ^^^ res
            while rest <> 0u do
                let bit = rest &&& (0u - rest)
                rest <- rest ^^^ bit
                let ai = indexOf aData bit
                let bi = indexOf bData bit
                if identical valueIsValue av.[ai] bv.[bi] && identical keyIsValue ak.[ai] bk.[bi] then res <- res ||| bit
            res

    /// The slots whose children are physically shared by both nodes.
    [<MethodImpl(MethodImplOptions.NoInlining)>]
    let sharedChildren (a : SetNode<'K>) (b : SetNode<'K>) : uint32 =
        let ac = a.Children
        let bc = b.Children
        let aNode = a.NodeMap
        let bNode = b.NodeMap
        if same ac bc then
            aNode
        elif aNode = bNode && ac.Length = bc.Length then
            // equal layout: only the (few) differing children cost more than a compare
            let mutable skip = aNode
            let ra = &System.Runtime.InteropServices.MemoryMarshal.GetArrayDataReference ac
            let rb = &System.Runtime.InteropServices.MemoryMarshal.GetArrayDataReference bc
            for i in 0 .. ac.Length - 1 do
                if not (same (Unsafe.Add(&ra, i)) (Unsafe.Add(&rb, i))) then
                    skip <- skip ^^^ nthBit aNode i
            skip
        else
            let mutable skip = 0u
            let mutable r = aNode &&& bNode
            while r <> 0u do
                let bit = r &&& (0u - r)
                r <- r ^^^ bit
                if same ac.[indexOf aNode bit] bc.[indexOf bNode bit] then skip <- skip ||| bit
            skip

    /// Two nodes at the same place that hold nothing but entries are combined without a builder when the result
    /// is a selection of the keys of a (intersect, difference of sets) or when they have no slot in common.
    module Leaves =

        /// Are a and b such nodes?
        let inline areLeaves (a : SetNode<'K>) (b : SetNode<'K>) =
            a.Head = b.Head && (a.NodeMap ||| b.NodeMap) = 0u && a.DataMap <> 0u && b.DataMap <> 0u

        /// The slots of a to keep: those holding a key of b as well (both) and / or those which do not (onlyA).
        let keptSlots (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) (both : bool) (onlyA : bool) : uint32 =
            let aData = a.DataMap
            let bData = b.DataMap
            let ak = a.Keys
            let bk = b.Keys
            let common = aData &&& bData
            // physically identical keys need no comparison
            let mutable equal = if common = 0u then 0u else identicalKeys a b common
            let mutable rest = common ^^^ equal
            while rest <> 0u do
                let bit = rest &&& (0u - rest)
                rest <- rest ^^^ bit
                if cmp.Equals(ak.[indexOf aData bit], bk.[indexOf bData bit]) then equal <- equal ||| bit
            (if both then equal else 0u) ||| (if onlyA then aData &&& ~~~equal else 0u)

        /// The node holding the entries of both nodes, which have no slot in common.
        let union<'K, 'V> (isMap : bool) (a : SetNode<'K>) (b : SetNode<'K>) : SetNode<'K> =
            let k = Arr.merge a.DataMap a.Keys b.DataMap b.Keys
            if isMap then
                let v = Arr.merge a.DataMap (asMap<'K, 'V> a).Values b.DataMap (asMap<'K, 'V> b).Values
                MapNode<'K, 'V>(a.Head, a.DataMap ||| b.DataMap, 0u, k.Length, k, v, null) :> SetNode<'K>
            else
                SetNode<'K>(a.Head, a.DataMap ||| b.DataMap, 0u, k.Length, k, null)

        /// The node holding the keys of a in the given (at least two) slots.
        let select (a : SetNode<'K>) (slots : uint32) : SetNode<'K> =
            let aData = a.DataMap
            let ak = a.Keys
            let k : 'K[] = Array.zeroCreate (BitOperations.PopCount slots)
            let mutable o = 0
            let mutable rest = slots
            while rest <> 0u do
                Arr.put k o ak.[indexOf aData (rest &&& (0u - rest))]
                rest <- rest &&& (rest - 1u)
                o <- o + 1
            SetNode<'K>(a.Head, slots, 0u, k.Length, k, null)

        /// The root holding the keys of a in the given slots.
        let selectRoot (a : SetNode<'K>) (slots : uint32) : SetNode<'K> =
            if slots = a.DataMap then a
            elif slots = 0u then null
            elif slots &&& (slots - 1u) = 0u then SetNode<'K>(uint32 TopShift, topSlot a.Head slots, 0u, 1, Arr.single a.Keys.[indexOf a.DataMap slots], null)
            else select a slots

    /// The constant part of a binary operation. Implemented by structs without type parameters, so that the merge
    /// code folds it to constants even where the runtime shares one copy for all reference type keys.
    type IMergeFlags =
        /// does the result carry values?
        abstract IsMap : bool
        /// see MergeFlags
        abstract Flags : int
        /// 1: an entry only in a survives exactly when KeepA is set (keeping its value), 0: ask the operation
        abstract EntryAMode : int
        /// 1: an entry only in b survives exactly when KeepB is set (keeping its value), 0: ask the operation
        abstract EntryBMode : int
        /// the result code for an entry in both (2 takes b's value), -1: ask the operation
        abstract BothMode : int
        /// physically identical entries are found by 0: nothing, 1: keys, 2: keys and values, 3: the operation
        abstract IdentMode : int

    [<Struct>]
    type FSetUnion =
        interface IMergeFlags with
            member x.IsMap = false
            member x.Flags = MergeFlags.KeepA ||| MergeFlags.KeepB ||| MergeFlags.SameKeep ||| MergeFlags.KeepIdentical
            member x.EntryAMode = 1
            member x.EntryBMode = 1
            member x.BothMode = 4
            member x.IdentMode = 1

    [<Struct>]
    type FSetIntersect =
        interface IMergeFlags with
            member x.IsMap = false
            member x.Flags = MergeFlags.AIdentity ||| MergeFlags.BIdentity ||| MergeFlags.SameKeep ||| MergeFlags.KeepIdentical ||| MergeFlags.DropA ||| MergeFlags.DropB
            member x.EntryAMode = 1
            member x.EntryBMode = 1
            member x.BothMode = 4
            member x.IdentMode = 1

    [<Struct>]
    type FSetDifference =
        interface IMergeFlags with
            member x.IsMap = false
            member x.Flags = MergeFlags.KeepA ||| MergeFlags.SameDrop ||| MergeFlags.DropIdentical ||| MergeFlags.DropB
            member x.EntryAMode = 1
            member x.EntryBMode = 1
            member x.BothMode = 0
            member x.IdentMode = 1

    [<Struct>]
    type FSetXor =
        interface IMergeFlags with
            member x.IsMap = false
            member x.Flags = MergeFlags.KeepA ||| MergeFlags.KeepB ||| MergeFlags.SameDrop ||| MergeFlags.DropIdentical
            member x.EntryAMode = 1
            member x.EntryBMode = 1
            member x.BothMode = 0
            member x.IdentMode = 1

    [<Struct>]
    type FSetComputeDelta =
        interface IMergeFlags with
            member x.IsMap = true
            member x.Flags = MergeFlags.SameDrop ||| MergeFlags.DropIdentical
            member x.EntryAMode = 0
            member x.EntryBMode = 0
            member x.BothMode = 0
            member x.IdentMode = 1

    [<Struct>]
    type FMapUnion =
        interface IMergeFlags with
            member x.IsMap = true
            member x.Flags = MergeFlags.KeepA ||| MergeFlags.KeepB ||| MergeFlags.SameKeep ||| MergeFlags.KeepIdentical
            member x.EntryAMode = 1
            member x.EntryBMode = 1
            member x.BothMode = 2
            member x.IdentMode = 2

    [<Struct>]
    type FMapUnionWith =
        interface IMergeFlags with
            member x.IsMap = true
            member x.Flags = MergeFlags.KeepA ||| MergeFlags.KeepB
            member x.EntryAMode = 1
            member x.EntryBMode = 1
            member x.BothMode = -1
            member x.IdentMode = 0

    [<Struct>]
    type FMapChoose2 =
        interface IMergeFlags with
            member x.IsMap = true
            member x.Flags = 0
            member x.EntryAMode = 0
            member x.EntryBMode = 0
            member x.BothMode = -1
            member x.IdentMode = 0

    [<Struct>]
    type FMapIntersect =
        interface IMergeFlags with
            member x.IsMap = true
            member x.Flags = MergeFlags.DropA ||| MergeFlags.DropB
            member x.EntryAMode = 1
            member x.EntryBMode = 1
            member x.BothMode = -1
            member x.IdentMode = 0

    [<Struct>]
    type FMapComputeDelta =
        interface IMergeFlags with
            member x.IsMap = true
            member x.Flags = MergeFlags.SameDrop ||| MergeFlags.DropIdentical
            member x.EntryAMode = 0
            member x.EntryBMode = 0
            member x.BothMode = -1
            member x.IdentMode = 3

    [<Struct>]
    type FResolvedSet =
        interface IMergeFlags with
            member x.IsMap = false
            member x.Flags = MergeFlags.KeepA
            member x.EntryAMode = 1
            member x.EntryBMode = 0
            member x.BothMode = -1
            member x.IdentMode = 0

    [<Struct>]
    type FResolvedMap =
        interface IMergeFlags with
            member x.IsMap = true
            member x.Flags = MergeFlags.KeepA
            member x.EntryAMode = 1
            member x.EntryBMode = 0
            member x.BothMode = -1
            member x.IdentMode = 0

    /// The decisions of a binary operation. Implemented by structs, so that every operation gets its own
    /// specialized copy of the merge code with the decisions inlined and the flags folded to constants.
    type IMergeOps<'K, 'V> =
        /// The result for a subtree that only exists in a.
        abstract OnlyA : stack : BuilderStack<'K, 'V> * node : SetNode<'K> -> SetNode<'K>
        /// The result for a subtree that only exists in b.
        abstract OnlyB : stack : BuilderStack<'K, 'V> * node : SetNode<'K> -> SetNode<'K>
        /// The result for an entry that only exists in a (false to drop it).
        abstract EntryA : a : SetNode<'K> * index : int * value : byref<'V> -> bool
        /// The result for an entry that only exists in b (false to drop it).
        abstract EntryB : b : SetNode<'K> * index : int * value : byref<'V> -> bool
        /// The result for an entry that exists in both.
        /// 0: drop, 1: a's entry unchanged, 2: b's entry unchanged, 3: new value, 4: unchanged and identical in both.
        abstract Both : a : SetNode<'K> * ai : int * b : SetNode<'K> * bi : int * value : byref<'V> -> int
        /// With DropIdentical / KeepIdentical: the data slots (out of common) holding physically identical entries.
        abstract IdenticalEntries : a : SetNode<'K> * b : SetNode<'K> * common : uint32 -> uint32

    /// Walks two tries simultaneously and builds a new one from the decisions of its operation.
    /// 'V is the value type of the result (unused for sets).
    [<Sealed; AllowNullLiteral>]
    type Merger<'K, 'V, 'F, 'O when 'F : struct and 'F :> IMergeFlags and 'O : struct and 'O :> IMergeOps<'K, 'V>> private () =
        [<ThreadStatic; DefaultValue>]
        static val mutable private cached : Merger<'K, 'V, 'F, 'O>

        let mutable cmp : IEqualityComparer<'K> = null
        let mutable ops = Unchecked.defaultof<'O>
        let mutable fl = Unchecked.defaultof<'F>
        let mutable busy = false
        let stack = BuilderStack<'K, 'V>()
        // set by LookupMerge: the result is the looked up entry, unchanged
        let mutable lookupUnchanged = false
        // set by merges with a virtual (single entry) side: the result is exactly that entry, unchanged.
        let mutable virtualUnchanged = false

        [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
        member private x.EntryA(a : SetNode<'K>, i : int, value : byref<'V>) : bool =
            if fl.EntryAMode = 1 then
                if fl.Flags &&& MergeFlags.KeepA = MergeFlags.KeepA then
                    if fl.IsMap then value <- (asMap<'K, 'V> a).Values.[i]
                    true
                else
                    false
            else
                ops.EntryA(a, i, &value)

        [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
        member private x.EntryB(b : SetNode<'K>, i : int, value : byref<'V>) : bool =
            if fl.EntryBMode = 1 then
                if fl.Flags &&& MergeFlags.KeepB = MergeFlags.KeepB then
                    if fl.IsMap then value <- (asMap<'K, 'V> b).Values.[i]
                    true
                else
                    false
            else
                ops.EntryB(b, i, &value)

        [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
        member private x.Both(a : SetNode<'K>, ai : int, b : SetNode<'K>, bi : int, value : byref<'V>) : int =
            let m = fl.BothMode
            if m < 0 then
                ops.Both(a, ai, b, bi, &value)
            else
                if m = 2 && fl.IsMap then value <- (asMap<'K, 'V> b).Values.[bi]
                m

        [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
        member private x.OnlyA(n : SetNode<'K>) : SetNode<'K> =
            if fl.Flags &&& MergeFlags.KeepA = MergeFlags.KeepA then n
            elif fl.Flags &&& MergeFlags.DropA <> 0 then null
            else ops.OnlyA(stack, n)

        [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
        member private x.OnlyB(n : SetNode<'K>) : SetNode<'K> =
            if fl.Flags &&& MergeFlags.KeepB = MergeFlags.KeepB then n
            elif fl.Flags &&& MergeFlags.DropB <> 0 then null
            else ops.OnlyB(stack, n)

        [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
        member private x.Identical(a : SetNode<'K>, b : SetNode<'K>, common : uint32) : uint32 =
            let m = fl.IdentMode
            if m = 1 then identicalKeys a b common
            elif m = 2 then identicalEntries<'K, 'V> a b common
            elif m = 3 then ops.IdenticalEntries(a, b, common)
            else 0u

        member private x.Busy = busy

        member private x.Start(comparer : IEqualityComparer<'K>, operation : 'O, a : SetNode<'K>, b : SetNode<'K>) : SetNode<'K> =
            busy <- true
            cmp <- comparer
            ops <- operation
            let r = x.Merge(a, b)
            let res = if not (isNull r) && r.Count = 1 then x.Root r else r
            cmp <- null
            ops <- Unchecked.defaultof<'O>
            stack.Release()
            busy <- false
            res

        /// Runs the operation on two tries. The merger is kept per thread together with its builders, so a run
        /// costs no setup. A run that is started by a callback of another one gets a merger of its own, and a
        /// merger that was left by an exception is never used again.
        static member Run(comparer : IEqualityComparer<'K>, operation : 'O, a : SetNode<'K>, b : SetNode<'K>) : SetNode<'K> =
            let m = Merger<'K, 'V, 'F, 'O>.cached
            if isNull m || m.Busy then
                let m = Merger<'K, 'V, 'F, 'O>()
                let res = m.Start(comparer, operation, a, b)
                Merger<'K, 'V, 'F, 'O>.cached <- m
                res
            else
                m.Start(comparer, operation, a, b)

        /// The canonical root for a result with a single entry, which is (unless an input root is the result)
        /// a leftover that does not know where it belongs.
        member private x.Root(n : SetNode<'K>) : SetNode<'K> =
            if n.Head = uint32 TopShift then
                n
            else
                let key = n.Keys.[0]
                let bit = slotBit (hashOf cmp key) TopShift
                if fl.IsMap then MapNode<'K, 'V>(uint32 TopShift, bit, 0u, 1, Arr.single key, Arr.single (asMap<'K, 'V> n).Values.[0], null) :> SetNode<'K>
                else SetNode<'K>(uint32 TopShift, bit, 0u, 1, Arr.single key, null)

        member private x.Pair(k0 : 'K, h0 : uint32, v0 : 'V, k1 : 'K, h1 : uint32, v1 : 'V) : SetNode<'K> =
            if fl.IsMap then MapImpl.pair k0 h0 v0 k1 h1 v1
            else SetImpl.pair k0 h0 k1 h1

        member private x.Node(head : uint32, dataMap : uint32, nodeMap : uint32, count : int, keys : 'K[], values : 'V[], children : SetNode<'K>[]) : SetNode<'K> =
            if fl.IsMap then MapNode<'K, 'V>(head, dataMap, nodeMap, count, keys, values, children) :> SetNode<'K>
            else SetNode<'K>(head, dataMap, nodeMap, count, keys, children)

        /// A node holding one entry that must be consumed (inlined) by the caller right away.
        member private x.Single(key : 'K, value : 'V) : SetNode<'K> =
            if fl.IsMap then
                let n = stack.SingleMap
                n.Keys.[0] <- key
                n.Values.[0] <- value
                n :> SetNode<'K>
            else
                let n = stack.SingleSet
                n.Keys.[0] <- key
                n

        /// The node holding an entry and what is left (r, not null) of the node n (with the given shift),
        /// which does not cover the hash of the entry.
        member private x.Join(hash : uint32, key : 'K, value : 'V, n : SetNode<'K>, shift : int, r : SetNode<'K>) : SetNode<'K> =
            let isMap = fl.IsMap
            let s = splitShift (hash ^^^ n.Head) shift
            let bitE = slotBit hash s
            let bitN = slotBit n.Head s
            let bld = stack.Get s
            if bitN < bitE then
                if isMap then bld.AddMapChild(bitN, r) else bld.AddSetChild(bitN, r)
            if isMap then bld.AddEntry(bitE, key, value) else bld.AddKey(bitE, key)
            if bitN > bitE then
                if isMap then bld.AddMapChild(bitN, r) else bld.AddSetChild(bitN, r)
            if isMap then bld.ToMapNode(headOf hash s) else bld.ToSetNode(headOf hash s)

        member x.Merge(a : SetNode<'K>, b : SetNode<'K>) : SetNode<'K> =
            let flags = fl.Flags
            if isNull a then
                if isNull b then null else x.OnlyB b
            elif isNull b then x.OnlyA a
            elif same a b then
                if flags &&& MergeFlags.SameDrop <> 0 then null
                elif flags &&& MergeFlags.SameKeep <> 0 then a
                else x.MergeDistinct(a, a)
            else x.MergeDistinct(a, b)

        /// Merges two nodes wherever they are: at the same place, one within a single slot of the other one,
        /// or without any hash in common.
        member private x.MergeDistinct(a : SetNode<'K>, b : SetNode<'K>) : SetNode<'K> =
            let sa = shiftOf a
            let sb = shiftOf b
            let diff = a.Head ^^^ b.Head
            if diff = 0u && sa = sb && sa <> BucketShift then
                x.MergeNodes(a, b, sa)
            elif uint64 diff >>> (max sa sb + Bits) <> 0UL then
                x.MergeDisjoint(a, b, splitShift diff (max sa sb))
            elif sa = sb then
                x.MergeBuckets(a, 0, a.Keys.Length, false, b, 0, b.Keys.Length, false)
            elif sa > sb then
                // b is merged as the only child of a temporary node at the place of a
                let w = stack.Wrap(sa, a.Head, b)
                let r = x.MergeNodes(a, w, sa)
                w.Children.[0] <- null
                if same r w then b else r
            else
                let w = stack.Wrap(sb, b.Head, a)
                let r = x.MergeNodes(w, b, sb)
                w.Children.[0] <- null
                if same r w then a else r

        /// Merges two nodes without any hash in common: what is left of them are two slots of a node at the
        /// given level.
        member private x.MergeDisjoint(a : SetNode<'K>, b : SetNode<'K>, shift : int) : SetNode<'K> =
            let ra = x.OnlyA a
            let rb = x.OnlyB b
            if isNull ra then
                rb
            elif isNull rb then
                ra
            else
                let isMap = fl.IsMap
                let bitA = slotBit a.Head shift
                let bitB = slotBit b.Head shift
                let lo = if bitA < bitB then ra else rb
                let hi = if bitA < bitB then rb else ra
                let bld = stack.Get shift
                if isMap then
                    bld.AddMapChild(min bitA bitB, lo)
                    bld.AddMapChild(max bitA bitB, hi)
                    bld.ToMapNode(headOf a.Head shift)
                else
                    bld.AddSetChild(min bitA bitB, lo)
                    bld.AddSetChild(max bitA bitB, hi)
                    bld.ToSetNode(headOf a.Head shift)

        /// Merges the single entry (e, ei) of the other side into the node n of the side that is kept as it is
        /// (a when nIsA). Only the path to the entry is copied.
        member private x.PointMerge(n : SetNode<'K>, e : SetNode<'K>, ei : int, hash : uint32, nIsA : bool) : SetNode<'K> =
            let isMap = fl.IsMap
            let head = n.Head
            let dataMap = n.DataMap
            let nodeMap = n.NodeMap
            let shift = shiftOf n
            let mutable v = Unchecked.defaultof<'V>
            if outside hash head shift then
                // the entry gets a slot next to n
                let has = if nIsA then x.EntryB(e, ei, &v) else x.EntryA(e, ei, &v)
                if has then x.Join(hash, e.Keys.[ei], v, n, shift, n) else n
            elif shift = BucketShift then
                if nIsA then x.MergeBuckets(n, 0, n.Keys.Length, false, e, ei, 1, true)
                else x.MergeBuckets(e, ei, 1, true, n, 0, n.Keys.Length, false)
            else
                let bit = slotBit hash shift
                if dataMap &&& bit <> 0u then
                    let i = indexOf dataMap bit
                    let kn = n.Keys.[i]
                    let ke = e.Keys.[ei]
                    let values = if isMap then (asMap<'K, 'V> n).Values else null
                    if cmp.Equals(kn, ke) then
                        let code = if nIsA then x.Both(n, i, e, ei, &v) else x.Both(e, ei, n, i, &v)
                        if code = 0 then
                            if n.Count = 2 then x.Single(n.Keys.[1 - i], (if isMap then values.[1 - i] else Unchecked.defaultof<'V>))
                            elif dataMap = bit && (nodeMap &&& (nodeMap - 1u)) = 0u then n.Children.[0]
                            else x.Node(head, dataMap ^^^ bit, nodeMap, n.Count - 1, Arr.remove n.Keys i, (if isMap then Arr.remove values i else null), n.Children)
                        elif code = 4 || code = (if nIsA then 1 else 2) then
                            n
                        elif isMap && identical typeof<'V>.IsValueType v values.[i] then
                            // the value does not change
                            n
                        elif isMap then
                            // a new value, or the one of the other side (the key is equal anyway)
                            x.Node(head, dataMap, nodeMap, n.Count, n.Keys, Arr.set values i v, n.Children)
                        else
                            n
                    else
                        let has = if nIsA then x.EntryB(e, ei, &v) else x.EntryA(e, ei, &v)
                        if has then
                            let vn = if isMap then values.[i] else Unchecked.defaultof<'V>
                            let child = x.Pair(kn, hashOf cmp kn, vn, ke, hash, v)
                            x.Node(head, dataMap ^^^ bit, nodeMap ||| bit, n.Count + 1, Arr.remove n.Keys i, (if isMap then Arr.remove values i else null), Arr.insert n.Children (indexOf nodeMap bit) child)
                        else
                            n
                elif nodeMap &&& bit <> 0u then
                    let ci = indexOf nodeMap bit
                    let c = n.Children.[ci]
                    let r = x.PointMerge(c, e, ei, hash, nIsA)
                    if same r c then
                        n
                    elif r.Count = 1 then
                        let i = indexOf dataMap bit
                        let values = if isMap then Arr.insert (asMap<'K, 'V> n).Values i (asMap<'K, 'V> r).Values.[0] else null
                        x.Node(head, dataMap ||| bit, nodeMap ^^^ bit, n.Count - 1, Arr.insert n.Keys i r.Keys.[0], values, Arr.remove n.Children ci)
                    else
                        x.Node(head, dataMap, nodeMap, n.Count + r.Count - c.Count, n.Keys, (if isMap then (asMap<'K, 'V> n).Values else null), Arr.set n.Children ci r)
                else
                    let has = if nIsA then x.EntryB(e, ei, &v) else x.EntryA(e, ei, &v)
                    if has then
                        let i = indexOf dataMap bit
                        let values = if isMap then Arr.insert (asMap<'K, 'V> n).Values i v else null
                        x.Node(head, dataMap ||| bit, nodeMap, n.Count + 1, Arr.insert n.Keys i e.Keys.[ei], values, n.Children)
                    else
                        n

        /// Merges the single entry (e, ei) against the subtree n of the other side when nothing else of n can
        /// survive: a lookup instead of a walk. The result is at most one entry.
        member private x.LookupMerge(n : SetNode<'K>, e : SetNode<'K>, ei : int, eIsA : bool) : SetNode<'K> =
            let ke = e.Keys.[ei]
            let mutable node = null
            let mutable index = -1
            if n.Count = 2 then
                // both keys of such a node are at hand, in two slots or in a bucket: no hash is needed
                index <- Arr.indexOfKey cmp ke n.Keys 0 2
                if index >= 0 then node <- n
            else
                let struct(m, i) = SetImpl.locate cmp (hashOf cmp ke) ke n
                node <- m
                index <- i
            let mutable v = Unchecked.defaultof<'V>
            if isNull node then
                let has = if eIsA then x.EntryA(e, ei, &v) else x.EntryB(e, ei, &v)
                lookupUnchanged <- has
                if has then x.Single(ke, v) else null
            else
                let code = if eIsA then x.Both(e, ei, node, index, &v) else x.Both(node, index, e, ei, &v)
                lookupUnchanged <- code = 4 || code = (if eIsA then 1 else 2)
                if code = 0 then null
                elif code = 2 then x.Single((if eIsA then node.Keys.[index] else ke), v)
                else x.Single((if eIsA then ke else node.Keys.[index]), v)

        /// Merges (parts of) two key lists whose hashes agree in the bits 2..31. A virtual side is a single entry
        /// of a trie node: when the result is exactly that entry, virtualUnchanged is set and null returned.
        member private x.MergeBuckets(a : SetNode<'K>, aOff : int, aCnt : int, aVirt : bool, b : SetNode<'K>, bOff : int, bCnt : int, bVirt : bool) : SetNode<'K> =
            let isMap = fl.IsMap
            let flags = fl.Flags
            let aIdentity = flags &&& MergeFlags.AIdentity <> 0
            let bIdentity = flags &&& MergeFlags.BIdentity <> 0
            let keys = List<'K>(aCnt + bCnt)
            let values = if isMap then List<'V>(aCnt + bCnt) else null
            let mutable sameA = aIdentity
            let mutable sameB = bIdentity
            let matched : bool[] = Array.zeroCreate bCnt
            let mutable v = Unchecked.defaultof<'V>
            for i in aOff .. aOff + aCnt - 1 do
                let ka = a.Keys.[i]
                let j = Arr.indexOfKey cmp ka b.Keys bOff bCnt
                if j >= 0 then
                    matched.[j - bOff] <- true
                    match x.Both(a, i, b, j, &v) with
                    | 0 ->
                        sameA <- false
                        sameB <- false
                    | 1 ->
                        keys.Add ka
                        if isMap then values.Add v
                        sameB <- false
                    | 2 ->
                        keys.Add b.Keys.[j]
                        if isMap then values.Add v
                        sameA <- false
                    | 3 ->
                        keys.Add ka
                        if isMap then values.Add v
                        sameA <- false
                        sameB <- false
                    | _ ->
                        keys.Add ka
                        if isMap then values.Add v
                else
                    if x.EntryA(a, i, &v) then
                        keys.Add ka
                        if isMap then values.Add v
                        sameB <- false
                    else
                        sameA <- false
            for j in bOff .. bOff + bCnt - 1 do
                if not matched.[j - bOff] then
                    if x.EntryB(b, j, &v) then
                        keys.Add b.Keys.[j]
                        if isMap then values.Add v
                        sameA <- false
                    else
                        sameB <- false

            if aVirt && sameA then
                virtualUnchanged <- true
                null
            elif bVirt && sameB then
                virtualUnchanged <- true
                null
            else
                virtualUnchanged <- false
                if sameA && not aVirt then a
                elif sameB && not bVirt then b
                elif keys.Count = 0 then null
                else
                    // the head of the bucket: a virtual side is a single entry of some other node
                    let head = if aVirt then b.Head else a.Head
                    if isMap then MapNode<'K, 'V>(head, 0u, 0u, keys.Count, keys.ToArray(), values.ToArray(), null) :> SetNode<'K>
                    else SetNode<'K>(head, 0u, 0u, keys.Count, keys.ToArray(), null)

        /// Merges the single entry (e, ei) of one side (a when eIsA) with the subtree n of the other side when
        /// that subtree is neither kept nor dropped as a whole. Sets virtualUnchanged (and returns null) when the
        /// result is exactly the entry, unchanged.
        member private x.MergeEntry(e : SetNode<'K>, ei : int, hash : uint32, n : SetNode<'K>, eIsA : bool) : SetNode<'K> =
            let isMap = fl.IsMap
            let flags = fl.Flags
            let aIdentity = flags &&& MergeFlags.AIdentity <> 0
            let bIdentity = flags &&& MergeFlags.BIdentity <> 0
            let dropA = flags &&& MergeFlags.DropA <> 0
            let dropB = flags &&& MergeFlags.DropB <> 0
            let head = n.Head
            let shift = shiftOf n
            if outside hash head shift then
                // the entry and what is left of n get a slot each
                let mutable v = Unchecked.defaultof<'V>
                let r = if eIsA then x.OnlyB n else x.OnlyA n
                let hasE = if eIsA then x.EntryA(e, ei, &v) else x.EntryB(e, ei, &v)
                virtualUnchanged <- hasE && isNull r && (if eIsA then aIdentity else bIdentity)
                if not hasE then r
                elif virtualUnchanged then null
                elif isNull r then x.Single(e.Keys.[ei], v)
                else x.Join(hash, e.Keys.[ei], v, n, shift, r)
            elif shift = BucketShift then
                if eIsA then x.MergeBuckets(e, ei, 1, true, n, 0, n.Keys.Length, false)
                else x.MergeBuckets(n, 0, n.Keys.Length, false, e, ei, 1, true)
            else
                let ebit = slotBit hash shift
                let nData = n.DataMap
                let nNode = n.NodeMap
                let mutable sameE = if eIsA then aIdentity else bIdentity
                let mutable sameN = if eIsA then bIdentity else aIdentity
                let mutable rest = nData ||| nNode ||| ebit
                if (if eIsA then dropA else dropB) && (nData ||| nNode) &&& ebit = 0u then
                    rest <- rest ^^^ ebit
                    sameE <- false
                let ke = e.Keys.[ei]
                let bld = stack.Get shift
                let mutable v = Unchecked.defaultof<'V>
                let mutable w = Unchecked.defaultof<'V>
                let mutable di = 0
                let mutable ci = 0
                while rest <> 0u do
                    let bit = rest &&& (0u - rest)
                    rest <- rest ^^^ bit
                    if nData &&& bit <> 0u then
                        let kn = n.Keys.[di]
                        if bit = ebit then
                            if cmp.Equals(ke, kn) then
                                let code = if eIsA then x.Both(e, ei, n, di, &v) else x.Both(n, di, e, ei, &v)
                                let ka = if eIsA then ke else kn
                                let kb = if eIsA then kn else ke
                                match code with
                                | 0 ->
                                    sameE <- false
                                    sameN <- false
                                | 1 ->
                                    if isMap then bld.AddEntry(bit, ka, v) else bld.AddKey(bit, ka)
                                    if eIsA then sameN <- false else sameE <- false
                                | 2 ->
                                    if isMap then bld.AddEntry(bit, kb, v) else bld.AddKey(bit, kb)
                                    if eIsA then sameE <- false else sameN <- false
                                | 3 ->
                                    if isMap then bld.AddEntry(bit, ka, v) else bld.AddKey(bit, ka)
                                    sameE <- false
                                    sameN <- false
                                | _ ->
                                    if isMap then bld.AddEntry(bit, ka, v) else bld.AddKey(bit, ka)
                            else
                                let hasE = if eIsA then x.EntryA(e, ei, &v) else x.EntryB(e, ei, &v)
                                let hasN = if eIsA then x.EntryB(n, di, &w) else x.EntryA(n, di, &w)
                                if hasE && hasN then
                                    let hn = hashOf cmp kn
                                    if eIsA then bld.AddNode(bit, x.Pair(ke, hash, v, kn, hn, w))
                                    else bld.AddNode(bit, x.Pair(kn, hn, w, ke, hash, v))
                                    sameE <- false
                                    sameN <- false
                                elif hasE then
                                    if isMap then bld.AddEntry(bit, ke, v) else bld.AddKey(bit, ke)
                                    sameN <- false
                                elif hasN then
                                    if isMap then bld.AddEntry(bit, kn, w) else bld.AddKey(bit, kn)
                                    sameE <- false
                                else
                                    sameE <- false
                                    sameN <- false
                        else
                            let hasN = if eIsA then x.EntryB(n, di, &w) else x.EntryA(n, di, &w)
                            if hasN then
                                if isMap then bld.AddEntry(bit, kn, w) else bld.AddKey(bit, kn)
                                sameE <- false
                            else
                                sameN <- false
                        di <- di + 1
                    elif nNode &&& bit <> 0u then
                        let c = n.Children.[ci]
                        if bit = ebit then
                            let r = x.MergeEntry(e, ei, hash, c, eIsA)
                            if virtualUnchanged then
                                (if eIsA then x.EntryA(e, ei, &v) else x.EntryB(e, ei, &v)) |> ignore
                                if isMap then bld.AddEntry(bit, ke, v) else bld.AddKey(bit, ke)
                                sameN <- false
                            else
                                sameE <- false
                                if not (same r c) then sameN <- false
                                if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)
                        else
                            let r = if eIsA then x.OnlyB c else x.OnlyA c
                            if not (same r c) then sameN <- false
                            if not (isNull r) then sameE <- false
                            if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)
                        ci <- ci + 1
                    else
                        let hasE = if eIsA then x.EntryA(e, ei, &v) else x.EntryB(e, ei, &v)
                        if hasE then
                            if isMap then bld.AddEntry(bit, ke, v) else bld.AddKey(bit, ke)
                            sameN <- false
                        else
                            sameE <- false

                if sameE then
                    bld.Clear()
                    virtualUnchanged <- true
                    null
                else
                    virtualUnchanged <- false
                    if sameN then
                        bld.Clear()
                        n
                    elif bld.Count = 1 then
                        let mutable k = Unchecked.defaultof<'K>
                        bld.TakeSingle(&k, &v)
                        x.Single(k, v)
                    elif isMap then
                        bld.ToMapNode head
                    else
                        bld.ToSetNode head

        /// Merges two set nodes at the same place that hold nothing but keys, for an operation whose result
        /// is a selection of the keys of a (intersect, difference): no builder is needed for that.
        member private x.SelectKeys(a : SetNode<'K>, b : SetNode<'K>) : SetNode<'K> =
            let keep = Leaves.keptSlots cmp a b (fl.BothMode = 4) (fl.Flags &&& MergeFlags.KeepA = MergeFlags.KeepA)
            if keep = a.DataMap && fl.Flags &&& MergeFlags.AIdentity <> 0 then a
            elif keep = b.DataMap && fl.Flags &&& MergeFlags.BIdentity <> 0 then b
            elif keep = 0u then null
            elif keep &&& (keep - 1u) = 0u then x.Single(a.Keys.[indexOf a.DataMap keep], Unchecked.defaultof<'V>)
            else Leaves.select a keep

        /// Merges two trie nodes at the same place. One of them may be the temporary node of the level.
        member private x.MergeNodes(a : SetNode<'K>, b : SetNode<'K>, shift : int) : SetNode<'K> =
            let isMap = fl.IsMap
            let flags = fl.Flags
            let aIdentity = flags &&& MergeFlags.AIdentity <> 0
            let bIdentity = flags &&& MergeFlags.BIdentity <> 0
            let keepA = flags &&& MergeFlags.KeepA = MergeFlags.KeepA
            let keepB = flags &&& MergeFlags.KeepB = MergeFlags.KeepB
            let sameDrop = flags &&& MergeFlags.SameDrop <> 0
            let sameKeep = flags &&& MergeFlags.SameKeep <> 0
            let dropIdentical = flags &&& MergeFlags.DropIdentical <> 0
            let dropA = flags &&& MergeFlags.DropA <> 0
            let dropB = flags &&& MergeFlags.DropB <> 0
            let keepIdentical = flags &&& MergeFlags.KeepIdentical <> 0

            let aData = a.DataMap
            let aNode = a.NodeMap
            let bData = b.DataMap
            let bNode = b.NodeMap
            if not isMap && dropB && (aNode ||| bNode) = 0u && fl.EntryAMode = 1 && (fl.BothMode = 0 || fl.BothMode = 4) then
                x.SelectKeys(a, b)
            else
                let mutable sameA = aIdentity
                let mutable sameB = bIdentity
                let mutable rest = aData ||| aNode ||| bData ||| bNode
                let mutable keysShared = false
                // slots whose content is taken over from a as it is (added to the result at the very end, if needed at all);
                // not from a temporary node, whose child array would become a part of the result
                let aReal = not (same a (stack.Wrapper shift))
                let mutable deferKeys = 0u
                let mutable deferNodes = 0u
                // slots whose content is taken over from b as it is
                let mutable deferKeysB = 0u
                let mutable deferNodesB = 0u

                if dropA then
                    let only = (aData ||| aNode) &&& ~~~(bData ||| bNode)
                    if only <> 0u then
                        rest <- rest &&& ~~~only
                        sameA <- false
                if dropB then
                    let only = (bData ||| bNode) &&& ~~~(aData ||| aNode)
                    if only <> 0u then
                        rest <- rest &&& ~~~only
                        sameB <- false

                if keepA && aReal then
                    // what only a has is taken over as it is
                    let only = (aData ||| aNode) &&& ~~~(bData ||| bNode)
                    if only <> 0u then
                        deferKeys <- only &&& aData
                        deferNodes <- only &&& aNode
                        rest <- rest &&& ~~~only
                        sameB <- false

                if keepB then
                    // what only b has is taken over as it is
                    let only = (bData ||| bNode) &&& ~~~(aData ||| aNode)
                    if only <> 0u then
                        deferKeysB <- only &&& bData
                        deferNodesB <- only &&& bNode
                        rest <- rest &&& ~~~only
                        sameA <- false

                // skip what is physically shared
                let commonData = aData &&& bData
                if commonData <> 0u then
                    if dropIdentical then
                        let skip = x.Identical(a, b, commonData)
                        if skip <> 0u then
                            rest <- rest &&& ~~~skip
                            sameA <- false
                            sameB <- false
                    elif keepIdentical then
                        let ident = x.Identical(a, b, commonData)
                        deferKeys <- deferKeys ||| ident
                        rest <- rest &&& ~~~ident
                    else
                        keysShared <- same a.Keys b.Keys
                let commonNodes = aNode &&& bNode
                if (sameDrop || sameKeep) && commonNodes <> 0u then
                    let skip = sharedChildren a b
                    if skip <> 0u then
                        if sameDrop then
                            rest <- rest &&& ~~~skip
                            sameA <- false
                            sameB <- false
                        elif aReal then
                            rest <- rest &&& ~~~skip
                            deferNodes <- deferNodes ||| skip

                let bld = stack.Get shift
                let mutable va = Unchecked.defaultof<'V>
                let mutable vb = Unchecked.defaultof<'V>

                while rest <> 0u do
                    let bit = rest &&& (0u - rest)
                    rest <- rest ^^^ bit
                    if aData &&& bit <> 0u then
                        let ai = indexOf aData bit
                        let ka = a.Keys.[ai]
                        if bData &&& bit <> 0u then
                            let bi = indexOf bData bit
                            let kb = b.Keys.[bi]
                            if keysShared || cmp.Equals(ka, kb) then
                                match x.Both(a, ai, b, bi, &va) with
                                | 0 ->
                                    sameA <- false
                                    sameB <- false
                                | 1 ->
                                    if isMap then bld.AddEntry(bit, ka, va) else bld.AddKey(bit, ka)
                                    sameB <- false
                                | 2 ->
                                    if isMap then bld.AddEntry(bit, kb, va) else bld.AddKey(bit, kb)
                                    sameA <- false
                                | 3 ->
                                    if isMap then bld.AddEntry(bit, ka, va) else bld.AddKey(bit, ka)
                                    sameA <- false
                                    sameB <- false
                                | _ ->
                                    if isMap then bld.AddEntry(bit, ka, va) else bld.AddKey(bit, ka)
                            else
                                let hasA = x.EntryA(a, ai, &va)
                                let hasB = x.EntryB(b, bi, &vb)
                                if hasA && hasB then
                                    bld.AddNode(bit, x.Pair(ka, hashOf cmp ka, va, kb, hashOf cmp kb, vb))
                                    sameA <- false
                                    sameB <- false
                                elif hasA then
                                    if isMap then bld.AddEntry(bit, ka, va) else bld.AddKey(bit, ka)
                                    sameB <- false
                                elif hasB then
                                    if isMap then bld.AddEntry(bit, kb, vb) else bld.AddKey(bit, kb)
                                    sameA <- false
                                else
                                    sameA <- false
                                    sameB <- false
                        elif bNode &&& bit <> 0u then
                            // a single entry of a against a subtree of b
                            let bc = b.Children.[indexOf bNode bit]
                            if keepB then
                                let r = x.PointMerge(bc, a, ai, hashOf cmp ka, false)
                                sameA <- false
                                if not (same r bc) then sameB <- false
                                if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)
                            elif dropB then
                                let r = x.LookupMerge(bc, a, ai, true)
                                if not lookupUnchanged then sameA <- false
                                sameB <- false
                                if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)
                            else
                                let r = x.MergeEntry(a, ai, hashOf cmp ka, bc, true)
                                if virtualUnchanged then
                                    x.EntryA(a, ai, &va) |> ignore
                                    if isMap then bld.AddEntry(bit, ka, va) else bld.AddKey(bit, ka)
                                    sameB <- false
                                else
                                    sameA <- false
                                    if not (same r bc) then sameB <- false
                                    if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)
                        else
                            if x.EntryA(a, ai, &va) then
                                if isMap then bld.AddEntry(bit, ka, va) else bld.AddKey(bit, ka)
                                sameB <- false
                            else
                                sameA <- false

                    elif aNode &&& bit <> 0u then
                        let ac = a.Children.[indexOf aNode bit]
                        if bData &&& bit <> 0u then
                            // a subtree of a against a single entry of b
                            let bi = indexOf bData bit
                            let kb = b.Keys.[bi]
                            if keepA then
                                let r =
                                    if dropB && fl.BothMode = 0 && ac.Count = 2 then
                                        // nothing but a removal from a node with two keys: no hash is needed
                                        let i = Arr.indexOfKey cmp kb ac.Keys 0 2
                                        if i < 0 then ac
                                        else x.Single(ac.Keys.[1 - i], (if isMap then (asMap<'K, 'V> ac).Values.[1 - i] else Unchecked.defaultof<'V>))
                                    else
                                        x.PointMerge(ac, b, bi, hashOf cmp kb, true)
                                sameB <- false
                                if not (same r ac) then sameA <- false
                                if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)
                            elif dropA then
                                let r = x.LookupMerge(ac, b, bi, false)
                                if not lookupUnchanged then sameB <- false
                                sameA <- false
                                if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)
                            else
                                let r = x.MergeEntry(b, bi, hashOf cmp kb, ac, false)
                                if virtualUnchanged then
                                    x.EntryB(b, bi, &vb) |> ignore
                                    if isMap then bld.AddEntry(bit, kb, vb) else bld.AddKey(bit, kb)
                                    sameA <- false
                                else
                                    sameB <- false
                                    if not (same r ac) then sameA <- false
                                    if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)
                        elif bNode &&& bit <> 0u then
                            let bc = b.Children.[indexOf bNode bit]
                            if same ac bc && sameKeep then
                                bld.AddNode(bit, ac)
                            else
                                let r = x.Merge(ac, bc)
                                if not (same r ac) then sameA <- false
                                if not (same r bc) then sameB <- false
                                if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)
                        else
                            let r = x.OnlyA ac
                            if not (same r ac) then sameA <- false
                            if not (isNull r) then sameB <- false
                            if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)

                    elif bData &&& bit <> 0u then
                        let bi = indexOf bData bit
                        if x.EntryB(b, bi, &vb) then
                            if isMap then bld.AddEntry(bit, b.Keys.[bi], vb) else bld.AddKey(bit, b.Keys.[bi])
                            sameA <- false
                        else
                            sameB <- false

                    else
                        let bc = b.Children.[indexOf bNode bit]
                        let r = x.OnlyB bc
                        if not (same r bc) then sameB <- false
                        if not (isNull r) then sameA <- false
                        if isMap then bld.AddMapChild(bit, r) else bld.AddSetChild(bit, r)

                if sameA then
                    bld.Clear()
                    a
                elif sameB then
                    bld.Clear()
                    b
                elif (deferKeysB ||| deferNodesB) <> 0u then
                    if bld.Count = 0 && (deferKeys ||| deferNodes ||| deferNodesB) = 0u && (deferKeysB &&& (deferKeysB - 1u)) = 0u then
                        let i = indexOf bData deferKeysB
                        x.Single(b.Keys.[i], (if isMap then (asMap<'K, 'V> b).Values.[i] else Unchecked.defaultof<'V>))
                    else
                        bld.ToNodeWith(isMap, a.Head, a, deferKeys, deferNodes, b, deferKeysB, deferNodesB)
                elif (deferKeys ||| deferNodes) <> 0u then
                    if bld.Count = 0 && deferNodes = 0u && (deferKeys &&& (deferKeys - 1u)) = 0u then
                        let i = indexOf aData deferKeys
                        x.Single(a.Keys.[i], (if isMap then (asMap<'K, 'V> a).Values.[i] else Unchecked.defaultof<'V>))
                    else
                        bld.ToNodeWith(isMap, a.Head, a, deferKeys, deferNodes)
                elif bld.Count = 1 then
                    // the caller inlines a single entry: hand it over without allocating a node for it
                    let mutable k = Unchecked.defaultof<'K>
                    bld.TakeSingle(&k, &va)
                    x.Single(k, va)
                elif isMap then
                    bld.ToMapNode a.Head
                else
                    bld.ToSetNode a.Head

    [<Struct>]
    type SetUnionOps<'K> =
        interface IMergeOps<'K, int> with
            member x.OnlyA(_, n) = n
            member x.OnlyB(_, n) = n
            member x.EntryA(_, _, _) = true
            member x.EntryB(_, _, _) = true
            member x.Both(_, _, _, _, _) = 4
            member x.IdenticalEntries(a, b, common) = identicalKeys a b common

    [<Struct>]
    type SetIntersectOps<'K> =
        interface IMergeOps<'K, int> with
            member x.OnlyA(_, _) = null
            member x.OnlyB(_, _) = null
            member x.EntryA(_, _, _) = false
            member x.EntryB(_, _, _) = false
            member x.Both(_, _, _, _, _) = 4
            member x.IdenticalEntries(a, b, common) = identicalKeys a b common

    [<Struct>]
    type SetDifferenceOps<'K> =
        interface IMergeOps<'K, int> with
            member x.OnlyA(_, n) = n
            member x.OnlyB(_, _) = null
            member x.EntryA(_, _, _) = true
            member x.EntryB(_, _, _) = false
            member x.Both(_, _, _, _, _) = 0
            member x.IdenticalEntries(a, b, common) = identicalKeys a b common

    [<Struct>]
    type SetXorOps<'K> =
        interface IMergeOps<'K, int> with
            member x.OnlyA(_, n) = n
            member x.OnlyB(_, n) = n
            member x.EntryA(_, _, _) = true
            member x.EntryB(_, _, _) = true
            member x.Both(_, _, _, _, _) = 0
            member x.IdenticalEntries(a, b, common) = identicalKeys a b common

    [<Struct>]
    type SetComputeDeltaOps<'K, 'OP>(onlyLeft : 'K -> voption<'OP>, onlyRight : 'K -> voption<'OP>) =
        interface IMergeOps<'K, 'OP> with
            member x.OnlyA(stack, n) = SetImpl.chooseToMapAt stack onlyLeft false n
            member x.OnlyB(stack, n) = SetImpl.chooseToMapAt stack onlyRight false n
            member x.EntryA(a, i, value) =
                match onlyLeft a.Keys.[i] with
                | ValueSome v ->
                    value <- v
                    true
                | ValueNone ->
                    false
            member x.EntryB(b, i, value) =
                match onlyRight b.Keys.[i] with
                | ValueSome v ->
                    value <- v
                    true
                | ValueNone ->
                    false
            member x.Both(_, _, _, _, _) = 0
            member x.IdenticalEntries(a, b, common) = identicalKeys a b common

    [<Struct>]
    type MapUnionOps<'K, 'V> =
        interface IMergeOps<'K, 'V> with
            member x.OnlyA(_, n) = n
            member x.OnlyB(_, n) = n
            member x.EntryA(a, i, value) =
                value <- (asMap<'K, 'V> a).Values.[i]
                true
            member x.EntryB(b, i, value) =
                value <- (asMap<'K, 'V> b).Values.[i]
                true
            member x.Both(_, _, b, bi, value) =
                value <- (asMap<'K, 'V> b).Values.[bi]
                2
            member x.IdenticalEntries(a, b, common) = identicalEntries<'K, 'V> a b common

    [<Struct>]
    type MapUnionWithOps<'K, 'V>(resolve : OptimizedClosures.FSharpFunc<'K, 'V, 'V, voption<'V>>) =
        interface IMergeOps<'K, 'V> with
            member x.OnlyA(_, n) = n
            member x.OnlyB(_, n) = n
            member x.EntryA(a, i, value) =
                value <- (asMap<'K, 'V> a).Values.[i]
                true
            member x.EntryB(b, i, value) =
                value <- (asMap<'K, 'V> b).Values.[i]
                true
            member x.Both(a, ai, b, bi, value) =
                match resolve.Invoke(a.Keys.[ai], (asMap<'K, 'V> a).Values.[ai], (asMap<'K, 'V> b).Values.[bi]) with
                | ValueSome v ->
                    value <- v
                    3
                | ValueNone ->
                    0
            member x.IdenticalEntries(_, _, _) = 0u

    [<Struct>]
    type MapChoose2Ops<'K, 'A, 'B, 'C>
        (mapping : OptimizedClosures.FSharpFunc<'K, voption<'A>, voption<'B>, voption<'C>>,
         onlyA : OptimizedClosures.FSharpFunc<'K, 'A, voption<'C>>,
         onlyB : OptimizedClosures.FSharpFunc<'K, 'B, voption<'C>>) =
        interface IMergeOps<'K, 'C> with
            member x.OnlyA(stack, n) = MapImpl.chooseVAt stack onlyA false n
            member x.OnlyB(stack, n) = MapImpl.chooseVAt stack onlyB false n
            member x.EntryA(a, i, value) =
                match mapping.Invoke(a.Keys.[i], ValueSome (asMap<'K, 'A> a).Values.[i], ValueNone) with
                | ValueSome v ->
                    value <- v
                    true
                | ValueNone ->
                    false
            member x.EntryB(b, i, value) =
                match mapping.Invoke(b.Keys.[i], ValueNone, ValueSome (asMap<'K, 'B> b).Values.[i]) with
                | ValueSome v ->
                    value <- v
                    true
                | ValueNone ->
                    false
            member x.Both(a, ai, b, bi, value) =
                match mapping.Invoke(a.Keys.[ai], ValueSome (asMap<'K, 'A> a).Values.[ai], ValueSome (asMap<'K, 'B> b).Values.[bi]) with
                | ValueSome v ->
                    value <- v
                    3
                | ValueNone ->
                    0
            member x.IdenticalEntries(_, _, _) = 0u

    [<Struct>]
    type MapIntersectOps<'K, 'A, 'B, 'C>(mapping : OptimizedClosures.FSharpFunc<'K, 'A, 'B, 'C>) =
        interface IMergeOps<'K, 'C> with
            member x.OnlyA(_, _) = null
            member x.OnlyB(_, _) = null
            member x.EntryA(_, _, _) = false
            member x.EntryB(_, _, _) = false
            member x.Both(a, ai, b, bi, value) =
                value <- mapping.Invoke(a.Keys.[ai], (asMap<'K, 'A> a).Values.[ai], (asMap<'K, 'B> b).Values.[bi])
                3
            member x.IdenticalEntries(_, _, _) = 0u

    [<Struct>]
    type MapComputeDeltaOps<'K, 'V, 'OP>
        (remove : OptimizedClosures.FSharpFunc<'K, 'V, voption<'OP>>,
         add : OptimizedClosures.FSharpFunc<'K, 'V, voption<'OP>>,
         update : OptimizedClosures.FSharpFunc<'K, 'V, 'V, voption<'OP>>) =
        interface IMergeOps<'K, 'OP> with
            member x.OnlyA(stack, n) = MapImpl.chooseVAt stack remove false n
            member x.OnlyB(stack, n) = MapImpl.chooseVAt stack add false n
            member x.EntryA(a, i, value) =
                match remove.Invoke(a.Keys.[i], (asMap<'K, 'V> a).Values.[i]) with
                | ValueSome v ->
                    value <- v
                    true
                | ValueNone ->
                    false
            member x.EntryB(b, i, value) =
                match add.Invoke(b.Keys.[i], (asMap<'K, 'V> b).Values.[i]) with
                | ValueSome v ->
                    value <- v
                    true
                | ValueNone ->
                    false
            member x.Both(a, ai, b, bi, value) =
                match update.Invoke(a.Keys.[ai], (asMap<'K, 'V> a).Values.[ai], (asMap<'K, 'V> b).Values.[bi]) with
                | ValueSome v ->
                    value <- v
                    3
                | ValueNone ->
                    0
            member x.IdenticalEntries(a, b, common) = identicalEntries<'K, 'V> a b common

    // =====================================================================================
    // applyDelta
    // =====================================================================================

    /// The outcome of applying one delta entry: Flags 1 = the key is part of the new state, 2 = there is an
    /// effective delta, 4 = the state entry stays as it is.
    [<Struct>]
    type Resolved<'V, 'D> =
        val mutable public Flags : int
        val mutable public Value : 'V
        val mutable public Delta : 'D
        new(flags : int, value : 'V, delta : 'D) = { Flags = flags; Value = value; Delta = delta }

    module ResolvedImpl =
        /// The state entries of a resolved trie.
        let rec materialize<'K, 'V, 'DOut> (stateIsMap : bool) (stack : BuilderStack<'K, 'V>) (n : SetNode<'K>) : SetNode<'K> =
            let values = (asMap<'K, Resolved<'V, 'DOut>> n).Values
            if isBucket n then
                let keys = n.Keys
                let rk = List<'K>(keys.Length)
                let rv = if stateIsMap then List<'V>(keys.Length) else null
                for i in 0 .. keys.Length - 1 do
                    if values.[i].Flags &&& 1 <> 0 then
                        rk.Add keys.[i]
                        if stateIsMap then rv.Add values.[i].Value
                if rk.Count = 0 then null
                elif stateIsMap then MapNode<'K, 'V>(n.Head, 0u, 0u, rk.Count, rk.ToArray(), rv.ToArray(), null) :> SetNode<'K>
                else SetNode<'K>(n.Head, 0u, 0u, rk.Count, rk.ToArray(), null)
            else
                let b = stack.Get (int (n.Head &&& SlotMask))
                let dataMap = n.DataMap
                let mutable rest = dataMap ||| n.NodeMap
                let mutable i = 0
                let mutable ci = 0
                while rest <> 0u do
                    let bit = rest &&& (0u - rest)
                    rest <- rest ^^^ bit
                    if dataMap &&& bit <> 0u then
                        if values.[i].Flags &&& 1 <> 0 then
                            if stateIsMap then b.AddEntry(bit, n.Keys.[i], values.[i].Value)
                            else b.AddKey(bit, n.Keys.[i])
                        i <- i + 1
                    else
                        let c = materialize<'K, 'V, 'DOut> stateIsMap stack n.Children.[ci]
                        if stateIsMap then b.AddMapChild(bit, c) else b.AddSetChild(bit, c)
                        ci <- ci + 1
                if stateIsMap then b.ToMapNode n.Head else b.ToSetNode n.Head

    /// Merges a resolved trie (b) into the state (a).
    [<Struct>]
    type ResolvedOps<'K, 'V, 'DOut>(stateIsMap : bool) =
        interface IMergeOps<'K, 'V> with
            member x.OnlyA(_, n) = n
            member x.OnlyB(stack, n) = ResolvedImpl.materialize<'K, 'V, 'DOut> stateIsMap stack n
            member x.EntryA(a, i, value) =
                if stateIsMap then value <- (asMap<'K, 'V> a).Values.[i]
                true
            member x.EntryB(b, i, value) =
                let values = (asMap<'K, Resolved<'V, 'DOut>> b).Values
                if values.[i].Flags &&& 1 <> 0 then
                    value <- values.[i].Value
                    true
                else
                    false
            member x.Both(a, ai, b, bi, value) =
                let values = (asMap<'K, Resolved<'V, 'DOut>> b).Values
                let flags = values.[bi].Flags
                if flags &&& 1 = 0 then
                    0
                elif flags &&& 4 <> 0 then
                    if stateIsMap then value <- (asMap<'K, 'V> a).Values.[ai]
                    1
                else
                    value <- values.[bi].Value
                    3
            member x.IdenticalEntries(_, _, _) = 0u

    /// Applies a delta (a map) to a state (a set, or a map when stateIsMap) in three steps:
    /// 1. every delta entry is resolved against the state, giving a trie with the shape of the delta
    /// 2. the effective delta is chosen from that trie
    /// 3. that trie is merged into the state
    [<AbstractClass>]
    type DeltaApplier<'K, 'V, 'D, 'DOut>(cmp : IEqualityComparer<'K>, stateIsMap : bool) =
        let mutable stateChanged = false
        let mutable deltaCount = 0

        /// Returns flags: 1 = keep the key with the given value, 2 = out holds an effective delta.
        abstract Apply : key : 'K * hasOld : bool * old : 'V * delta : 'D * value : byref<'V> * out : byref<'DOut> -> int

        member private x.ResolveEntry(key : 'K, s : SetNode<'K>, index : int, delta : 'D) : Resolved<'V, 'DOut> =
            let hasOld = index >= 0 && not (isNull s)
            let old = if hasOld && stateIsMap then (asMap<'K, 'V> s).Values.[index] else Unchecked.defaultof<'V>
            let mutable value = Unchecked.defaultof<'V>
            let mutable out = Unchecked.defaultof<'DOut>
            let mutable flags = x.Apply(key, hasOld, old, delta, &value, &out)
            if flags &&& 2 <> 0 then deltaCount <- deltaCount + 1
            if flags &&& 1 <> 0 then
                if hasOld && (not stateIsMap || ShallowEqualityComparer<'V>.ShallowEquals(old, value)) then flags <- flags ||| 4
                else stateChanged <- true
            elif hasOld then
                stateChanged <- true
            Resolved<'V, 'DOut>(flags, value, out)

        /// Resolves the delta node against the part of the state that can hold its keys: a state node
        /// (anywhere above, at or below the place of the delta node), or else a single state entry (cand).
        member private x.Resolve(delta : SetNode<'K>, state : SetNode<'K>, cand : SetNode<'K>, candIdx : int) : SetNode<'K> =
            let d = asMap<'K, 'D> delta
            let dHead = d.Head
            let dShift = shiftOf delta
            let mutable s = state
            let mutable cand = cand
            let mutable candIdx = candIdx
            // set when s lies within this single slot of the delta node
            let mutable sBit = 0u
            let mutable search = not (isNull s)
            while search do
                let sShift = shiftOf s
                if outside s.Head dHead (max sShift dShift) then
                    s <- null
                    search <- false
                elif sShift > dShift then
                    // the delta node lies within one slot of s
                    let bit = slotBit dHead sShift
                    if s.NodeMap &&& bit <> 0u then
                        s <- s.Children.[indexOf s.NodeMap bit]
                    else
                        if s.DataMap &&& bit <> 0u then
                            cand <- s
                            candIdx <- indexOf s.DataMap bit
                        s <- null
                        search <- false
                else
                    if sShift < dShift then sBit <- slotBit s.Head dShift
                    search <- false

            let keys = d.Keys
            let res : Resolved<'V, 'DOut>[] = if isNull keys then null else Array.zeroCreate keys.Length
            if dShift = BucketShift then
                for i in 0 .. keys.Length - 1 do
                    let k = keys.[i]
                    if not (isNull s) then
                        res.[i] <- x.ResolveEntry(k, s, Arr.indexOfKey cmp k s.Keys 0 s.Keys.Length, d.Values.[i])
                    elif not (isNull cand) && cmp.Equals(cand.Keys.[candIdx], k) then
                        res.[i] <- x.ResolveEntry(k, cand, candIdx, d.Values.[i])
                    else
                        res.[i] <- x.ResolveEntry(k, null, -1, d.Values.[i])
                MapNode<'K, Resolved<'V, 'DOut>>(dHead, 0u, 0u, d.Count, keys, res, null) :> SetNode<'K>
            else
                let mutable rest = d.DataMap
                let mutable i = 0
                while rest <> 0u do
                    let bit = rest &&& (0u - rest)
                    rest <- rest ^^^ bit
                    let k = keys.[i]
                    if not (isNull s) then
                        if sBit <> 0u then
                            if bit = sBit then
                                let struct(n, j) = SetImpl.locate cmp (hashOf cmp k) k s
                                res.[i] <- x.ResolveEntry(k, n, j, d.Values.[i])
                            else
                                res.[i] <- x.ResolveEntry(k, null, -1, d.Values.[i])
                        elif s.DataMap &&& bit <> 0u then
                            let j = indexOf s.DataMap bit
                            if cmp.Equals(s.Keys.[j], k) then res.[i] <- x.ResolveEntry(k, s, j, d.Values.[i])
                            else res.[i] <- x.ResolveEntry(k, null, -1, d.Values.[i])
                        elif s.NodeMap &&& bit <> 0u then
                            let struct(n, j) = SetImpl.locate cmp (hashOf cmp k) k s.Children.[indexOf s.NodeMap bit]
                            res.[i] <- x.ResolveEntry(k, n, j, d.Values.[i])
                        else
                            res.[i] <- x.ResolveEntry(k, null, -1, d.Values.[i])
                    elif not (isNull cand) && cmp.Equals(cand.Keys.[candIdx], k) then
                        res.[i] <- x.ResolveEntry(k, cand, candIdx, d.Values.[i])
                    else
                        res.[i] <- x.ResolveEntry(k, null, -1, d.Values.[i])
                    i <- i + 1

                let children = d.Children
                let newChildren : SetNode<'K>[] = if isNull children then null else Array.zeroCreate children.Length
                rest <- d.NodeMap
                i <- 0
                while rest <> 0u do
                    let bit = rest &&& (0u - rest)
                    rest <- rest ^^^ bit
                    let dc = children.[i]
                    let child =
                        if not (isNull s) then
                            if sBit <> 0u then x.Resolve(dc, (if bit = sBit then s else null), null, 0)
                            elif s.DataMap &&& bit <> 0u then x.Resolve(dc, null, s, indexOf s.DataMap bit)
                            elif s.NodeMap &&& bit <> 0u then x.Resolve(dc, s.Children.[indexOf s.NodeMap bit], null, 0)
                            else x.Resolve(dc, null, null, 0)
                        else
                            x.Resolve(dc, null, cand, candIdx)
                    Arr.put newChildren i child
                    i <- i + 1
                MapNode<'K, Resolved<'V, 'DOut>>(dHead, d.DataMap, d.NodeMap, d.Count, keys, res, newChildren) :> SetNode<'K>

        /// Returns the effective delta and the new state.
        member x.Run(state : SetNode<'K>, delta : SetNode<'K>) : struct(SetNode<'K> * SetNode<'K>) =
            if isNull delta then
                struct(null, state)
            else
                stateChanged <- false
                deltaCount <- 0
                let resolved = x.Resolve(delta, state, null, 0)

                let effective =
                    if deltaCount = 0 then
                        null
                    elif deltaCount = resolved.Count then
                        MapImpl.map (OptimizedClosures.FSharpFunc<'K, Resolved<'V, 'DOut>, 'DOut>.Adapt(fun _ r -> r.Delta)) resolved
                    else
                        let stack = BuilderStack<'K, 'DOut>.Rent()
                        let choose = OptimizedClosures.FSharpFunc<'K, Resolved<'V, 'DOut>, voption<'DOut>>.Adapt(fun _ r -> if r.Flags &&& 2 <> 0 then ValueSome r.Delta else ValueNone)
                        let res = MapImpl.asRoot<'K, 'DOut> (MapImpl.chooseVAt stack choose false resolved)
                        BuilderStack<'K, 'DOut>.Return stack
                        res

                let newState =
                    if not stateChanged then state
                    elif stateIsMap then Merger<'K, 'V, FResolvedMap, ResolvedOps<'K, 'V, 'DOut>>.Run(cmp, ResolvedOps<'K, 'V, 'DOut>(stateIsMap), state, resolved)
                    else Merger<'K, 'V, FResolvedSet, ResolvedOps<'K, 'V, 'DOut>>.Run(cmp, ResolvedOps<'K, 'V, 'DOut>(stateIsMap), state, resolved)

                struct(effective, newState)

    [<Sealed>]
    type SetDeltaApplier<'K, 'D, 'DOut>(cmp : IEqualityComparer<'K>, apply : OptimizedClosures.FSharpFunc<'K, bool, 'D, struct(bool * voption<'DOut>)>) =
        inherit DeltaApplier<'K, bool, 'D, 'DOut>(cmp, false)
        override x.Apply(key, hasOld, _, delta, _, out) =
            let struct(keep, op) = apply.Invoke(key, hasOld, delta)
            match op with
            | ValueSome o ->
                out <- o
                if keep then 3 else 2
            | ValueNone ->
                if keep then 1 else 0

    [<Sealed>]
    type MapDeltaApplier<'K, 'V, 'D, 'DOut>(cmp : IEqualityComparer<'K>, apply : OptimizedClosures.FSharpFunc<'K, voption<'V>, 'D, struct(voption<'V> * voption<'DOut>)>) =
        inherit DeltaApplier<'K, 'V, 'D, 'DOut>(cmp, true)
        override x.Apply(key, hasOld, old, delta, value, out) =
            let struct(v, op) = apply.Invoke(key, (if hasOld then ValueSome old else ValueNone), delta)
            let mutable flags = 0
            match v with
            | ValueSome v ->
                value <- v
                flags <- 1
            | ValueNone ->
                ()
            match op with
            | ValueSome o ->
                out <- o
                flags <- flags ||| 2
            | ValueNone ->
                ()
            flags

    // =====================================================================================
    // construction
    // =====================================================================================

    /// Builds a trie from any number of keys (and values) at once: the elements are partitioned top down by
    /// the highest five hash bits they differ in (a stable radix sort between two buffers), so every node is
    /// allocated exactly once. Later values win over earlier ones for equal keys.
    [<Sealed; AllowNullLiteral>]
    type BulkBuilder<'K, 'V>(cmp : IEqualityComparer<'K>, isMap : bool, capacity : int) =
        let mutable keys : 'K[] = Array.zeroCreate (max capacity 4)
        let mutable values : 'V[] = if isMap then Array.zeroCreate (max capacity 4) else null
        let mutable hashes : uint32[] = Array.zeroCreate (max capacity 4)
        let mutable count = 0
        let mutable keys1 : 'K[] = null
        let mutable values1 : 'V[] = null
        let mutable hashes1 : uint32[] = null
        // per level and slot: the number of elements, later their position
        let mutable counts : int[] = null
        let mutable slow : NodeBuilder<'K, 'V> = null

        member private x.Grow() =
            let n = keys.Length * 2
            Array.Resize(&keys, n)
            Array.Resize(&hashes, n)
            if isMap then Array.Resize(&values, n)

        member x.Count = count

        member x.Add(key : 'K) =
            if count = keys.Length then x.Grow()
            keys.[count] <- key
            hashes.[count] <- hashOf cmp key
            count <- count + 1

        member x.Add(key : 'K, value : 'V) =
            if count = keys.Length then x.Grow()
            keys.[count] <- key
            values.[count] <- value
            hashes.[count] <- hashOf cmp key
            count <- count + 1

        member private x.BuildPair(k : 'K[], v : 'V[], h : uint32[], i : int) : SetNode<'K> =
            let h0 = h.[i]
            let h1 = h.[i + 1]
            if h0 = h1 && cmp.Equals(k.[i], k.[i + 1]) then
                if isMap then MapNode<'K, 'V>(h0 &&& ~~~3u, 0u, 0u, 1, Arr.single k.[i], Arr.single v.[i + 1], null) :> SetNode<'K>
                else SetNode<'K>(h0 &&& ~~~3u, 0u, 0u, 1, Arr.single k.[i], null)
            elif isMap then
                MapImpl.pair k.[i] h0 v.[i] k.[i + 1] h1 v.[i + 1]
            else
                SetImpl.pair k.[i] h0 k.[i + 1] h1

        /// The bits in which the hashes lo .. hi - 1 differ.
        member private x.Diff(h : uint32[], lo : int, hi : int) : uint32 =
            let mutable any = 0u
            let mutable all = UInt32.MaxValue
            for i in lo .. hi - 1 do
                any <- any ||| h.[i]
                all <- all &&& h.[i]
            any ^^^ all

        /// The shift of the node for elements whose hashes differ in the bits of diff.
        member private x.ShiftOf(diff : uint32) : int =
            if diff >>> 2 = 0u then BucketShift else splitShift diff BucketShift

        /// The bucket for the elements lo .. hi - 1. It holds a single key when all elements have the same one.
        member private x.BuildBucket(k : 'K[], v : 'V[], h : uint32[], lo : int, hi : int) : SetNode<'K> =
            // remove duplicates in place
            let mutable u = lo
            for i in lo .. hi - 1 do
                let key = k.[i]
                let j = Arr.indexOfKey cmp key k lo (u - lo)
                if j >= 0 then
                    if isMap then v.[j] <- v.[i]
                else
                    k.[u] <- key
                    if isMap then v.[u] <- v.[i]
                    u <- u + 1
            let n = u - lo
            if isMap then MapNode<'K, 'V>(h.[lo] &&& ~~~3u, 0u, 0u, n, Array.sub k lo n, Array.sub v lo n, null) :> SetNode<'K>
            else SetNode<'K>(h.[lo] &&& ~~~3u, 0u, 0u, n, Array.sub k lo n, null)

        /// Counts the elements lo .. hi - 1 per slot of the level with the given shift. Returns the slots in use.
        member private x.CountSlots(h : uint32[], lo : int, hi : int, shift : int) : uint32 =
            let off = (shift / Bits) * Width
            Array.Clear(counts, off, Width)
            let mutable used = 0u
            for i in lo .. hi - 1 do
                let s = int ((h.[i] >>> shift) &&& SlotMask)
                counts.[off + s] <- counts.[off + s] + 1
                used <- used ||| (1u <<< s)
            used

        /// The node for the elements lo .. hi - 1, which is expected at the level with the given shift (and is
        /// below it when the hashes do not differ there). It holds a single key when all elements have the same one.
        member private x.BuildNode(flip : bool, lo : int, hi : int, shift : int) : SetNode<'K> =
            let sk = if flip then keys1 else keys
            let sv = if flip then values1 else values
            let sh = if flip then hashes1 else hashes
            let mutable shift = shift
            let mutable used = 0u
            if shift <> BucketShift then
                used <- x.CountSlots(sh, lo, hi, shift)
                if used &&& (used - 1u) = 0u then
                    shift <- x.ShiftOf(x.Diff(sh, lo, hi))
                    if shift <> BucketShift then used <- x.CountSlots(sh, lo, hi, shift)
            if shift = BucketShift then
                x.BuildBucket(sk, sv, sh, lo, hi)
            else
                let dk = if flip then keys else keys1
                let dv = if flip then values else values1
                let dh = if flip then hashes else hashes1
                let off = (shift / Bits) * Width
                let mutable start = lo
                let mutable entryCount = 0
                let mutable childCount = 0
                let mutable rest = used
                while rest <> 0u do
                    let s = off + BitOperations.TrailingZeroCount rest
                    rest <- rest &&& (rest - 1u)
                    let c = counts.[s]
                    counts.[s] <- start
                    start <- start + c
                    if c = 1 then entryCount <- entryCount + 1
                    else childCount <- childCount + 1

                for i in lo .. hi - 1 do
                    let h = sh.[i]
                    let s = off + int ((h >>> shift) &&& SlotMask)
                    let p = counts.[s]
                    Arr.put dk p sk.[i]
                    dh.[p] <- h
                    if isMap then Arr.put dv p sv.[i]
                    counts.[s] <- p + 1

                // counts now holds the end of every group
                let head = headOf sh.[lo] shift
                let rk : 'K[] = if entryCount > 0 then Array.zeroCreate entryCount else null
                let rv : 'V[] = if isMap && entryCount > 0 then Array.zeroCreate entryCount else null
                let rc : SetNode<'K>[] = if childCount > 0 then Array.zeroCreate childCount else null
                let mutable dataMap = 0u
                let mutable ei = 0
                let mutable ci = 0
                let mutable total = 0
                let mutable collapsed = false
                let mutable glo = lo
                rest <- used
                while rest <> 0u do
                    let bit = rest &&& (0u - rest)
                    rest <- rest ^^^ bit
                    let ghi = counts.[off + BitOperations.TrailingZeroCount bit]
                    if ghi - glo = 1 then
                        Arr.put rk ei dk.[glo]
                        if isMap then Arr.put rv ei dv.[glo]
                        ei <- ei + 1
                        dataMap <- dataMap ||| bit
                        total <- total + 1
                    else
                        let child =
                            if ghi - glo = 2 then x.BuildPair(dk, dv, dh, glo)
                            else x.BuildNode(not flip, glo, ghi, shift - Bits)
                        Arr.put rc ci child
                        ci <- ci + 1
                        total <- total + child.Count
                        if child.Count = 1 then collapsed <- true
                    glo <- ghi

                if not collapsed then
                    if isMap then MapNode<'K, 'V>(head, dataMap, used ^^^ dataMap, total, rk, rv, rc) :> SetNode<'K>
                    else SetNode<'K>(head, dataMap, used ^^^ dataMap, total, rk, rc)
                else
                    // duplicate keys left a child with a single key: assemble again, inlining those
                    if isNull slow then slow <- NodeBuilder<'K, 'V>()
                    let b = slow
                    b.Reset()
                    glo <- lo
                    ci <- 0
                    rest <- used
                    while rest <> 0u do
                        let bit = rest &&& (0u - rest)
                        rest <- rest ^^^ bit
                        let ghi = counts.[off + BitOperations.TrailingZeroCount bit]
                        if ghi - glo = 1 then
                            if isMap then b.AddEntry(bit, dk.[glo], dv.[glo]) else b.AddKey(bit, dk.[glo])
                        else
                            if isMap then b.AddMapChild(bit, rc.[ci]) else b.AddSetChild(bit, rc.[ci])
                            ci <- ci + 1
                        glo <- ghi
                    if isMap then b.ToMapNode head else b.ToSetNode head

        /// The node for at most Width elements: those whose indices are the bits of members. Only slots with
        /// several elements get a child, built the same way. It holds a single key when all elements have
        /// the same one.
        member private x.BuildSmall(members : uint32) : SetNode<'K> =
            let mutable any = 0u
            let mutable all = UInt32.MaxValue
            let mutable r = members
            while r <> 0u do
                let h = hashes.[BitOperations.TrailingZeroCount r]
                r <- r &&& (r - 1u)
                any <- any ||| h
                all <- all &&& h
            let first = hashes.[BitOperations.TrailingZeroCount members]
            let diff = any ^^^ all
            if diff >>> 2 = 0u then
                // a bucket: the distinct keys in their order, each with the value of its last element
                let n = BitOperations.PopCount members
                let mutable k : 'K[] = Array.zeroCreate n
                let mutable v : 'V[] = if isMap then Array.zeroCreate n else null
                let mutable u = 0
                r <- members
                while r <> 0u do
                    let i = BitOperations.TrailingZeroCount r
                    r <- r &&& (r - 1u)
                    let j = Arr.indexOfKey cmp keys.[i] k 0 u
                    if j >= 0 then
                        if isMap then v.[j] <- values.[i]
                    else
                        k.[u] <- keys.[i]
                        if isMap then v.[u] <- values.[i]
                        u <- u + 1
                if u < n then
                    k <- Array.sub k 0 u
                    if isMap then v <- Array.sub v 0 u
                if isMap then MapNode<'K, 'V>(first &&& ~~~3u, 0u, 0u, u, k, v, null) :> SetNode<'K>
                else SetNode<'K>(first &&& ~~~3u, 0u, 0u, u, k, null)
            else
                let shift = splitShift diff BucketShift
                let mutable seen = 0u
                let mutable dup = 0u
                r <- members
                while r <> 0u do
                    let bit = slotBit hashes.[BitOperations.TrailingZeroCount r] shift
                    r <- r &&& (r - 1u)
                    dup <- dup ||| (seen &&& bit)
                    seen <- seen ||| bit
                let single = seen ^^^ dup
                let mutable dataMap = single
                let mutable nodeMap = 0u
                let mutable total = BitOperations.PopCount single
                let mutable subs : SetNode<'K>[] = null
                if dup <> 0u then
                    // per slot with several elements: a child, or an entry when they all have the same key
                    subs <- Array.zeroCreate (BitOperations.PopCount dup)
                    let mutable d = dup
                    let mutable si = 0
                    while d <> 0u do
                        let bit = d &&& (0u - d)
                        d <- d ^^^ bit
                        let mutable sub = 0u
                        r <- members
                        while r <> 0u do
                            let i = BitOperations.TrailingZeroCount r
                            r <- r &&& (r - 1u)
                            if slotBit hashes.[i] shift = bit then sub <- sub ||| (1u <<< i)
                        let c = x.BuildSmall sub
                        if c.Count = 1 then dataMap <- dataMap ||| bit
                        else nodeMap <- nodeMap ||| bit
                        total <- total + c.Count
                        Arr.put subs si c
                        si <- si + 1
                let nk = BitOperations.PopCount dataMap
                let k : 'K[] = if nk > 0 then Array.zeroCreate nk else null
                let v : 'V[] = if nk > 0 && isMap then Array.zeroCreate nk else null
                if single <> 0u then
                    r <- members
                    while r <> 0u do
                        let i = BitOperations.TrailingZeroCount r
                        r <- r &&& (r - 1u)
                        let bit = slotBit hashes.[i] shift
                        if single &&& bit <> 0u then
                            let o = indexOf dataMap bit
                            k.[o] <- keys.[i]
                            if isMap then v.[o] <- values.[i]
                let children : SetNode<'K>[] = if nodeMap <> 0u then Array.zeroCreate (BitOperations.PopCount nodeMap) else null
                if dup <> 0u then
                    let mutable d = dup
                    let mutable ci = 0
                    for c in subs do
                        let bit = d &&& (0u - d)
                        d <- d ^^^ bit
                        if c.Count = 1 then
                            let o = indexOf dataMap bit
                            k.[o] <- c.Keys.[0]
                            if isMap then v.[o] <- (asMap<'K, 'V> c).Values.[0]
                        else
                            Arr.put children ci c
                            ci <- ci + 1
                if isMap then MapNode<'K, 'V>(headOf first shift, dataMap, nodeMap, total, k, v, children) :> SetNode<'K>
                else SetNode<'K>(headOf first shift, dataMap, nodeMap, total, k, children)

        member x.Build() : SetNode<'K> =
            if count = 0 then
                null
            else
                let root =
                    if count <= Width then
                        x.BuildSmall(if count = Width then UInt32.MaxValue else (1u <<< count) - 1u)
                    else
                        // the root is at the level of the highest bits the hashes differ in
                        let shift = x.ShiftOf(x.Diff(hashes, 0, count))
                        if shift = BucketShift then
                            x.BuildBucket(keys, values, hashes, 0, count)
                        else
                            keys1 <- Array.zeroCreate count
                            hashes1 <- Array.zeroCreate count
                            if isMap then values1 <- Array.zeroCreate count
                            counts <- Array.zeroCreate (Levels * Width)
                            x.BuildNode(false, 0, count, shift)
                if isMap then MapImpl.asRoot<'K, 'V> root else SetImpl.asRoot root

    module BulkBuilder =
        let inline set (cmp : IEqualityComparer<'K>) (capacity : int) = BulkBuilder<'K, int>(cmp, false, capacity)
        let inline map (cmp : IEqualityComparer<'K>) (capacity : int) : BulkBuilder<'K, 'V> = BulkBuilder<'K, 'V>(cmp, true, capacity)

    // =====================================================================================
    // the functions used by HashSet / HashMap
    // =====================================================================================
    module SetNode =

        let inline contains (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) =
            SetImpl.contains cmp hash key root

        let inline add (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) =
            SetImpl.add cmp hash key root

        let addInPlace' (cmp : IEqualityComparer<'K>) (key : 'K) (root : SetNode<'K>) =
            SetImpl.add cmp (hashOf cmp key) key root

        /// The root itself when it does not contain the key.
        let remove (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) : SetNode<'K> =
            if isNull root then null else SetImpl.remove cmp hash key root

        let tryRemove (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) : struct(bool * SetNode<'K>) =
            if isNull root then
                struct(false, null)
            else
                let res = SetImpl.remove cmp hash key root
                struct(not (same res root), res)

        let alter (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (update : bool -> bool) (root : SetNode<'K>) =
            if SetImpl.contains cmp hash key root then
                if update true then root
                else SetImpl.remove cmp hash key root
            else
                if update false then SetImpl.add cmp hash key root
                else root

        let iter (action : 'K -> unit) (root : SetNode<'K>) = SetImpl.iter action root
        let fold (folder : OptimizedClosures.FSharpFunc<'S, 'K, 'S>) (state : 'S) (root : SetNode<'K>) = SetImpl.fold folder state root
        let exists (predicate : 'K -> bool) (root : SetNode<'K>) = SetImpl.exists predicate root
        let forall (predicate : 'K -> bool) (root : SetNode<'K>) = SetImpl.forall predicate root
        let head (root : SetNode<'K>) = SetImpl.head root
        let toList (acc : list<'K>) (root : SetNode<'K>) = SetImpl.toList acc root
        let copyTo (dst : 'K[]) (index : int) (root : SetNode<'K>) = SetImpl.copyTo dst index root
        let hash (acc : int) (root : SetNode<'K>) = SetImpl.hash DefaultEqualityComparer<'K>.Instance acc root
        let equals (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) = SetImpl.equals cmp a b
        let mapToMap (mapping : 'K -> 'V) (root : SetNode<'K>) = SetImpl.mapToMap mapping root

        let chooseToMapV (mapping : 'K -> voption<'V>) (root : SetNode<'K>) : SetNode<'K> =
            if isNull root then
                null
            else
                let stack = BuilderStack<'K, 'V>.Rent()
                let res = MapImpl.asRoot<'K, 'V> (SetImpl.chooseToMapAt stack mapping false root)
                BuilderStack<'K, 'V>.Return stack
                res

        let filter (predicate : 'K -> bool) (root : SetNode<'K>) : SetNode<'K> =
            if isNull root then
                null
            else
                let stack = BuilderStack<'K, int>.Rent()
                let res = SetImpl.asRoot (SetImpl.filterAt stack predicate false root)
                BuilderStack<'K, int>.Return stack
                res

        let overlaps (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) = SetImpl.overlaps cmp a b
        let subset (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) = SetImpl.subset cmp a b
        let intersectionCount (cmp : IEqualityComparer<'K>) (acc : int) (a : SetNode<'K>) (b : SetNode<'K>) = SetImpl.intersectionCount cmp acc a b

        let union (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) =
            if isNull a then b
            elif isNull b || same a b then a
            elif Leaves.areLeaves a b && a.DataMap &&& b.DataMap = 0u then Leaves.union<'K, int> false a b
            // a single key is added like any key (the trie that holds it already is the result)
            elif b.Count = 1 then SetImpl.add cmp (hashOf cmp b.Keys.[0]) b.Keys.[0] a
            elif a.Count = 1 then SetImpl.add cmp (hashOf cmp a.Keys.[0]) a.Keys.[0] b
            else Merger<'K, int, FSetUnion, SetUnionOps<'K>>.Run(cmp, SetUnionOps<'K>(), a, b)

        let intersect (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) =
            if isNull a || isNull b then
                null
            elif same a b then
                a
            elif Leaves.areLeaves a b then
                let keep = Leaves.keptSlots cmp a b true false
                if keep = b.DataMap && keep <> a.DataMap then b else Leaves.selectRoot a keep
            else
                let mutable a = a
                let mutable b = b
                if not (SetImpl.commonPart &a &b) then null
                elif same a b then a
                else Merger<'K, int, FSetIntersect, SetIntersectOps<'K>>.Run(cmp, SetIntersectOps<'K>(), a, b)

        let difference (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) =
            if isNull a || same a b then null
            elif isNull b then a
            elif Leaves.areLeaves a b then Leaves.selectRoot a (Leaves.keptSlots cmp a b false true)
            else Merger<'K, int, FSetDifference, SetDifferenceOps<'K>>.Run(cmp, SetDifferenceOps<'K>(), a, b)

        let xor (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) =
            if isNull a then b
            elif isNull b then a
            elif same a b then null
            elif Leaves.areLeaves a b && a.DataMap &&& b.DataMap = 0u then Leaves.union<'K, int> false a b
            else Merger<'K, int, FSetXor, SetXorOps<'K>>.Run(cmp, SetXorOps<'K>(), a, b)

        let computeDelta (cmp : IEqualityComparer<'K>) (onlyLeft : 'K -> voption<'OP>) (onlyRight : 'K -> voption<'OP>) (a : SetNode<'K>) (b : SetNode<'K>) : SetNode<'K> =
            if same a b then null
            else Merger<'K, 'OP, FSetComputeDelta, SetComputeDeltaOps<'K, 'OP>>.Run(cmp, SetComputeDeltaOps<'K, 'OP>(onlyLeft, onlyRight), a, b)

        /// Returns the effective delta and the new state.
        let applyDelta (cmp : IEqualityComparer<'K>) (apply : OptimizedClosures.FSharpFunc<'K, bool, 'D, struct(bool * voption<'DOut>)>) (state : SetNode<'K>) (delta : SetNode<'K>) : struct(SetNode<'K> * SetNode<'K>) =
            if isNull delta then struct(null, state)
            else SetDeltaApplier<'K, 'D, 'DOut>(cmp, apply).Run(state, delta)

    module MapNode =

        let inline containsKey<'K, 'V> (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) =
            SetImpl.contains cmp hash key root

        let inline tryFindV<'K, 'V> (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) : voption<'V> =
            MapImpl.tryFindV<'K, 'V> cmp hash key root

        let tryFind<'K, 'V> (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) : option<'V> =
            match MapImpl.tryFindV<'K, 'V> cmp hash key root with
            | ValueSome v -> Some v
            | ValueNone -> None

        let inline add (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (value : 'V) (root : SetNode<'K>) =
            MapImpl.add cmp hash key value root

        let addInPlace' (cmp : IEqualityComparer<'K>) (key : 'K) (value : 'V) (root : SetNode<'K>) =
            MapImpl.add cmp (hashOf cmp key) key value root

        /// The root itself when it does not contain the key.
        let remove<'K, 'V> (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) : SetNode<'K> =
            if isNull root then null else MapImpl.remove<'K, 'V> cmp hash key root

        let tryRemove<'K, 'V> (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (root : SetNode<'K>) : struct(voption<'V> * SetNode<'K>) =
            match MapImpl.tryFindV<'K, 'V> cmp hash key root with
            | ValueSome v -> struct(ValueSome v, MapImpl.remove<'K, 'V> cmp hash key root)
            | ValueNone -> struct(ValueNone, root)

        let alterV (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (update : voption<'V> -> voption<'V>) (root : SetNode<'K>) : SetNode<'K> =
            match MapImpl.tryFindV<'K, 'V> cmp hash key root with
            | ValueSome old ->
                match update (ValueSome old) with
                | ValueSome v -> MapImpl.add cmp hash key v root
                | ValueNone -> MapImpl.remove<'K, 'V> cmp hash key root
            | ValueNone ->
                match update ValueNone with
                | ValueSome v -> MapImpl.add cmp hash key v root
                | ValueNone -> root

        let alter (cmp : IEqualityComparer<'K>) (hash : uint32) (key : 'K) (update : option<'V> -> option<'V>) (root : SetNode<'K>) : SetNode<'K> =
            match MapImpl.tryFindV<'K, 'V> cmp hash key root with
            | ValueSome old ->
                match update (Some old) with
                | Some v -> MapImpl.add cmp hash key v root
                | None -> MapImpl.remove<'K, 'V> cmp hash key root
            | ValueNone ->
                match update None with
                | Some v -> MapImpl.add cmp hash key v root
                | None -> root

        let iter<'K, 'V> (action : OptimizedClosures.FSharpFunc<'K, 'V, unit>) (root : SetNode<'K>) = MapImpl.iter action root
        let fold<'K, 'V, 'S> (folder : OptimizedClosures.FSharpFunc<'S, 'K, 'V, 'S>) (state : 'S) (root : SetNode<'K>) = MapImpl.fold folder state root
        let exists<'K, 'V> (predicate : OptimizedClosures.FSharpFunc<'K, 'V, bool>) (root : SetNode<'K>) = MapImpl.exists predicate root
        let forall<'K, 'V> (predicate : OptimizedClosures.FSharpFunc<'K, 'V, bool>) (root : SetNode<'K>) = MapImpl.forall predicate root
        let toList<'K, 'V> (acc : list<'K * 'V>) (root : SetNode<'K>) = MapImpl.toList acc root
        let toListV<'K, 'V> (acc : list<struct('K * 'V)>) (root : SetNode<'K>) = MapImpl.toListV acc root
        let toValueList<'K, 'V> (acc : list<'V>) (root : SetNode<'K>) = MapImpl.toValueList acc root
        let copyTo<'K, 'V> (dst : ('K * 'V)[]) (index : int) (root : SetNode<'K>) = MapImpl.copyTo dst index root
        let copyToV<'K, 'V> (dst : struct('K * 'V)[]) (index : int) (root : SetNode<'K>) = MapImpl.copyToV dst index root
        let copyValuesTo<'K, 'V> (dst : 'V[]) (index : int) (root : SetNode<'K>) = MapImpl.copyValuesTo dst index root
        let hash<'K, 'V> (acc : int) (root : SetNode<'K>) = MapImpl.hash<'K, 'V> DefaultEqualityComparer<'K>.Instance DefaultEqualityComparer<'V>.Instance acc root
        let equals<'K, 'V> (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) = MapImpl.equals<'K, 'V> cmp a b
        let map<'K, 'V, 'T> (mapping : OptimizedClosures.FSharpFunc<'K, 'V, 'T>) (root : SetNode<'K>) = MapImpl.map mapping root

        let chooseV<'K, 'V, 'T> (mapping : OptimizedClosures.FSharpFunc<'K, 'V, voption<'T>>) (root : SetNode<'K>) : SetNode<'K> =
            if isNull root then
                null
            else
                let stack = BuilderStack<'K, 'T>.Rent()
                let res = MapImpl.asRoot<'K, 'T> (MapImpl.chooseVAt stack mapping false root)
                BuilderStack<'K, 'T>.Return stack
                res

        let choose<'K, 'V, 'T> (mapping : OptimizedClosures.FSharpFunc<'K, 'V, option<'T>>) (root : SetNode<'K>) : SetNode<'K> =
            let mapping =
                OptimizedClosures.FSharpFunc<'K, 'V, voption<'T>>.Adapt(fun k v ->
                    match mapping.Invoke(k, v) with
                    | Some v -> ValueSome v
                    | None -> ValueNone
                )
            chooseV mapping root

        let filter<'K, 'V> (predicate : OptimizedClosures.FSharpFunc<'K, 'V, bool>) (root : SetNode<'K>) : SetNode<'K> =
            if isNull root then
                null
            else
                let stack = BuilderStack<'K, 'V>.Rent()
                let res = MapImpl.asRoot<'K, 'V> (MapImpl.filterAt stack predicate false root)
                BuilderStack<'K, 'V>.Return stack
                res

        let union<'K, 'V> (cmp : IEqualityComparer<'K>) (a : SetNode<'K>) (b : SetNode<'K>) : SetNode<'K> =
            if isNull a then b
            elif isNull b || same a b then a
            elif Leaves.areLeaves a b && a.DataMap &&& b.DataMap = 0u then Leaves.union<'K, 'V> true a b
            elif b.Count = 1 then
                // a single entry is added like any entry, unless that changes nothing
                let key = b.Keys.[0]
                let value = (asMap<'K, 'V> b).Values.[0]
                let hash = hashOf cmp key
                match MapImpl.tryFindV<'K, 'V> cmp hash key a with
                | ValueSome old when identical typeof<'V>.IsValueType old value -> a
                | _ -> MapImpl.add cmp hash key value a
            elif a.Count = 1 then
                // the entries of b win
                let key = a.Keys.[0]
                let hash = hashOf cmp key
                if SetImpl.contains cmp hash key b then b
                else MapImpl.add cmp hash key (asMap<'K, 'V> a).Values.[0] b
            else Merger<'K, 'V, FMapUnion, MapUnionOps<'K, 'V>>.Run(cmp, MapUnionOps<'K, 'V>(), a, b)

        let unionWithV<'K, 'V> (cmp : IEqualityComparer<'K>) (resolve : OptimizedClosures.FSharpFunc<'K, 'V, 'V, voption<'V>>) (a : SetNode<'K>) (b : SetNode<'K>) : SetNode<'K> =
            if isNull a then
                b
            elif isNull b then
                a
            elif same a b then
                // every entry meets itself
                chooseV (OptimizedClosures.FSharpFunc<'K, 'V, voption<'V>>.Adapt(fun k v -> resolve.Invoke(k, v, v))) a
            elif Leaves.areLeaves a b && a.DataMap &&& b.DataMap = 0u then
                Leaves.union<'K, 'V> true a b
            else Merger<'K, 'V, FMapUnionWith, MapUnionWithOps<'K, 'V>>.Run(cmp, MapUnionWithOps<'K, 'V>(resolve), a, b)

        let unionWith<'K, 'V> (cmp : IEqualityComparer<'K>) (resolve : OptimizedClosures.FSharpFunc<'K, 'V, 'V, 'V>) (a : SetNode<'K>) (b : SetNode<'K>) : SetNode<'K> =
            let resolve = OptimizedClosures.FSharpFunc<'K, 'V, 'V, voption<'V>>.Adapt(fun k l r -> ValueSome (resolve.Invoke(k, l, r)))
            unionWithV cmp resolve a b

        let choose2V (cmp : IEqualityComparer<'K>) (mapping : OptimizedClosures.FSharpFunc<'K, voption<'A>, voption<'B>, voption<'C>>) (a : SetNode<'K>) (b : SetNode<'K>) : SetNode<'K> =
            if isNull a && isNull b then null
            else (
                let onlyA = OptimizedClosures.FSharpFunc<'K, 'A, voption<'C>>.Adapt(fun k v -> mapping.Invoke(k, ValueSome v, ValueNone))
                let onlyB = OptimizedClosures.FSharpFunc<'K, 'B, voption<'C>>.Adapt(fun k v -> mapping.Invoke(k, ValueNone, ValueSome v))
                Merger<'K, 'C, FMapChoose2, MapChoose2Ops<'K, 'A, 'B, 'C>>.Run(cmp, MapChoose2Ops<'K, 'A, 'B, 'C>(mapping, onlyA, onlyB), a, b))

        let intersect (cmp : IEqualityComparer<'K>) (mapping : OptimizedClosures.FSharpFunc<'K, 'A, 'B, 'C>) (a : SetNode<'K>) (b : SetNode<'K>) : SetNode<'K> =
            if isNull a || isNull b then
                null
            else
                let mutable a = a
                let mutable b = b
                if not (SetImpl.commonPart &a &b) then null
                else Merger<'K, 'C, FMapIntersect, MapIntersectOps<'K, 'A, 'B, 'C>>.Run(cmp, MapIntersectOps<'K, 'A, 'B, 'C>(mapping), a, b)

        let computeDelta
            (cmp : IEqualityComparer<'K>)
            (remove : OptimizedClosures.FSharpFunc<'K, 'V, voption<'OP>>)
            (add : OptimizedClosures.FSharpFunc<'K, 'V, voption<'OP>>)
            (update : OptimizedClosures.FSharpFunc<'K, 'V, 'V, voption<'OP>>)
            (a : SetNode<'K>) (b : SetNode<'K>) : SetNode<'K> =
            if same a b then null
            else Merger<'K, 'OP, FMapComputeDelta, MapComputeDeltaOps<'K, 'V, 'OP>>.Run(cmp, MapComputeDeltaOps<'K, 'V, 'OP>(remove, add, update), a, b)

        /// Returns the effective delta and the new state.
        let applyDelta (cmp : IEqualityComparer<'K>) (apply : OptimizedClosures.FSharpFunc<'K, voption<'V>, 'D, struct(voption<'V> * voption<'DOut>)>) (state : SetNode<'K>) (delta : SetNode<'K>) : struct(SetNode<'K> * SetNode<'K>) =
            if isNull delta then struct(null, state)
            else MapDeltaApplier<'K, 'V, 'D, 'DOut>(cmp, apply).Run(state, delta)
