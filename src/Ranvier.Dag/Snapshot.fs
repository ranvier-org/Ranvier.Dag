namespace Ranvier.Dag

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Threading

[<Sealed>]
type internal InputRevision(id: int64, previous: int64, key: InputKey voption, content: Hash voption) =
    static let mutable nextId = 0L
    static let empty = InputRevision (0L, -1L, ValueNone, ValueNone)

    static member Empty = empty

    static member Fresh() =
        let id = Interlocked.Increment (&nextId)
        InputRevision (id, id, ValueNone, ValueNone)

    member _.Id = id
    member private _.Previous = previous
    member private _.Key = key
    member private _.Content = content

    member _.Change(changedKey: InputKey, changedContent: Hash voption) =
        InputRevision (Interlocked.Increment (&nextId), id, ValueSome changedKey, changedContent)

    member this.Matches(other: InputRevision) =
        obj.ReferenceEquals (this, other)
        || (previous = other.Previous
            && content = other.Content
            && key = other.Key)

[<Struct; NoEquality; NoComparison>]
type internal InputRevisions =
    {
        Low: InputRevision
        High: InputRevision
    }

    static member Empty =
        {
            Low = InputRevision.Empty
            High = InputRevision.Empty
        }

    member this.Change(key: InputKey, content: Hash voption) =
        if key.Tier = InputTiers.High then
            {
                Low = this.Low
                High = this.High.Change (key, content)
            }
        else
            {
                Low = this.Low.Change (key, content)
                High = this.High
            }

    member this.Refresh(tiers: InputTiers) =
        {
            Low =
                if tiers &&& InputTiers.Low = InputTiers.None then
                    this.Low
                else
                    InputRevision.Fresh ()
            High =
                if tiers &&& InputTiers.High = InputTiers.None then
                    this.High
                else
                    InputRevision.Fresh ()
        }

    member this.Matches(other: InputRevisions, tiers: InputTiers) =
        (tiers &&& InputTiers.Low = InputTiers.None
         || this.Low.Matches other.Low)
        && (tiers &&& InputTiers.High = InputTiers.None
            || this.High.Matches other.High)

[<Sealed; AllowNullLiteral>]
type internal RevisionStep(id: int64, rootId: int64, depth: int, parent: RevisionStep, changedKey: InputKey, changedEntry: IHashed voption) =
    static let mutable nextId = 0L
    static let empty = RevisionStep (0L, 0L, 0, null, Unchecked.defaultof<InputKey>, ValueNone)

    static member Empty = empty

    static member FreshRoot() =
        let id = Interlocked.Increment (&nextId)
        RevisionStep (id, id, 0, null, Unchecked.defaultof<InputKey>, ValueNone)

    static member Extend(prev: RevisionStep, key: InputKey, entry: IHashed voption) =
        let id = Interlocked.Increment (&nextId)

        if prev.Depth >= 64 then
            RevisionStep (id, id, 0, null, Unchecked.defaultof<InputKey>, ValueNone)
        else
            RevisionStep (id, prev.RootId, prev.Depth + 1, prev, key, entry)

    member _.Id = id
    member _.RootId = rootId
    member _.Depth = depth
    member _.Parent = parent
    member _.ChangedKey = changedKey
    member _.ChangedEntry = changedEntry

[<NoComparison>]
type internal SnapshotCell<'T> =
    {
        Hash: Hash
        Value: 'T
    }

    member this.AsHashed: Hashed<'T> = { Hash = this.Hash; Value = this.Value }

    interface IHashed with
        member this.Hash = this.Hash
        member this.BoxedValue = box this.Value

[<Struct; RequireQualifiedAccess; NoComparison; NoEquality>]
type private SnapshotStorage =
    | Small of entries: KeyValuePair<InputKey, IHashed>[]
    | Large of dictionary: ImmutableDictionary<InputKey, IHashed> * byHash: ImmutableDictionary<Hash, struct (InputKey * IHashed)>

module private SnapshotArray =
    [<Literal>]
    let MaxEntries = 128

    let findIndex (entries: KeyValuePair<InputKey, IHashed>[]) (key: InputKey) : int =
        let mutable lo = 0
        let mutable hi = entries.Length - 1
        let mutable found = -1

        while lo <= hi && found = -1 do
            let mid = lo + ((hi - lo) >>> 1)
            let cmp = entries[mid].Key.CompareIdentity key

            if cmp = 0 then found <- mid
            elif cmp < 0 then lo <- mid + 1
            else hi <- mid - 1

        if found >= 0 then found else ~~~lo

    let findByHash (entries: KeyValuePair<InputKey, IHashed>[]) (keyHash: Hash) : struct (InputKey * IHashed) voption =
        let mutable lo = 0
        let mutable hi = entries.Length - 1
        let mutable result = ValueNone

        while lo <= hi && result.IsNone do
            let mid = lo + ((hi - lo) >>> 1)
            let k = entries[mid].Key
            let cmpHi = k.Hash.Hi.CompareTo keyHash.Hi
            let cmp = if cmpHi <> 0 then cmpHi else k.Hash.Lo.CompareTo keyHash.Lo

            if cmp = 0 then
                result <- ValueSome (struct (k, entries[mid].Value))
            elif cmp < 0 then
                lo <- mid + 1
            else
                hi <- mid - 1

        result

    let sortedCopy (source: IReadOnlyCollection<KeyValuePair<InputKey, IHashed>>) =
        let arr = Array.zeroCreate<KeyValuePair<InputKey, IHashed>> source.Count
        let mutable i = 0

        for kv in source do
            arr[i] <- kv
            i <- i + 1

        Array.sortInPlaceWith (fun (a: KeyValuePair<InputKey, IHashed>) b -> a.Key.CompareIdentity b.Key) arr
        arr

/// <summary>
/// An immutable, persistent map of typed external inputs observed by a <see cref="T:Ranvier.Dag.Session"/>.
/// </summary>
/// <remarks>
/// Small snapshots (up to 128 inputs) use a compact sorted array; larger snapshots promote transparently to an
/// <see cref="T:System.Collections.Immutable.ImmutableDictionary`2"/> and demote back when keys are removed.
/// </remarks>
[<Sealed>]
type Snapshot private (storage: SnapshotStorage, revisions: InputRevisions, step: RevisionStep) =
    static let empty =
        Snapshot (SnapshotStorage.Small Array.empty, InputRevisions.Empty, RevisionStep.Empty)

    /// <summary>The empty snapshot with zero inputs.</summary>
    static member Empty = empty

    member internal _.Revisions = revisions
    member internal _.Step = step

    static member internal FromEntries(entries: Dictionary<InputKey, IHashed>, revisions: InputRevisions) =
        let step = RevisionStep.FreshRoot ()

        if entries.Count = 0 then
            Snapshot (SnapshotStorage.Small Array.empty, revisions, step)
        elif entries.Count <= SnapshotArray.MaxEntries then
            Snapshot (SnapshotStorage.Small (SnapshotArray.sortedCopy entries), revisions, step)
        else
            let b = ImmutableDictionary.CreateBuilder<InputKey, IHashed>()

            let bh =
                ImmutableDictionary.CreateBuilder<Hash, struct (InputKey * IHashed)>(HashComparer.Instance)

            for kv in entries do
                b.Add (kv.Key, kv.Value)
                bh[kv.Key.Hash] <- struct (kv.Key, kv.Value)

            Snapshot (SnapshotStorage.Large (b.ToImmutable (), bh.ToImmutable ()), revisions, step)

    /// <summary>The number of distinct typed inputs stored in this snapshot.</summary>
    member _.Count =
        match storage with
        | SnapshotStorage.Small entries -> entries.Length
        | SnapshotStorage.Large (dictionary, _) -> dictionary.Count

    member internal _.TryFindRaw(key: InputKey) : IHashed voption =
        match storage with
        | SnapshotStorage.Small entries ->
            let idx = SnapshotArray.findIndex entries key
            if idx >= 0 then ValueSome entries[idx].Value else ValueNone
        | SnapshotStorage.Large (dictionary, _) ->
            match dictionary.TryGetValue key with
            | true, v -> ValueSome v
            | _ -> ValueNone

    member internal _.TryFindByKeyHash(keyHash: Hash) : struct (InputKey * IHashed) voption =
        match storage with
        | SnapshotStorage.Small entries -> SnapshotArray.findByHash entries keyHash
        | SnapshotStorage.Large (_, byHash) ->
            match byHash.TryGetValue keyHash with
            | true, tup -> ValueSome tup
            | _ -> ValueNone

    /// <summary>True when <paramref name="key"/> is bound in this snapshot.</summary>
    member this.ContainsKey(key: Input<'T>) : bool =
        (this.TryFindRaw key.Key).IsSome

    /// <summary>True when <paramref name="input"/>'s key is bound in this snapshot.</summary>
    member this.ContainsKey(input: SnapshotInput<'T>) : bool =
        (this.TryFindRaw input.Key.Key).IsSome

    /// <summary>Looks up the <see cref="T:Ranvier.Dag.Hashed`1"/> value bound to <paramref name="key"/>, if present.</summary>
    member this.TryFind(key: Input<'T>) : Hashed<'T> voption =
        match this.TryFindRaw key.Key with
        | ValueSome v -> ValueSome (v :?> SnapshotCell<'T>).AsHashed
        | ValueNone -> ValueNone

    /// <summary>Looks up the <see cref="T:Ranvier.Dag.Hashed`1"/> value bound to <paramref name="input"/>, if present.</summary>
    member this.TryFind(input: SnapshotInput<'T>) : Hashed<'T> voption =
        this.TryFind input.Key

    /// <summary>Returns a new snapshot with <paramref name="key"/> set to <paramref name="value"/> identified by explicit capture digest <paramref name="hash"/>.</summary>
    member _.Set(key: Input<'T>, hash: Hash, value: 'T) : Snapshot =
        let entry: SnapshotCell<'T> = { Hash = hash; Value = value }
        let boxed = entry :> IHashed
        let inputKey = key.Key

        match storage with
        | SnapshotStorage.Small entries ->
            let index = SnapshotArray.findIndex entries inputKey

            let nextRev =
                if
                    index >= 0
                    && entries[index].Value.Hash.Equals hash
                then
                    revisions
                else
                    revisions.Change (inputKey, ValueSome hash)

            let nextStep = RevisionStep.Extend (step, inputKey, ValueSome boxed)

            if index >= 0 then
                if obj.Equals (entries[index].Value, entry) then
                    Snapshot (storage, nextRev, nextStep)
                else
                    let updated = Array.copy entries
                    updated[index] <- KeyValuePair<InputKey, IHashed>(inputKey, boxed)
                    Snapshot (SnapshotStorage.Small updated, nextRev, nextStep)
            elif entries.Length = SnapshotArray.MaxEntries then
                let builder = ImmutableDictionary.CreateBuilder<InputKey, IHashed>()

                let bh =
                    ImmutableDictionary.CreateBuilder<Hash, struct (InputKey * IHashed)>(HashComparer.Instance)

                for kv in entries do
                    builder.Add (kv.Key, kv.Value)
                    bh[kv.Key.Hash] <- struct (kv.Key, kv.Value)

                builder.Add (inputKey, boxed)
                bh[inputKey.Hash] <- struct (inputKey, boxed)
                Snapshot (SnapshotStorage.Large (builder.ToImmutable (), bh.ToImmutable ()), nextRev, nextStep)
            else
                let insertAt = ~~~index
                let updated = Array.zeroCreate (entries.Length + 1)
                Array.Copy (entries, 0, updated, 0, insertAt)
                updated[insertAt] <- KeyValuePair<InputKey, IHashed>(inputKey, boxed)
                Array.Copy (entries, insertAt, updated, insertAt + 1, entries.Length - insertAt)
                Snapshot (SnapshotStorage.Small updated, nextRev, nextStep)
        | SnapshotStorage.Large (dictionary, byHash) ->
            let nextRev =
                match dictionary.TryGetValue inputKey with
                | true, previous when previous.Hash.Equals hash -> revisions
                | _ -> revisions.Change (inputKey, ValueSome hash)

            let nextStep = RevisionStep.Extend (step, inputKey, ValueSome boxed)

            Snapshot (
                SnapshotStorage.Large (dictionary.SetItem (inputKey, boxed), byHash.SetItem (inputKey.Hash, struct (inputKey, boxed))),
                nextRev,
                nextStep
            )

    /// <summary>Returns a new snapshot with bound <paramref name="input"/> set to <paramref name="value"/> hashed by <see cref="P:Ranvier.Dag.SnapshotInput`1.Hasher"/>.</summary>
    member this.Set(input: SnapshotInput<'T>, value: 'T) : Snapshot =
        this.Set (input.Key, input.Hasher.Hash value, value)

    /// <summary>Returns a new snapshot with <paramref name="key"/> removed, or the same snapshot instance when absent.</summary>
    member this.Remove(key: Input<'T>) : Snapshot =
        let inputKey = key.Key

        match storage with
        | SnapshotStorage.Small entries ->
            let index = SnapshotArray.findIndex entries inputKey

            if index < 0 then
                this
            else
                let updated = Array.zeroCreate (entries.Length - 1)
                Array.Copy (entries, 0, updated, 0, index)
                Array.Copy (entries, index + 1, updated, index, updated.Length - index)
                let nextRev = revisions.Change (inputKey, ValueNone)
                let nextStep = RevisionStep.Extend (step, inputKey, ValueNone)
                Snapshot (SnapshotStorage.Small updated, nextRev, nextStep)
        | SnapshotStorage.Large (dictionary, byHash) ->
            let updated = dictionary.Remove inputKey

            if obj.ReferenceEquals (updated, dictionary) then
                this
            else
                let nextRev = revisions.Change (inputKey, ValueNone)
                let nextStep = RevisionStep.Extend (step, inputKey, ValueNone)

                if updated.Count > SnapshotArray.MaxEntries then
                    Snapshot (SnapshotStorage.Large (updated, byHash.Remove inputKey.Hash), nextRev, nextStep)
                else
                    Snapshot (SnapshotStorage.Small (SnapshotArray.sortedCopy updated), nextRev, nextStep)

    /// <summary>Returns a new snapshot with <paramref name="input"/>'s key removed, or the same snapshot instance when absent.</summary>
    member this.Remove(input: SnapshotInput<'T>) : Snapshot =
        this.Remove input.Key

/// <summary>
/// Mutable staging builder for assembling or batch-updating typed inputs before publishing an immutable <see cref="T:Ranvier.Dag.Snapshot"/>.
/// </summary>
/// <remarks>
/// Publishing via <see cref="M:Ranvier.Dag.SnapshotBuilder.ToSnapshot"/> advances only the durability tiers whose
/// content hashes changed since the previous publication, preserving constant-time revision hits on untouched tiers.
/// Not thread-safe; mutate from one thread at a time.
/// </remarks>
[<Sealed>]
type SnapshotBuilder() =
    let entries = Dictionary<InputKey, IHashed>()
    let mutable revisions = InputRevisions.Empty
    let mutable dirty = InputTiers.None

    /// <summary>The number of distinct typed inputs currently staged in the builder.</summary>
    member _.Count = entries.Count

    /// <summary>Looks up the staged <see cref="T:Ranvier.Dag.Hashed`1"/> entry for <paramref name="key"/>, if present.</summary>
    member _.TryFind(key: Input<'T>) : Hashed<'T> voption =
        match entries.TryGetValue key.Key with
        | true, value -> ValueSome (value :?> SnapshotCell<'T>).AsHashed
        | _ -> ValueNone

    /// <summary>Looks up the staged <see cref="T:Ranvier.Dag.Hashed`1"/> entry for bound <paramref name="input"/>, if present.</summary>
    member this.TryFind(input: SnapshotInput<'T>) : Hashed<'T> voption =
        this.TryFind input.Key

    /// <summary>Stages <paramref name="value"/> under <paramref name="key"/> with explicit capture digest <paramref name="hash"/>.</summary>
    member _.Set(key: Input<'T>, hash: Hash, value: 'T) : unit =
        let entry: SnapshotCell<'T> = { Hash = hash; Value = value }
        let boxed = entry :> IHashed
        let inputKey = key.Key

        let contentChanged =
            if entries.TryAdd (inputKey, boxed) then
                true
            else
                let previous = entries[inputKey]

                if not (obj.Equals (previous, entry)) then
                    entries[inputKey] <- boxed

                not (previous.Hash.Equals hash)

        if contentChanged then
            dirty <- dirty ||| inputKey.Tier

    /// <summary>Stages <paramref name="value"/> under bound <paramref name="input"/> hashed by <see cref="P:Ranvier.Dag.SnapshotInput`1.Hasher"/>.</summary>
    member this.Set(input: SnapshotInput<'T>, value: 'T) : unit =
        this.Set (input.Key, input.Hasher.Hash value, value)

    /// <summary>Removes <paramref name="key"/> from the staged entries if present.</summary>
    member _.Remove(key: Input<'T>) : bool =
        let inputKey = key.Key

        if entries.Remove inputKey then
            dirty <- dirty ||| inputKey.Tier
            true
        else
            false

    /// <summary>Removes <paramref name="input"/>'s key from the staged entries if present.</summary>
    member this.Remove(input: SnapshotInput<'T>) : bool =
        this.Remove input.Key

    /// <summary>Publishes an immutable <see cref="T:Ranvier.Dag.Snapshot"/>. Subsequent edits to the builder do not mutate published snapshots.</summary>
    member _.ToSnapshot() : Snapshot =
        revisions <- revisions.Refresh dirty
        dirty <- InputTiers.None
        Snapshot.FromEntries (entries, revisions)
