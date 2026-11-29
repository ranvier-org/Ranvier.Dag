namespace Ranvier.Dag

open System
open System.Threading

/// <summary>
/// Non-generic marker interface implemented by all <see cref="T:Ranvier.Dag.IHasher`1"/> instances for heterogeneous storage.
/// </summary>
type IHasher = interface end

/// <summary>
/// A typed, immutable, reflection-free 128-bit Merkle hashing policy for values of type <typeparamref name="T"/>.
/// </summary>
/// <remarks>
/// Built-in combinators live in <see cref="T:Ranvier.Dag.Hasher"/> and <see cref="T:Ranvier.Dag.StructuralPrimitives"/>.
/// Composed <c>IHasher&lt;'T&gt;</c> instances are thread-safe and intended to be defined once as module-level values.
/// </remarks>
type IHasher<'T> =
    inherit IHasher

    /// <summary>Computes the 128-bit digest of <paramref name="value"/>.</summary>
    abstract Hash: value: 'T -> Hash

/// <summary>
/// Pairs a value of type <typeparamref name="T"/> with the 128-bit <see cref="Hash"/> that identifies its content.
/// </summary>
[<Struct; NoComparison>]
type Hashed<'T> =
    {
        /// <summary>The 128-bit content hash identifying <see cref="Value"/>.</summary>
        Hash: Hash
        /// <summary>The captured value.</summary>
        Value: 'T
    }

[<AllowNullLiteral>]
type internal IHashed =
    abstract Hash: Hash
    abstract BoxedValue: obj

/// <summary>
/// Identifies one memoized node in a computation graph: a rule operation tag applied to an argument digest.
/// </summary>
[<Struct; CustomEquality; NoComparison>]
type NodeKey =
    /// <summary>The operation tag of the rule.</summary>
    val Op: OpTag

    /// <summary>The 128-bit digest of the rule's argument.</summary>
    val Arg: Hash

    /// <summary>Constructs a node key from an operation tag and argument digest.</summary>
    new(op: OpTag, arg: Hash) = { Op = op; Arg = arg }

    /// <inheritdoc />
    override this.ToString() =
        this.Op.DisplayName + "(" + this.Arg.Short + ")"

    /// <summary>Tests exact equality with another <see cref="NodeKey"/>.</summary>
    member this.Equals(k: NodeKey) =
        this.Arg.Equals k.Arg && this.Op.Equals k.Op

    /// <inheritdoc />
    override this.Equals(o: obj) =
        match o with
        | :? NodeKey as k -> this.Equals k
        | _ -> false

    /// <inheritdoc />
    override this.GetHashCode() =
        int this.Arg.Lo
        ^^^ (this.Op.GetHashCode () * 0x9E3779B1)

    interface IEquatable<NodeKey> with
        member this.Equals(k: NodeKey) =
            this.Equals k

/// <summary>
/// One recorded dependency edge: the demanded <see cref="NodeKey"/> paired with the <see cref="Hash"/> observed when demanded.
/// </summary>
[<Struct; NoComparison>]
type Dep =
    {
        /// <summary>The demanded node key.</summary>
        Key: NodeKey
        /// <summary>The 128-bit hash observed for <see cref="Key"/>.</summary>
        Observed: Hash
    }

module internal DepIdentity =
    let edgeTag = Op.define "dependency-edge"
    let inputOpTag = Op.define "$input"
    let derivedResultTag = Op.define "$derived-result"

    let inline edgeHash (dependency: Dep) : Hash =
        Hash.derive2 edgeTag (Hash.derive1 dependency.Key.Op dependency.Key.Arg) dependency.Observed

    let computeDerivedHash (ruleTag: OpTag) (argHash: Hash) (deps: Dep[]) : Hash =
        if deps.Length = 0 then
            Hash.derive1 derivedResultTag (Hash.derive1 ruleTag argHash)
        elif deps.Length = 1 then
            let eh = edgeHash deps[0]
            Hash.derive2 derivedResultTag (Hash.derive1 ruleTag argHash) eh
        else
            let edgeHashes = Array.zeroCreate<Hash> deps.Length

            for i = 0 to deps.Length - 1 do
                edgeHashes[i] <- edgeHash deps[i]

            Array.sortInPlace edgeHashes
            let buf = Array.zeroCreate<Hash>(1 + edgeHashes.Length)
            buf[0] <- Hash.derive1 ruleTag argHash
            Array.blit edgeHashes 0 buf 1 edgeHashes.Length
            Hash.deriveArray derivedResultTag buf

/// <summary>
/// A demanded node's result bundled with the 128-bit digest observed by the demand that produced it.
/// </summary>
/// <remarks>
/// <para>Hash a <c>NodeRef&lt;'T&gt;</c> as a rule argument via <see cref="P:Ranvier.Dag.Hasher.nodeRef``1"/>. It hashes to the
/// demanded node identity combined with its observed result digest, so references from distinct nodes with equal result
/// digests still hash apart while repeated equal observations of the same node reuse downstream cache entries.</para>
/// <para>The dependency edge to the referenced node belongs to the rule body that executed <c>demand</c> or <c>input</c>,
/// not to a downstream rule that receives the <c>NodeRef&lt;'T&gt;</c> as its argument.</para>
/// </remarks>
[<Sealed>]
type NodeRef<'T> internal (dependency: Dep, value: 'T) =
    /// <summary>The value produced by the demanded node.</summary>
    member _.Value: 'T = value

    /// <summary>The 128-bit digest observed when the node was demanded.</summary>
    member _.Hash: Hash = dependency.Observed

    member internal _.Dep: Dep = dependency

    /// <inheritdoc />
    override _.ToString() =
        dependency.Key.ToString ()

/// <summary>
/// Classifies external inputs by how frequently they change so unchanged durability tiers validate in constant time.
/// </summary>
[<RequireQualifiedAccess>]
type InputDurability =
    /// <summary>Frequently edited inputs such as active source files (the default).</summary>
    | Low
    /// <summary>Rarely changed inputs such as target-framework reference assemblies, SDK manifests, or compiler flags.</summary>
    | High

[<Flags>]
type internal InputTiers =
    | None = 0
    | Low = 1
    | High = 2

module internal RuntimeTypeId =
    let mutable nextId = 0

[<AbstractClass; Sealed>]
type internal RuntimeTypeToken<'T>() =
    static let id = Interlocked.Increment (&RuntimeTypeId.nextId)
    static member Id = id

/// <summary>
/// Internal untyped key identifying an external input by name, closed runtime value type token, and durability tier.
/// </summary>
[<CustomEquality; CustomComparison>]
type InputKey =
    internal
        {
            Name: string
            TypeToken: int
            Tier: InputTiers
            Hash: Hash
        }

    member internal this.CompareIdentity(other: InputKey) =
        let hi = this.Hash.Hi.CompareTo other.Hash.Hi

        if hi <> 0 then
            hi
        else
            let lo = this.Hash.Lo.CompareTo other.Hash.Lo

            if lo <> 0 then
                lo
            else
                let tier = (int this.Tier).CompareTo(int other.Tier)

                if tier <> 0 then
                    tier
                else
                    let tok = this.TypeToken.CompareTo other.TypeToken

                    if tok <> 0 then
                        tok
                    else
                        String.CompareOrdinal (this.Name, other.Name)

    member private this.HasSameIdentity(other: InputKey) =
        obj.ReferenceEquals (this, other)
        || (not (obj.ReferenceEquals (other, null))
            && this.CompareIdentity other = 0)

    /// <inheritdoc />
    override this.Equals(other: obj) =
        match other with
        | :? InputKey as key -> this.HasSameIdentity key
        | _ -> false

    /// <inheritdoc />
    override this.GetHashCode() =
        int this.Hash.Lo

    interface IEquatable<InputKey> with
        member this.Equals(other: InputKey) =
            this.HasSameIdentity other

    interface IComparable<InputKey> with
        member this.CompareTo(other: InputKey) =
            if obj.ReferenceEquals (other, null) then
                1
            else
                this.CompareIdentity other

    interface IComparable with
        member this.CompareTo(other: obj) =
            match other with
            | null -> 1
            | :? InputKey as k -> this.CompareIdentity k
            | _ -> invalidArg "other" "Expected a Ranvier.Dag.InputKey."

/// <summary>
/// A typed key addressing an external value in a <see cref="T:Ranvier.Dag.Snapshot"/>.
/// </summary>
/// <remarks>
/// Input identity incorporates <see cref="P:Ranvier.Dag.Input`1.Name"/>, the closed CLR value type <typeparamref name="T"/>,
/// and <see cref="P:Ranvier.Dag.Input`1.Durability"/>, so inputs sharing a name across distinct types or durability tiers
/// never collide, while independently constructed <c>Input&lt;'T&gt;</c> instances with the same name, type, and durability alias.
/// </remarks>
[<Sealed>]
type Input<'T>(name: string, durability: InputDurability) =
    let safeName = if isNull name then nullArg "name" else name
    let typeToken = RuntimeTypeToken<'T>.Id

    let key =
        let tier, tierCode =
            match durability with
            | InputDurability.Low -> InputTiers.Low, 1
            | InputDurability.High -> InputTiers.High, 2

        let nameHash = Hash.ofString safeName
        let metaHash = Hash (uint64 (uint32 typeToken), uint64 (uint32 tierCode))

        let combined =
            Hash (
                nameHash.Lo
                ^^^ (metaHash.Lo * 0x9E3779B97F4A7C15UL),
                nameHash.Hi ^^^ metaHash.Hi
            )

        {
            Name = safeName
            TypeToken = typeToken
            Tier = tier
            Hash =
                Hash.ofUInt64 combined.Lo
                |> fun h -> Hash (h.Lo ^^^ combined.Hi, h.Hi ^^^ nameHash.Lo)
        }

    /// <summary>Creates a <see cref="F:Ranvier.Dag.InputDurability.Low"/> external input key with the given name.</summary>
    new(name: string) = Input<'T>(name, InputDurability.Low)

    /// <summary>The logical name of this input key.</summary>
    member _.Name = safeName

    /// <summary>The durability tier of this input key.</summary>
    member _.Durability = durability

    member internal _.Key = key

    /// <inheritdoc />
    override _.ToString() = safeName

/// <summary>
/// Binds an <see cref="T:Ranvier.Dag.Input`1"/> key to its canonical <see cref="T:Ranvier.Dag.IHasher`1"/> content policy.
/// </summary>
/// <remarks>
/// Writers pass a <c>SnapshotInput&lt;'T&gt;</c> and a value to <c>Snapshot.Set</c> or <c>SnapshotBuilder.Set</c> so every
/// write site shares one consistent hashing policy without drift. Rule bodies read the input via <see cref="P:Ranvier.Dag.SnapshotInput`1.Key"/>
/// (or directly through <c>input bound</c>).
/// </remarks>
[<Sealed>]
type SnapshotInput<'T>(key: Input<'T>, hasher: IHasher<'T>) =
    do
        if obj.ReferenceEquals (key, null) then
            nullArg "key"

        if obj.ReferenceEquals (hasher, null) then
            nullArg "hasher"

    /// <summary>Creates a bound snapshot input with a new <see cref="T:Ranvier.Dag.Input`1"/> of the specified name and durability.</summary>
    new(name: string, hasher: IHasher<'T>, durability: InputDurability) = SnapshotInput<'T>(Input<'T>(name, durability), hasher)

    /// <summary>Creates a <see cref="F:Ranvier.Dag.InputDurability.Low"/> bound snapshot input with the specified name.</summary>
    new(name: string, hasher: IHasher<'T>) = SnapshotInput<'T>(Input<'T>(name, InputDurability.Low), hasher)

    /// <summary>The underlying typed <see cref="T:Ranvier.Dag.Input`1"/> key read by rules.</summary>
    member _.Key = key

    /// <summary>The <see cref="T:Ranvier.Dag.IHasher`1"/> policy used to hash values written to this input.</summary>
    member _.Hasher = hasher

    /// <summary>The logical name of the underlying input key.</summary>
    member _.Name = key.Name

    /// <summary>The durability tier of the underlying input key.</summary>
    member _.Durability = key.Durability

    /// <inheritdoc />
    override _.ToString() = key.Name

/// <summary>
/// Companion constructors for <see cref="T:Ranvier.Dag.Input`1"/> and <see cref="T:Ranvier.Dag.SnapshotInput`1"/>.
/// </summary>
[<RequireQualifiedAccess>]
module Input =
    /// <summary>Creates an unbound <see cref="T:Ranvier.Dag.Input`1"/> key for pre-hashed capture payloads.</summary>
    let key (name: string) : Input<'T> =
        Input<'T>(name, InputDurability.Low)

    /// <summary>Creates an unbound <see cref="T:Ranvier.Dag.Input`1"/> key with explicit durability.</summary>
    let keyWithDurability (durability: InputDurability) (name: string) : Input<'T> =
        Input<'T>(name, durability)

    /// <summary>Binds an existing <see cref="T:Ranvier.Dag.Input`1"/> key to <paramref name="hasher"/>.</summary>
    let bind (hasher: IHasher<'T>) (key: Input<'T>) : SnapshotInput<'T> =
        SnapshotInput<'T>(key, hasher)

    /// <summary>Defines a <see cref="F:Ranvier.Dag.InputDurability.Low"/> <see cref="T:Ranvier.Dag.SnapshotInput`1"/> bound to <paramref name="hasher"/>.</summary>
    let define (name: string) (hasher: IHasher<'T>) : SnapshotInput<'T> =
        SnapshotInput<'T>(Input<'T>(name, InputDurability.Low), hasher)

    /// <summary>Defines a <see cref="T:Ranvier.Dag.SnapshotInput`1"/> with explicit <paramref name="durability"/> bound to <paramref name="hasher"/>.</summary>
    let defineWithDurability (durability: InputDurability) (name: string) (hasher: IHasher<'T>) : SnapshotInput<'T> =
        SnapshotInput<'T>(Input<'T>(name, durability), hasher)

/// <summary>
/// Controls how a rule derives the 128-bit identity hash of its computed output.
/// </summary>
[<NoComparison; NoEquality>]
type HashMode<'T> =
    /// <summary>
    /// Combines the rule tag, argument hash, and sorted observed dependency hashes without inspecting the result payload.
    /// Any upstream hash change propagates through a derived rule.
    /// </summary>
    | Derived
    /// <summary>
    /// Hashes the computed result payload with an explicit <see cref="T:Ranvier.Dag.IHasher`1"/>. Recomputing an equal
    /// hash stops downstream invalidation (early cutoff).
    /// </summary>
    | Firewall of IHasher<'T>

/// <summary>
/// Governs how long an <see cref="T:Ranvier.Dag.Engine"/> retains memoized nodes of a rule, budgeted independently per rule.
/// </summary>
[<RequireQualifiedAccess>]
type Retention =
    /// <summary>Retains at most <paramref name="maxNodes"/> nodes for the rule, evicting least recently used nodes first.</summary>
    | Count of maxNodes: int
    /// <summary>
    /// Retains nodes while their summed entry weights stay within <paramref name="budget"/>, evicting least recently used
    /// nodes first. Each remembered entry weighs at least <c>1L</c>.
    /// </summary>
    | Weight of budget: int64
    /// <summary>
    /// Retains nodes while reachable through remembered dependency traces from a budgeted (<c>Count</c> or <c>Weight</c>)
    /// node, an active evaluation frame, or one of the engine's <c>MaxUnreferenced</c> most recent unreferenced nodes.
    /// </summary>
    | WhileReferenced

/// <summary>
/// Reports the currently retained node count and summed weight of a rule on an <see cref="T:Ranvier.Dag.Engine"/>.
/// </summary>
[<Struct>]
type RetainedNodes =
    {
        /// <summary>The number of retained nodes currently resident for the rule.</summary>
        Nodes: int
        /// <summary>The summed weight of retained entries under <see cref="F:Ranvier.Dag.Retention.Weight"/>, or <c>0L</c> otherwise.</summary>
        Weight: int64
    }

/// <summary>
/// Scheduling priority for sessions competing for worker capacity on an <see cref="T:Ranvier.Dag.Engine"/>.
/// </summary>
type Priority =
    /// <summary>Interactive or latency-sensitive work scheduled ahead of queued background demands.</summary>
    | Foreground
    /// <summary>Speculative or batch background work scheduled behind foreground demands in FIFO order.</summary>
    | Background

/// <summary>
/// Diagnostic report produced when <see cref="T:Ranvier.Dag.DeterminismCheck"/> detects that re-executing a cached node
/// against the same snapshot disagreed with its remembered hash or dependency set.
/// </summary>
[<Sealed>]
type DeterminismReport internal (op: string, node: string, remembered: Hash, recomputed: Hash, missing: string[], extra: string[]) =

    /// <summary>The display name of the rule operation.</summary>
    member _.Op: string = op

    /// <summary>The formatted node key (<c>op(argHash)</c>).</summary>
    member _.Node: string = node

    /// <summary>The 128-bit hash previously remembered for the node.</summary>
    member _.Remembered: Hash = remembered

    /// <summary>The 128-bit hash produced when recomputing the node against the same snapshot.</summary>
    member _.Recomputed: Hash = recomputed

    /// <summary>Dependencies recorded in the remembered trace that were not demanded during recomputation.</summary>
    member _.MissingDeps: string[] = missing

    /// <summary>Dependencies demanded during recomputation that were absent from the remembered trace.</summary>
    member _.ExtraDeps: string[] = extra

    /// <inheritdoc />
    override _.ToString() =
        let part (label: string) (xs: string[]) =
            if xs.Length = 0 then
                ""
            else
                "; " + label + ": " + String.Join (", ", xs)

        let hashes =
            if remembered.Equals recomputed then
                "same hash, different dependencies"
            else
                remembered.Short + " -> " + recomputed.Short

        node
        + ": "
        + hashes
        + part "unrecorded" extra
        + part "not re-demanded" missing

/// <summary>
/// Raised by <see cref="F:Ranvier.Dag.DeterminismCheck.Raise"/> on the first determinism disagreement.
/// </summary>
exception NondeterministicRule of report: DeterminismReport

/// <summary>
/// Configures runtime verification of memoized hits by re-running rule bodies and comparing hashes and dependency sets.
/// </summary>
[<NoComparison; NoEquality>]
type DeterminismCheck =
    /// <summary>Normal incremental operation; validated hits are reused without recomputing rule bodies.</summary>
    | Off
    /// <summary>Recomputes every validated hit and raises <see cref="T:Ranvier.Dag.NondeterministicRule"/> on the first discrepancy.</summary>
    | Raise
    /// <summary>Recomputes every validated hit and invokes the thread-safe callback for each discrepancy found.</summary>
    | Report of (DeterminismReport -> unit)

/// <summary>
/// Raised when a rule demands itself directly, transitively, or across concurrent fibers/workers in a wait cycle.
/// </summary>
exception CycleDetected of path: string list

/// <summary>
/// Configuration parameters for an <see cref="T:Ranvier.Dag.Engine"/>.
/// </summary>
type EngineOptions =
    {
        /// <summary>
        /// Maximum number of unreferenced <see cref="F:Ranvier.Dag.Retention.WhileReferenced"/> nodes protected in the
        /// engine nursery before mark-and-sweep collection can reclaim them. Must be at least <c>1</c>.
        /// </summary>
        MaxUnreferenced: int
        /// <summary>
        /// Maximum number of recent execution traces retained per resident node for fast undo/branch switching.
        /// Under <see cref="F:Ranvier.Dag.Retention.Weight"/>, every retained trace's weight is counted against the rule's budget.
        /// Must be at least <c>1</c>.
        /// </summary>
        MaxEntriesPerNode: int
        /// <summary>
        /// Maximum concurrent worker permits used for parallel <c>Fork</c> (<c>Computed.traverseParallel</c> / <c>and!</c>)
        /// execution and concurrent sessions. Must be at least <c>1</c>.
        /// </summary>
        Workers: int
        /// <summary>
        /// Number of interpreter steps executed per cooperative scheduling slice when multiple fibers compete for workers.
        /// Must be at least <c>1</c>.
        /// </summary>
        StepsPerSlice: int
    }

    /// <summary>
    /// Default engine configuration: <c>MaxUnreferenced = 64</c>, <c>MaxEntriesPerNode = 4</c>,
    /// <c>Workers = max 1 Environment.ProcessorCount</c>, and <c>StepsPerSlice = 64</c>.
    /// </summary>
    static member Default =
        {
            MaxUnreferenced = 64
            MaxEntriesPerNode = 4
            Workers = max 1 Environment.ProcessorCount
            StepsPerSlice = 64
        }
