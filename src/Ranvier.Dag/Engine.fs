namespace Ranvier.Dag

open System
open System.Collections.Generic
open System.Runtime.ExceptionServices
open System.Threading
open System.Threading.Tasks
open Ranvier

[<Sealed; AllowNullLiteral>]
type internal NodeResult(hash: Hash, value: obj) =
    member _.Hash = hash
    member _.Value = value

[<Sealed; AllowNullLiteral>]
type internal CompletedClaim(result: NodeResult, tiers: InputTiers) =
    member _.Result = result
    member _.Tiers = tiers

[<AllowNullLiteral>]
type internal IRuleDescriptor =
    abstract RuleId: int
    abstract Tag: OpTag
    abstract Retention: Retention
    abstract CreatePool: engine: obj -> IRulePool
    abstract ExecuteBody: boxedArg: obj -> Instr
    abstract ComputeHash: argHash: Hash * deps: Dep[] * boxedValue: obj -> Hash
    abstract EstimateWeight: boxedValue: obj -> int64

and internal Instr =
    | Done of value: obj
    | Delay of thunk: (unit -> Instr)
    | ReadInput of key: InputKey * reader: (IHashed -> obj)
    | Demand of rule: IRuleDescriptor * argHash: Hash * boxedArg: obj * reader: (NodeResult -> obj)
    | ValidateRoot of key: NodeKey * rule: IRuleDescriptor
    | Bind of inner: Instr * cont: (obj -> Instr)
    | TryFinallyInstr of body: Instr * compensation: (unit -> unit)
    | Fork of branches: Instr[] * join: (obj[] -> Instr)
    | Await of start: (CancellationToken -> Task<obj>)

/// <summary>
/// A pure, composable description of an incremental computation that may read snapshot inputs, demand rules, fork
/// parallel branches, or await asynchronous tasks.
/// </summary>
and [<Struct; NoComparison; NoEquality>] Computed<'T> = internal { Code: Instr }

and [<Sealed; AllowNullLiteral>] internal TraceEntry(deps: Dep[], result: NodeResult, weight: int64, revisions: InputRevisions, tiers: InputTiers) =
    let mutable verifiedRevisions = revisions
    let mutable verifiedTiers = tiers

    member _.Deps = deps
    member _.Result = result
    member _.Weight = weight
    member _.Tiers = verifiedTiers

    member _.TryMatchRevisions(revisions: InputRevisions) : InputTiers voption =
        let rev = verifiedRevisions
        let t = verifiedTiers

        if revisions.Matches (rev, t) then
            ValueSome t
        else
            ValueNone

    member _.MarkVerified(revisions: InputRevisions, tiers: InputTiers) =
        verifiedRevisions <- revisions
        verifiedTiers <- tiers

and [<Struct; CustomEquality; NoComparison>] internal ArgBox<'A> =
    {
        Hash: Hash
        Value: 'A
    }

    override x.Equals(o: obj) =
        match o with
        | :? ArgBox<'A> as y -> x.Hash.Equals y.Hash
        | _ -> false

    override x.GetHashCode() =
        int x.Hash.Lo

    interface IEquatable<ArgBox<'A>> with
        member x.Equals(y: ArgBox<'A>) =
            x.Hash.Equals y.Hash

and [<Sealed>] internal ArgBoxComparer<'A> private () =
    static let instance = ArgBoxComparer<'A>() :> IEqualityComparer<ArgBox<'A>>
    static member Instance = instance

    interface IEqualityComparer<ArgBox<'A>> with
        member _.Equals(a, b) =
            a.Hash.Equals b.Hash

        member _.GetHashCode(a) =
            int a.Hash.Lo

and [<Struct; NoComparison; NoEquality>] internal SlotSummary =
    {
        PrimaryHash: Hash
        TotalWeight: int64
    }

and [<Struct; NoComparison; NoEquality>] internal InputSignalState = { Present: bool; Hash: Hash }

and [<Sealed>] internal InputSignalComparer private () =
    static let instance = InputSignalComparer () :> IEqualityComparer<InputSignalState>
    static member Instance = instance

    interface IEqualityComparer<InputSignalState> with
        member _.Equals(a, b) =
            a.Present = b.Present
            && (not a.Present || a.Hash.Equals b.Hash)

        member _.GetHashCode(a) =
            if a.Present then int a.Hash.Lo else 0

and [<Sealed; AllowNullLiteral>] internal NurseryItem(pool: IRulePool, keyHash: Hash) =
    member _.Pool = pool
    member _.KeyHash = keyHash
    member val Prev: NurseryItem = null with get, set
    member val Next: NurseryItem = null with get, set

and [<Sealed; AllowNullLiteral>] internal InputNode(graph: Graph, key: InputKey) =
    let sigState =
        graph.Run (fun () -> createSignalWithComparer InputSignalComparer.Instance { Present = false; Hash = Hash.zero })

    let mutable curPresent = false
    let mutable curHash = Hash.zero

    member _.Key = key
    member _.KeyHash = key.Hash
    member _.Tier = key.Tier
    member val IsRetained = true with get, set
    member val NurseryLink: NurseryItem = null with get, set
    member val MarkEpoch = 0L with get, set
    member val Pins = 0 with get, set

    member _.Apply(entryOpt: IHashed voption) =
        match entryOpt with
        | ValueSome e ->
            if not curPresent || not (curHash.Equals e.Hash) then
                curPresent <- true
                curHash <- e.Hash
                sigState.Value <- { Present = true; Hash = e.Hash }
        | ValueNone ->
            if curPresent then
                curPresent <- false
                curHash <- Hash.zero

                sigState.Value <- { Present = false; Hash = Hash.zero }

    member _.ReadTracked() =
        sigState.Value |> ignore

and [<Sealed; AllowNullLiteral>] internal ActiveRuleBody() =
    let deps = ResizeArray<Dep>(4)
    let seen = HashSet<NodeKey>()
    let mutable tiers = InputTiers.None

    member _.Tiers = lock deps (fun () -> tiers)

    member _.Record(dep: Dep, depTiers: InputTiers) =
        lock deps (fun () ->
            if seen.Add dep.Key then
                deps.Add dep

            tiers <- tiers ||| depTiers)

    member _.PushDepsTo(stack: Stack<Dep>) =
        lock deps (fun () ->
            for i = 0 to deps.Count - 1 do
                stack.Push deps[i])

    member _.ToArray() =
        lock deps (fun () -> if deps.Count = 0 then Array.empty else deps.ToArray ())

and [<AllowNullLiteral>] internal IRulePool =
    abstract RuleId: int
    abstract Tag: OpTag
    abstract Retention: Retention
    abstract IsBudgeted: bool
    abstract Runs: int
    abstract IncrementRuns: unit -> unit
    abstract ResetStats: unit -> unit
    abstract RetainedNodes: RetainedNodes
    abstract NodeCount: int
    abstract EdgeCounts: (obj * int)[]
    abstract EvictAll: unit -> unit
    abstract ClearAll: unit -> unit
    abstract LeaveNurseryFlag: keyHash: Hash -> unit
    abstract MarkReferenced: keyHash: Hash -> unit
    abstract PinOrCreate: keyHash: Hash * boxedArg: obj -> unit
    abstract PinIfResident: keyHash: Hash -> TraceEntry[] voption
    abstract TryGetBoxedArg: keyHash: Hash -> obj voption
    abstract Unpin: keyHash: Hash -> unit
    abstract TouchNode: keyHash: Hash -> unit
    abstract RememberEntry: keyHash: Hash * boxedArg: obj * entry: TraceEntry * bodyCtx: ActiveRuleBody -> unit
    abstract PromoteEntry: keyHash: Hash * index: int * revisions: InputRevisions * tiers: InputTiers -> unit
    abstract ReplayTracked: keyHash: Hash -> unit
    abstract CollectRoots: epoch: int64 * stack: Stack<Dep> -> int
    abstract MarkReachable: keyHash: Hash * epoch: int64 * stack: Stack<Dep> -> bool
    abstract SweepUnmarked: epoch: int64 -> int

and [<NoComparison; NoEquality>] internal StepOutcome =
    | Completed of obj
    | Yielded
    | Suspended

and [<NoComparison; NoEquality>] internal Frame =
    | ContBind of cont: (obj -> Instr)
    | ContFinally of compensation: (unit -> unit)
    | ContReader of reader: (NodeResult -> obj) * recordDep: bool * depKey: NodeKey * depTiers: InputTiers
    | ContinueValidate of
        key: NodeKey *
        pool: IRulePool *
        entries: TraceEntry[] *
        entryIdx: int *
        depIdx: int *
        accTiers: InputTiers *
        ownsClaim: bool
    | FinishValidate of key: NodeKey * pool: IRulePool * entries: TraceEntry[] * entryIdx: int * depIdx: int * accTiers: InputTiers * ownsClaim: bool
    | FinishCompute of
        key: NodeKey *
        rule: IRuleDescriptor *
        pool: IRulePool *
        boxedArg: obj *
        bodyCtx: ActiveRuleBody *
        prevBodyCtx: ActiveRuleBody *
        ownsClaim: bool
    | FinishDetCheck of
        key: NodeKey *
        rule: IRuleDescriptor *
        remembered: TraceEntry *
        checkCtx: ActiveRuleBody *
        prevBodyCtx: ActiveRuleBody *
        ownsClaim: bool

and [<AllowNullLiteral>] internal ISessionDriver =
    abstract Priority: Priority
    abstract Snapshot: Snapshot
    abstract HasConcurrentClaims: bool
    abstract StepFiberSlice: fiber: Fiber * maxSteps: int -> StepOutcome
    abstract UnwindFiber: fiber: Fiber * error: ExceptionDispatchInfo -> ExceptionDispatchInfo
    abstract OnForkChildDone: child: Fiber * forkState: ForkState * resultOrNull: obj * ediOrNull: ExceptionDispatchInfo -> unit

and [<NoComparison; NoEquality>] internal WaitTarget =
    | WaitNone
    | WaitClaim of claim: InFlightClaim
    | WaitFork of children: Fiber[]

and [<NoComparison; NoEquality>] internal ClaimWaiter = { Fiber: Fiber; WantsCompute: bool }

and [<Sealed; AllowNullLiteral>] internal InFlightClaim(key: NodeKey, owner: Fiber, isComputing: bool) =
    let waiters = ResizeArray<ClaimWaiter>(2)
    member _.Key = key
    member val Owner: Fiber = owner with get, set
    member val IsComputing: bool = isComputing with get, set
    member val HasComputeSpec: bool = false with get, set
    member val Rule: IRuleDescriptor = null with get, set
    member val BoxedArg: obj = null with get, set
    member _.Waiters = waiters

and [<Sealed; AllowNullLiteral>] internal ForkState(parent: Fiber, count: int, join: obj[] -> Instr) =
    let results = Array.zeroCreate<obj> count
    let mutable remaining = count
    let mutable failure: ExceptionDispatchInfo = null
    member _.Parent = parent
    member _.Results = results
    member _.Join = join

    member _.OnChildSuccess(index: int, value: obj) : bool =
        results[index] <- value
        Interlocked.Decrement (&remaining) = 0

    member _.OnChildFailure(edi: ExceptionDispatchInfo) : bool =
        Interlocked.CompareExchange (&failure, edi, null)
        |> ignore

        Interlocked.Decrement (&remaining) = 0

    member _.Failure = Volatile.Read (&failure)

and [<Sealed; AllowNullLiteral>] internal Fiber
    (id: int, driver: ISessionDriver, initialInstr: Instr, parentFork: ForkState, forkIndex: int, ancestorKeys: NodeKey[], initialBody: ActiveRuleBody)
    =
    let frames = ResizeArray<Frame>(8)
    let activeKeys = ResizeArray<NodeKey>(4)
    let mutable currentInstr: Instr voption = ValueSome initialInstr
    let mutable currentValue: obj = null
    let mutable currentBody: ActiveRuleBody = initialBody
    let mutable waitingFor: WaitTarget = WaitTarget.WaitNone
    let mutable tcs: TaskCompletionSource<obj> = null

    do
        if not (isNull ancestorKeys) then
            for i = 0 to ancestorKeys.Length - 1 do
                activeKeys.Add ancestorKeys[i]

    member _.Id = id
    member _.Driver = driver
    member _.Frames = frames
    member _.ActiveKeys = activeKeys
    member _.ParentFork = parentFork
    member _.ForkIndex = forkIndex

    member _.CurrentInstr
        with get () = currentInstr
        and set v = currentInstr <- v

    member _.CurrentValue
        with get () = currentValue
        and set v = currentValue <- v

    member _.CurrentBody
        with get () = currentBody
        and set v = currentBody <- v

    member _.WaitingFor
        with get () = waitingFor
        and set v = waitingFor <- v

    member _.EnsureTcs() =
        if isNull tcs then
            tcs <- TaskCompletionSource<obj>(TaskCreationOptions.RunContinuationsAsynchronously)

        tcs

    member _.TryTcs = tcs

    member _.ResumeWithValue(v: obj) =
        currentInstr <- ValueNone
        currentValue <- v

    member _.ResumeWithInstr(instr: Instr) =
        currentInstr <- ValueSome instr
        currentValue <- null

    member _.SnapshotActiveKeys(extra: NodeKey voption) =
        let extraLen = if extra.IsSome then 1 else 0
        let arr = Array.zeroCreate<NodeKey>(activeKeys.Count + extraLen)

        for i = 0 to activeKeys.Count - 1 do
            arr[i] <- activeKeys[i]

        match extra with
        | ValueSome k -> arr[activeKeys.Count] <- k
        | ValueNone -> ()

        arr

/// <summary>
/// Owns memoized incremental computation pools backed by <c>Ranvier.MemoTable</c>, durability-tiered input signals,
/// bounded <c>WhileReferenced</c> garbage collection, and a priority-scheduled multi-core worker pool.
/// </summary>
and [<Sealed>] Engine(?options: EngineOptions) as engineSelf =
    static let minimumCollectionWork = 1024L
    let options = defaultArg options EngineOptions.Default

    do
        if
            options.MaxUnreferenced < 1
            || options.MaxEntriesPerNode < 1
            || options.Workers < 1
            || options.StepsPerSlice < 1
        then
            invalidArg "options" "All EngineOptions limits (MaxUnreferenced, MaxEntriesPerNode, Workers, StepsPerSlice) must be positive."

    let gate = obj ()
    let schedGate = obj ()

    let mutable graph =
        new Graph (GraphOptions.Default.WithThreadAffinity ThreadAffinity.Unchecked)

    let rulesByTag = Dictionary<OpTag, IRuleDescriptor>()
    let mutable poolsByRuleId: IRulePool[] = Array.zeroCreate 32
    let mutable runsByRuleId: int[] = Array.zeroCreate 32
    let poolsByTag = Dictionary<OpTag, IRulePool>()
    let inputNodes = Dictionary<Hash, InputNode>(HashComparer.Instance)
    let activeBodies = HashSet<ActiveRuleBody>(HashIdentity.Reference)

    let mutable nurseryHead: NurseryItem = null
    let mutable nurseryTail: NurseryItem = null
    let mutable nurseryCount = 0

    let mutable work = 0L
    let mutable collectionThreshold = minimumCollectionWork
    let mutable markEpoch = 0L
    let mutable clearEpoch = 1L
    let mutable totalRuns = 0
    let mutable totalValidations = 0
    let mutable totalEvictions = 0L
    let mutable totalViolations = 0
    let mutable determinism = DeterminismCheck.Off

    let mutable activeSnapshot: Snapshot = Snapshot.Empty
    let mutable activeStep: RevisionStep = RevisionStep.Empty
    let visitedSteps = Dictionary<int64, RevisionStep>()
    let deltaKeys = Dictionary<Hash, InputKey>(HashComparer.Instance)

    let fgQueue = System.Collections.Generic.Queue<Fiber>()
    let bgQueue = System.Collections.Generic.Queue<Fiber>()
    let mutable activeWorkers = 0
    let mutable nextFiberId = 0

    let workerCallback =
        WaitCallback (fun state -> engineSelf.RunWorkerLoop (state :?> Fiber))

    let unlinkNursery (item: NurseryItem) =
        let p = item.Prev
        let n = item.Next
        if isNull p then nurseryHead <- n else p.Next <- n
        if isNull n then nurseryTail <- p else n.Prev <- p
        item.Prev <- null
        item.Next <- null
        nurseryCount <- nurseryCount - 1

    let insertNurseryFront (item: NurseryItem) =
        item.Prev <- null
        item.Next <- nurseryHead

        if isNull nurseryHead then
            nurseryTail <- item
        else
            nurseryHead.Prev <- item

        nurseryHead <- item
        nurseryCount <- nurseryCount + 1

    let evictInputNode (inp: InputNode) =
        if inp.IsRetained then
            inp.IsRetained <- false
            inputNodes.Remove inp.KeyHash |> ignore

            if not (isNull inp.NurseryLink) then
                unlinkNursery inp.NurseryLink
                inp.NurseryLink <- null

            totalEvictions <- totalEvictions + 1L

    let collectCore () =
        markEpoch <- markEpoch + 1L
        let epoch = markEpoch
        let stack = Stack<Dep>()
        let mutable traversed = 0L

        for kv in poolsByTag do
            traversed <-
                traversed
                + int64 (kv.Value.CollectRoots (epoch, stack))

        for kv in inputNodes do
            if kv.Value.Pins > 0 then
                kv.Value.MarkEpoch <- epoch
                traversed <- traversed + 1L

        let mutable curN = nurseryHead

        while not (isNull curN) do
            if isNull curN.Pool then
                match inputNodes.TryGetValue curN.KeyHash with
                | true, inp ->
                    inp.MarkEpoch <- epoch
                    traversed <- traversed + 1L
                | _ -> ()
            else if curN.Pool.MarkReachable (curN.KeyHash, epoch, stack) then
                traversed <- traversed + 1L

            curN <- curN.Next

        for body in activeBodies do
            body.PushDepsTo stack

        while stack.Count > 0 do
            let dep = stack.Pop ()
            traversed <- traversed + 1L

            if dep.Key.Op.Equals DepIdentity.inputOpTag then
                match inputNodes.TryGetValue dep.Key.Arg with
                | true, inp when inp.MarkEpoch <> epoch -> inp.MarkEpoch <- epoch
                | _ -> ()
            else
                match poolsByTag.TryGetValue dep.Key.Op with
                | true, p ->
                    p.MarkReachable (dep.Key.Arg, epoch, stack)
                    |> ignore
                | _ -> ()

        let poolsSnap = Array.zeroCreate<IRulePool> poolsByTag.Count
        let mutable pi = 0

        for kv in poolsByTag do
            poolsSnap[pi] <- kv.Value
            pi <- pi + 1

        for i = 0 to poolsSnap.Length - 1 do
            if not (isNull poolsSnap[i]) then
                poolsSnap[i].SweepUnmarked epoch |> ignore

        let deadInputs = ResizeArray<InputNode>()

        for kv in inputNodes do
            if kv.Value.MarkEpoch <> epoch && kv.Value.Pins = 0 then
                deadInputs.Add kv.Value

        for i = 0 to deadInputs.Count - 1 do
            evictInputNode deadInputs[i]

        work <- 0L
        collectionThreshold <- max minimumCollectionWork traversed

    let reconcileLocked (target: Snapshot) =
        if
            not (obj.ReferenceEquals (target, activeSnapshot))
            && target.Step.Id <> activeStep.Id
        then
            visitedSteps.Clear ()
            deltaKeys.Clear ()

            let mutable cur = activeStep

            while not (isNull cur) do
                visitedSteps[cur.Id] <- cur
                cur <- cur.Parent

            let mutable tgt = target.Step
            let mutable lca: RevisionStep = null

            while not (isNull tgt) && isNull lca do
                if visitedSteps.ContainsKey tgt.Id then
                    lca <- tgt
                else
                    if not (obj.ReferenceEquals (tgt.ChangedKey, null)) then
                        deltaKeys[tgt.ChangedKey.Hash] <- tgt.ChangedKey

                    tgt <- tgt.Parent

            if
                not (isNull lca)
                && (lca.Id <> 0L
                    || (activeStep.Depth < 64 && target.Step.Depth < 64))
            then
                let mutable a = activeStep

                while not (obj.ReferenceEquals (a, lca))
                      && not (isNull a) do
                    if not (obj.ReferenceEquals (a.ChangedKey, null)) then
                        deltaKeys[a.ChangedKey.Hash] <- a.ChangedKey

                    a <- a.Parent

                if deltaKeys.Count > 0 then
                    graph.Run (fun () ->
                        batch (fun () ->
                            for kv in deltaKeys do
                                match inputNodes.TryGetValue kv.Key with
                                | true, inp -> inp.Apply (target.TryFindRaw kv.Value)
                                | _ -> ()))
            else
                graph.Run (fun () ->
                    batch (fun () ->
                        for kv in inputNodes do
                            kv.Value.Apply (target.TryFindRaw kv.Value.Key)))

            activeSnapshot <- target
            activeStep <- target.Step

    /// <summary>The <see cref="T:Ranvier.Dag.EngineOptions"/> governing this engine.</summary>
    member _.Options = options

    member internal _.Graph = graph
    member internal _.ClearEpoch = clearEpoch

    /// <summary>Gets or sets the runtime determinism verification mode (<see cref="F:Ranvier.Dag.DeterminismCheck.Off"/> by default).</summary>
    member _.DeterminismCheck
        with get () = lock gate (fun () -> determinism)
        and set mode = lock gate (fun () -> determinism <- mode)

    member internal _.IsCheckingDeterminism =
        match determinism with
        | DeterminismCheck.Off -> false
        | _ -> true

    /// <summary>Total rule body executions started across all rules since creation or the last <see cref="M:Ranvier.Dag.Engine.ResetStats"/>.</summary>
    member _.Runs = lock gate (fun () -> totalRuns)

    /// <summary>Total trace validation walks performed since creation or the last <see cref="M:Ranvier.Dag.Engine.ResetStats"/>.</summary>
    member _.Validations = lock gate (fun () -> totalValidations)

    /// <summary>Total node evictions performed across budgeted rules and mark-and-sweep collections.</summary>
    member _.Evictions = lock gate (fun () -> totalEvictions)

    /// <summary>Total determinism discrepancies detected when <see cref="P:Ranvier.Dag.Engine.DeterminismCheck"/> is active.</summary>
    member _.Violations = lock gate (fun () -> totalViolations)

    /// <summary>Total retained nodes across all rules and retained snapshot inputs.</summary>
    member _.NodeCount =
        lock gate (fun () ->
            let mutable sum = inputNodes.Count

            for kv in poolsByTag do
                sum <- sum + kv.Value.NodeCount

            sum)

    /// <summary>Number of unreferenced <c>WhileReferenced</c> and input nodes currently held in the engine nursery.</summary>
    member _.UnreferencedCount = lock gate (fun () -> nurseryCount)

    /// <summary>Number of rules that currently hold at least one retained node on this engine.</summary>
    member _.RetainedRules = lock gate (fun () -> poolsByTag.Count)

    /// <summary>Resets <see cref="P:Ranvier.Dag.Engine.Runs"/>, <see cref="P:Ranvier.Dag.Engine.Validations"/>, <see cref="P:Ranvier.Dag.Engine.Violations"/>, and per-rule <c>RunsOf</c> counters.</summary>
    member _.ResetStats() =
        lock gate (fun () ->
            totalRuns <- 0
            totalValidations <- 0
            totalViolations <- 0
            Array.Clear (runsByRuleId, 0, runsByRuleId.Length)

            for kv in poolsByTag do
                kv.Value.ResetStats ())

    /// <summary>Runs an immediate mark-and-sweep garbage collection over <see cref="F:Ranvier.Dag.Retention.WhileReferenced"/> and input nodes.</summary>
    member _.Collect() =
        lock gate collectCore

    /// <summary>Evicts every retained node across all rules and resets engine pools while allowing active fibers to finish safely.</summary>
    member _.Clear() =
        lock gate (fun () ->
            clearEpoch <- clearEpoch + 1L

            for kv in poolsByTag do
                kv.Value.ClearAll ()

            poolsByTag.Clear ()
            poolsByRuleId <- Array.zeroCreate 32

            for kv in inputNodes do
                kv.Value.IsRetained <- false
                kv.Value.NurseryLink <- null

            inputNodes.Clear ()
            activeBodies.Clear ()
            nurseryHead <- null
            nurseryTail <- null
            nurseryCount <- 0
            work <- 0L
            collectionThreshold <- minimumCollectionWork
            let oldGraph = graph
            graph <- new Graph (GraphOptions.Default.WithThreadAffinity ThreadAffinity.Unchecked)
            activeSnapshot <- Snapshot.Empty
            activeStep <- RevisionStep.Empty
            (oldGraph :> IDisposable).Dispose())

    /// <summary>Creates a lightweight <see cref="T:Ranvier.Dag.Session"/> bound to <paramref name="snapshot"/>.</summary>
    member this.NewSession(snapshot: Snapshot, ?cancellation: CancellationToken, ?priority: Priority) =
        if obj.ReferenceEquals (snapshot, null) then
            nullArg "snapshot"

        Session (this, snapshot, defaultArg cancellation CancellationToken.None, defaultArg priority Priority.Foreground)

    member internal _.NextFiberId() =
        Interlocked.Increment (&nextFiberId)

    member internal _.RecordEviction() =
        totalEvictions <- totalEvictions + 1L

    member internal _.AddWork(delta: int) =
        work <- work + int64 delta

    member internal _.CollectWhenDue() =
        if work >= collectionThreshold then
            collectCore ()

    member internal _.AddNurseryItem(poolOrNull: IRulePool, keyHash: Hash) : NurseryItem =
        let item = NurseryItem (poolOrNull, keyHash)
        insertNurseryFront item

        while nurseryCount > options.MaxUnreferenced
              && not (isNull nurseryTail) do
            let oldest = nurseryTail
            unlinkNursery oldest

            if isNull oldest.Pool then
                match inputNodes.TryGetValue oldest.KeyHash with
                | true, inp -> inp.NurseryLink <- null
                | _ -> ()
            else
                oldest.Pool.LeaveNurseryFlag oldest.KeyHash

        if work >= collectionThreshold then
            collectCore ()

        item

    member internal _.RemoveNurseryItem(item: NurseryItem) =
        unlinkNursery item

    member internal _.TouchNurseryItem(item: NurseryItem) =
        if not (obj.ReferenceEquals (nurseryHead, item)) then
            unlinkNursery item
            insertNurseryFront item

    member internal _.NotifyPoolEmpty(ruleId: int, tag: OpTag) =
        poolsByTag.Remove tag |> ignore

        if ruleId < poolsByRuleId.Length then
            poolsByRuleId[ruleId] <- null

    member internal _.TryFindRuleByTag(tag: OpTag) : IRuleDescriptor voption =
        lock gate (fun () ->
            match rulesByTag.TryGetValue tag with
            | true, r -> ValueSome r
            | _ -> ValueNone)

    member internal this.GetOrCreatePool(rule: IRuleDescriptor) : IRulePool =
        lock gate (fun () ->
            rulesByTag[rule.Tag] <- rule
            let id = rule.RuleId

            if id >= poolsByRuleId.Length then
                let nextLen = max (id + 1) (poolsByRuleId.Length * 2)
                let grown = Array.zeroCreate<IRulePool> nextLen
                Array.Copy (poolsByRuleId, 0, grown, 0, poolsByRuleId.Length)
                poolsByRuleId <- grown

            if id >= runsByRuleId.Length then
                let nextLen = max (id + 1) (runsByRuleId.Length * 2)
                let grownRuns = Array.zeroCreate<int> nextLen
                Array.Copy (runsByRuleId, 0, grownRuns, 0, runsByRuleId.Length)
                runsByRuleId <- grownRuns

            let existing = poolsByRuleId[id]

            if not (isNull existing) then
                existing
            else
                let created = rule.CreatePool (box this)
                poolsByRuleId[id] <- created
                poolsByTag[rule.Tag] <- created
                created)

    member internal _.RecordInputRead(snapshot: Snapshot, inputKey: InputKey, hasParentRule: bool) =
        lock gate (fun () ->
            reconcileLocked snapshot

            match inputNodes.TryGetValue inputKey.Hash with
            | true, existing ->
                if
                    not (isNull existing.NurseryLink)
                    && not (obj.ReferenceEquals (nurseryHead, existing.NurseryLink))
                then
                    unlinkNursery existing.NurseryLink
                    insertNurseryFront existing.NurseryLink
            | _ ->
                let created = InputNode (graph, inputKey)
                created.Apply (snapshot.TryFindRaw inputKey)
                inputNodes[inputKey.Hash] <- created
                work <- work + 1L

                if not hasParentRule then
                    let item = NurseryItem (null, inputKey.Hash)
                    insertNurseryFront item
                    created.NurseryLink <- item

                    while nurseryCount > options.MaxUnreferenced
                          && not (isNull nurseryTail) do
                        let oldest = nurseryTail
                        unlinkNursery oldest

                        if isNull oldest.Pool then
                            match inputNodes.TryGetValue oldest.KeyHash with
                            | true, i -> i.NurseryLink <- null
                            | _ -> ()
                        else
                            oldest.Pool.LeaveNurseryFlag oldest.KeyHash

                if work >= collectionThreshold then
                    collectCore ())

    member internal _.ReplayDepOnGraph(dep: Dep) =
        if dep.Key.Op.Equals DepIdentity.inputOpTag then
            match inputNodes.TryGetValue dep.Key.Arg with
            | true, inp -> inp.ReadTracked ()
            | _ -> ()
        else
            match poolsByTag.TryGetValue dep.Key.Op with
            | true, pool -> pool.ReplayTracked dep.Key.Arg
            | _ -> ()

    member internal _.MarkDepReferenced(key: NodeKey) =
        if key.Op.Equals DepIdentity.inputOpTag then
            match inputNodes.TryGetValue key.Arg with
            | true, inp when not (isNull inp.NurseryLink) ->
                unlinkNursery inp.NurseryLink
                inp.NurseryLink <- null
            | _ -> ()
        else
            match poolsByTag.TryGetValue key.Op with
            | true, pool -> pool.MarkReferenced key.Arg
            | _ -> ()

    member internal _.BeginRuleBody(pool: IRulePool, keyHash: Hash, boxedArg: obj, bodyCtx: ActiveRuleBody) =
        lock gate (fun () ->
            totalRuns <- totalRuns + 1
            let rid = pool.RuleId

            if rid >= runsByRuleId.Length then
                let nextLen = max (rid + 1) (runsByRuleId.Length * 2)
                let grownRuns = Array.zeroCreate<int> nextLen
                Array.Copy (runsByRuleId, 0, grownRuns, 0, runsByRuleId.Length)
                runsByRuleId <- grownRuns

            runsByRuleId[rid] <- runsByRuleId[rid] + 1
            pool.IncrementRuns ()
            pool.PinOrCreate (keyHash, boxedArg)
            activeBodies.Add bodyCtx |> ignore)

    member internal _.BeginDeterminismBody(pool: IRulePool, checkCtx: ActiveRuleBody) =
        lock gate (fun () ->
            totalRuns <- totalRuns + 1
            let rid = pool.RuleId

            if rid >= runsByRuleId.Length then
                let nextLen = max (rid + 1) (runsByRuleId.Length * 2)
                let grownRuns = Array.zeroCreate<int> nextLen
                Array.Copy (runsByRuleId, 0, grownRuns, 0, runsByRuleId.Length)
                runsByRuleId <- grownRuns

            runsByRuleId[rid] <- runsByRuleId[rid] + 1
            pool.IncrementRuns ()
            activeBodies.Add checkCtx |> ignore)

    member internal _.UnregisterActiveBody(bodyCtx: ActiveRuleBody) =
        lock gate (fun () -> activeBodies.Remove bodyCtx |> ignore)

    member internal _.AbortRuleBody(pool: IRulePool, keyHash: Hash, bodyCtx: ActiveRuleBody) =
        lock gate (fun () ->
            activeBodies.Remove bodyCtx |> ignore
            pool.Unpin keyHash)

    member internal _.CommitComputed(pool: IRulePool, keyHash: Hash, boxedArg: obj, entry: TraceEntry, bodyCtx: ActiveRuleBody) =
        lock gate (fun () ->
            reconcileLocked activeSnapshot
            pool.Unpin keyHash
            pool.RememberEntry (keyHash, boxedArg, entry, bodyCtx))

    member internal _.PinResidentEntries(pool: IRulePool, keyHash: Hash) : TraceEntry[] voption =
        lock gate (fun () -> pool.PinIfResident keyHash)

    member internal _.PinResidentByTag(key: NodeKey) : struct (IRulePool * TraceEntry[]) voption =
        lock gate (fun () ->
            match poolsByTag.TryGetValue key.Op with
            | true, pool ->
                match pool.PinIfResident key.Arg with
                | ValueSome entries -> ValueSome (struct (pool, entries))
                | ValueNone -> ValueNone
            | _ -> ValueNone)

    member internal _.TryGetResidentArgAndEntries(rule: IRuleDescriptor, keyHash: Hash) : struct (obj * TraceEntry[]) voption =
        lock gate (fun () ->
            match poolsByTag.TryGetValue rule.Tag with
            | true, pool ->
                match pool.TryGetBoxedArg keyHash with
                | ValueSome argObj ->
                    match pool.PinIfResident keyHash with
                    | ValueSome entries ->
                        pool.Unpin keyHash
                        ValueSome (struct (argObj, entries))
                    | ValueNone -> ValueNone
                | ValueNone -> ValueNone
            | _ -> ValueNone)

    member internal _.UnpinValidated(pool: IRulePool, keyHash: Hash) =
        lock gate (fun () -> pool.Unpin keyHash)

    member internal _.PromoteValidated(pool: IRulePool, keyHash: Hash, entryIdx: int, revisions: InputRevisions, tiers: InputTiers, walked: bool) =
        lock gate (fun () ->
            if walked then
                pool.PromoteEntry (keyHash, entryIdx, revisions, tiers)
            else
                pool.TouchNode keyHash)

    member internal _.TouchIfResident(key: NodeKey) =
        lock gate (fun () ->
            match poolsByTag.TryGetValue key.Op with
            | true, pool -> pool.TouchNode key.Arg
            | _ -> ())

    member internal _.RecordValidationWalk() =
        lock gate (fun () -> totalValidations <- totalValidations + 1)

    member internal _.VerifyDeterminism(key: NodeKey, remembered: TraceEntry, recomputedHash: Hash, recomputedDeps: Dep[]) =
        let toSet (deps: Dep[]) =
            let s = HashSet<string>(StringComparer.Ordinal)

            for i = 0 to deps.Length - 1 do
                s.Add (
                    deps[i].Key.ToString()
                    + "="
                    + deps[i].Observed.Short
                )
                |> ignore

            s

        let remSet = toSet remembered.Deps
        let recSet = toSet recomputedDeps

        if
            not (remembered.Result.Hash.Equals recomputedHash)
            || not (remSet.SetEquals recSet)
        then
            let missing =
                [|
                    for x in remSet do
                        if not (recSet.Contains x) then
                            yield x
                |]

            let extra =
                [|
                    for x in recSet do
                        if not (remSet.Contains x) then
                            yield x
                |]

            Array.sortInPlace missing
            Array.sortInPlace extra

            let report =
                DeterminismReport (key.Op.DisplayName, string key, remembered.Result.Hash, recomputedHash, missing, extra)

            let mode =
                lock gate (fun () ->
                    totalViolations <- totalViolations + 1
                    determinism)

            match mode with
            | DeterminismCheck.Off -> ()
            | DeterminismCheck.Raise -> raise (NondeterministicRule report)
            | DeterminismCheck.Report cb -> cb report

    member internal _.RunsFor(ruleId: int) =
        lock gate (fun () ->
            if ruleId < runsByRuleId.Length then
                runsByRuleId[ruleId]
            else
                0)

    member internal _.RetainedFor(ruleId: int) =
        lock gate (fun () ->
            if
                ruleId < poolsByRuleId.Length
                && not (isNull poolsByRuleId[ruleId])
            then
                poolsByRuleId[ruleId].RetainedNodes
            else
                { Nodes = 0; Weight = 0L })

    member internal _.EdgeCountsFor(ruleId: int) =
        lock gate (fun () ->
            if
                ruleId < poolsByRuleId.Length
                && not (isNull poolsByRuleId[ruleId])
            then
                poolsByRuleId[ruleId].EdgeCounts
            else
                Array.empty)

    member internal _.EvictRule(ruleId: int) =
        lock gate (fun () ->
            if
                ruleId < poolsByRuleId.Length
                && not (isNull poolsByRuleId[ruleId])
            then
                poolsByRuleId[ruleId].EvictAll()

            collectCore ())

    member internal _.ShouldYieldSlice(driver: ISessionDriver) =
        lock schedGate (fun () -> fgQueue.Count > 0 || bgQueue.Count > 0)
        || driver.HasConcurrentClaims

    member private _.DequeueNextFiberLocked() : Fiber =
        if fgQueue.Count > 0 then fgQueue.Dequeue ()
        elif bgQueue.Count > 0 then bgQueue.Dequeue ()
        else null

    member private _.EnqueueLocked(fiber: Fiber) =
        match fiber.Driver.Priority with
        | Priority.Foreground -> fgQueue.Enqueue fiber
        | Priority.Background -> bgQueue.Enqueue fiber

    member internal this.RunWorkerLoop(initial: Fiber) =
        let mutable current = initial

        while not (isNull current) do
            let f = current

            try
                match f.Driver.StepFiberSlice (f, options.StepsPerSlice) with
                | Completed v -> this.CompleteFiber (f, v)
                | Suspended -> ()
                | Yielded -> lock schedGate (fun () -> this.EnqueueLocked f)
            with ex ->
                let edi = ExceptionDispatchInfo.Capture ex
                this.FailFiberCore (f, edi)

            current <-
                lock schedGate (fun () ->
                    let nxt = this.DequeueNextFiberLocked ()

                    if isNull nxt then
                        activeWorkers <- activeWorkers - 1
                        null
                    else
                        nxt)

    member private _.CompleteFiber(f: Fiber, value: obj) =
        if not (isNull f.ParentFork) then
            f.Driver.OnForkChildDone (f, f.ParentFork, value, null)
        else
            let tcs = f.TryTcs

            if not (isNull tcs) then
                tcs.TrySetResult value |> ignore

    member private _.FailFiberCore(f: Fiber, edi: ExceptionDispatchInfo) =
        let unwindEx = f.Driver.UnwindFiber (f, edi)

        if not (isNull f.ParentFork) then
            f.Driver.OnForkChildDone (f, f.ParentFork, null, unwindEx)
        else
            let tcs = f.TryTcs

            if not (isNull tcs) then
                match unwindEx.SourceException with
                | :? OperationCanceledException as oce ->
                    if oce.CancellationToken.CanBeCanceled then
                        tcs.TrySetCanceled oce.CancellationToken |> ignore
                    else
                        tcs.TrySetCanceled () |> ignore
                | ex -> tcs.TrySetException ex |> ignore

    member internal this.FailFiber(f: Fiber, edi: ExceptionDispatchInfo) =
        this.FailFiberCore (f, edi)

    member internal this.EnqueueFiber(fiber: Fiber) =
        let spawn =
            lock schedGate (fun () ->
                if activeWorkers < options.Workers then
                    activeWorkers <- activeWorkers + 1
                    true
                else
                    this.EnqueueLocked fiber
                    false)

        if spawn then
            ThreadPool.UnsafeQueueUserWorkItem (workerCallback, box fiber)
            |> ignore

    member private this.ReleaseInlineWorkerAndDrain() =
        let next =
            lock schedGate (fun () ->
                let nxt = this.DequeueNextFiberLocked ()

                if isNull nxt then
                    activeWorkers <- activeWorkers - 1
                    null
                else
                    nxt)

        if not (isNull next) then
            ThreadPool.UnsafeQueueUserWorkItem (workerCallback, box next)
            |> ignore

    member internal this.RunOrScheduleRoot(fiber: Fiber) : obj voption =
        lock gate (fun () -> reconcileLocked fiber.Driver.Snapshot)

        let mutable spawnFirst: Fiber = null

        let runInline =
            lock schedGate (fun () ->
                if
                    activeWorkers < options.Workers
                    && fgQueue.Count = 0
                    && bgQueue.Count = 0
                then
                    activeWorkers <- activeWorkers + 1
                    true
                else
                    fiber.EnsureTcs () |> ignore
                    this.EnqueueLocked fiber

                    if activeWorkers < options.Workers then
                        activeWorkers <- activeWorkers + 1
                        spawnFirst <- this.DequeueNextFiberLocked ()

                    false)

        if not (isNull spawnFirst) then
            ThreadPool.UnsafeQueueUserWorkItem (workerCallback, box spawnFirst)
            |> ignore

        if not runInline then
            ValueNone
        else
            let mutable syncResult: obj voption = ValueNone

            try
                try
                    let mutable keepInline = true

                    while keepInline do
                        match fiber.Driver.StepFiberSlice (fiber, options.StepsPerSlice) with
                        | Completed v ->
                            syncResult <- ValueSome v
                            keepInline <- false
                        | Yielded ->
                            if not (this.ShouldYieldSlice fiber.Driver) then
                                ()
                            else
                                fiber.EnsureTcs () |> ignore
                                lock schedGate (fun () -> this.EnqueueLocked fiber)
                                keepInline <- false
                        | Suspended ->
                            fiber.EnsureTcs () |> ignore
                            keepInline <- false
                with ex ->
                    let effective = fiber.Driver.UnwindFiber (fiber, ExceptionDispatchInfo.Capture ex)
                    effective.Throw ()
            finally
                this.ReleaseInlineWorkerAndDrain ()

            syncResult

    /// <summary>Disposes all underlying <c>Ranvier.Graph</c> and <c>MemoTable</c> resources.</summary>
    member this.Dispose() =
        this.Clear ()
        (graph :> IDisposable).Dispose()

    interface IDisposable with
        member this.Dispose() =
            this.Dispose ()

    interface IAsyncDisposable with
        member this.DisposeAsync() =
            this.Dispose ()
            ValueTask ()

/// <summary>
/// Evaluates and validates incremental rules against one immutable <see cref="T:Ranvier.Dag.Snapshot"/> on a shared
/// <see cref="T:Ranvier.Dag.Engine"/>.
/// </summary>
and [<Sealed>] Session internal (engine: Engine, snapshot: Snapshot, cancellation: CancellationToken, priority: Priority) =
    let sessionGate = obj ()
    let completed = Dictionary<NodeKey, CompletedClaim>()
    let inFlight = Dictionary<NodeKey, InFlightClaim>()

    let checkSelfStack (fiber: Fiber) (targetKey: NodeKey) =
        for i = 0 to fiber.ActiveKeys.Count - 1 do
            if fiber.ActiveKeys[i].Equals targetKey then
                let path =
                    [
                        for j = i to fiber.ActiveKeys.Count - 1 do
                            yield string fiber.ActiveKeys[j]
                        yield string targetKey
                    ]

                raise (CycleDetected path)

    let waitGraphReaches (waiter: Fiber) (owner: Fiber) =
        let visited = HashSet<int>()
        let stack = Stack<Fiber>()
        stack.Push owner
        let mutable foundCycle = false

        while stack.Count > 0 && not foundCycle do
            let cur = stack.Pop ()

            if cur.Id = waiter.Id then
                foundCycle <- true
            elif visited.Add cur.Id then
                match cur.WaitingFor with
                | WaitNone -> ()
                | WaitClaim nextClaim ->
                    if not (isNull nextClaim.Owner) then
                        stack.Push nextClaim.Owner
                | WaitFork children ->
                    for i = 0 to children.Length - 1 do
                        if not (isNull children[i]) then
                            stack.Push children[i]

        foundCycle

    let checkWaitGraphCycle (waiter: Fiber) (claim: InFlightClaim) =
        let owner = claim.Owner

        let foundCycle =
            owner.Id = waiter.Id
            || match owner.WaitingFor with
               | WaitNone -> false
               | _ -> waitGraphReaches waiter owner

        if foundCycle then
            let path =
                [
                    for i = 0 to waiter.ActiveKeys.Count - 1 do
                        yield string waiter.ActiveKeys[i]
                    yield string claim.Key
                ]

            raise (CycleDetected path)

    /// <summary>The <see cref="T:Ranvier.Dag.Engine"/> this session executes on.</summary>
    member _.Engine = engine

    /// <summary>The immutable <see cref="T:Ranvier.Dag.Snapshot"/> observed by this session.</summary>
    member _.Snapshot = snapshot

    /// <summary>The cancellation token governing demands on this session.</summary>
    member _.Cancellation = cancellation

    /// <summary>The scheduling priority of this session.</summary>
    member _.Priority = priority

    member private _.ReadInputEntry(inputKey: InputKey, activeBody: ActiveRuleBody) : IHashed =
        if cancellation.IsCancellationRequested then
            raise (TaskCanceledException () :> exn)

        match snapshot.TryFindRaw inputKey with
        | ValueNone ->
            raise (
                KeyNotFoundException (
                    "no input named '"
                    + inputKey.Name
                    + "' in this snapshot"
                )
            )
        | ValueSome entry ->
            engine.RecordInputRead (snapshot, inputKey, not (isNull activeBody))

            if not (isNull activeBody) then
                let dep: Dep =
                    {
                        Key = NodeKey (DepIdentity.inputOpTag, inputKey.Hash)
                        Observed = entry.Hash
                    }

                activeBody.Record (dep, inputKey.Tier)

            entry

    member private _.StartComputeBody
        (fiber: Fiber, key: NodeKey, rule: IRuleDescriptor, pool: IRulePool, boxedArg: obj, ownsClaim: bool, currentInstr: byref<Instr voption>)
        =
        let bodyCtx = ActiveRuleBody ()
        engine.BeginRuleBody (pool, key.Arg, boxedArg, bodyCtx)
        let prevBody = fiber.CurrentBody
        fiber.CurrentBody <- bodyCtx
        fiber.ActiveKeys.Add key
        fiber.Frames.Add (FinishCompute (key, rule, pool, boxedArg, bodyCtx, prevBody, ownsClaim))

        try
            currentInstr <- ValueSome (rule.ExecuteBody boxedArg)
        with _ ->
            fiber.Frames.RemoveAt (fiber.Frames.Count - 1)
            fiber.CurrentBody <- prevBody
            fiber.ActiveKeys.RemoveAt (fiber.ActiveKeys.Count - 1)
            engine.AbortRuleBody (pool, key.Arg, bodyCtx)
            reraise ()

    member private _.StartDeterminismCheck
        (
            fiber: Fiber,
            key: NodeKey,
            rule: IRuleDescriptor,
            pool: IRulePool,
            boxedArg: obj,
            remembered: TraceEntry,
            ownsClaim: bool,
            currentInstr: byref<Instr voption>
        ) =
        let checkCtx = ActiveRuleBody ()
        engine.BeginDeterminismBody (pool, checkCtx)
        let prevBody = fiber.CurrentBody
        fiber.CurrentBody <- checkCtx
        fiber.ActiveKeys.Add key
        fiber.Frames.Add (FinishDetCheck (key, rule, remembered, checkCtx, prevBody, ownsClaim))

        try
            currentInstr <- ValueSome (rule.ExecuteBody boxedArg)
        with _ ->
            fiber.Frames.RemoveAt (fiber.Frames.Count - 1)
            fiber.CurrentBody <- prevBody
            fiber.ActiveKeys.RemoveAt (fiber.ActiveKeys.Count - 1)
            engine.UnregisterActiveBody checkCtx
            reraise ()

    member private _.ClaimWantsDetCheck(key: NodeKey) =
        if not engine.IsCheckingDeterminism then
            false
        else
            lock sessionGate (fun () ->
                match inFlight.TryGetValue key with
                | true, c -> c.IsComputing
                | _ -> false)

    member private _.PatchContReaderTiers(fiber: Fiber, key: NodeKey, tiers: InputTiers) =
        if fiber.Frames.Count > 0 then
            match fiber.Frames[fiber.Frames.Count - 1] with
            | ContReader (reader, recDep, k, _) when k.Equals key -> fiber.Frames[fiber.Frames.Count - 1] <- ContReader (reader, recDep, k, tiers)
            | _ -> ()

    member private this.CompleteValidateHit
        (fiber: Fiber, key: NodeKey, pool: IRulePool, entry: TraceEntry, tiers: InputTiers, currentInstr: byref<Instr voption>)
        =
        let mutable runDetCheck = false
        let mutable ruleDesc: IRuleDescriptor = null
        let mutable boxedArg: obj = null
        let toWake = ResizeArray<Fiber>()

        lock sessionGate (fun () ->
            match inFlight.TryGetValue key with
            | true, claim when
                claim.IsComputing
                && engine.IsCheckingDeterminism
                && claim.HasComputeSpec
                ->
                runDetCheck <- true
                ruleDesc <- claim.Rule
                boxedArg <- claim.BoxedArg
            | true, claim ->
                inFlight.Remove key |> ignore
                completed[key] <- CompletedClaim (entry.Result, tiers)

                for i = 0 to claim.Waiters.Count - 1 do
                    let w = claim.Waiters[i].Fiber
                    w.WaitingFor <- WaitNone
                    this.PatchContReaderTiers (w, key, tiers)
                    w.ResumeWithValue (box entry.Result)
                    toWake.Add w
            | _ -> completed[key] <- CompletedClaim (entry.Result, tiers))

        if runDetCheck then
            this.PatchContReaderTiers (fiber, key, tiers)
            this.StartDeterminismCheck (fiber, key, ruleDesc, pool, boxedArg, entry, true, &currentInstr)
        else
            this.PatchContReaderTiers (fiber, key, tiers)

            for i = 0 to toWake.Count - 1 do
                engine.EnqueueFiber toWake[i]

    member private this.CompleteValidateMiss(key: NodeKey) =
        let mutable promoted: Fiber = null
        let mutable promRule: IRuleDescriptor = null
        let mutable promArg: obj = null
        let toWakeNone = ResizeArray<Fiber>()

        lock sessionGate (fun () ->
            match inFlight.TryGetValue key with
            | true, claim ->
                let mutable firstComputeIdx = -1

                for i = 0 to claim.Waiters.Count - 1 do
                    if
                        firstComputeIdx = -1
                        && claim.Waiters[i].WantsCompute
                    then
                        firstComputeIdx <- i

                if firstComputeIdx >= 0 && claim.HasComputeSpec then
                    let chosen = claim.Waiters[firstComputeIdx].Fiber
                    claim.Waiters.RemoveAt firstComputeIdx

                    let mutable wi = claim.Waiters.Count - 1

                    while wi >= 0 do
                        if not claim.Waiters[wi].WantsCompute then
                            let vw = claim.Waiters[wi].Fiber
                            claim.Waiters.RemoveAt wi
                            vw.WaitingFor <- WaitNone
                            vw.ResumeWithValue null
                            toWakeNone.Add vw

                        wi <- wi - 1

                    chosen.WaitingFor <- WaitNone
                    claim.Owner <- chosen
                    claim.IsComputing <- true
                    promoted <- chosen
                    promRule <- claim.Rule
                    promArg <- claim.BoxedArg
                else
                    inFlight.Remove key |> ignore

                    for i = 0 to claim.Waiters.Count - 1 do
                        let w = claim.Waiters[i].Fiber
                        w.WaitingFor <- WaitNone
                        w.ResumeWithValue null
                        toWakeNone.Add w
            | _ -> ())

        if not (isNull promoted) then
            let pool = engine.GetOrCreatePool promRule
            let mutable nextIns = ValueNone
            this.StartComputeBody (promoted, key, promRule, pool, promArg, true, &nextIns)

            match nextIns with
            | ValueSome ins -> promoted.ResumeWithInstr ins
            | ValueNone -> ()

            engine.EnqueueFiber promoted

        for i = 0 to toWakeNone.Count - 1 do
            engine.EnqueueFiber toWakeNone[i]

    member private this.OnValidationExhausted
        (
            fiber: Fiber,
            key: NodeKey,
            pool: IRulePool,
            currentInstr: byref<Instr voption>,
            currentValue: byref<obj>,
            _outcome: byref<StepOutcome voption>
        ) =
        let mutable isComp = false
        let mutable ruleDesc: IRuleDescriptor = null
        let mutable boxedArg: obj = null

        lock sessionGate (fun () ->
            match inFlight.TryGetValue key with
            | true, claim when claim.IsComputing ->
                isComp <- true
                ruleDesc <- claim.Rule
                boxedArg <- claim.BoxedArg
            | _ -> ())

        if isComp then
            this.StartComputeBody (fiber, key, ruleDesc, pool, boxedArg, true, &currentInstr)
        else
            this.CompleteValidateMiss key
            currentInstr <- ValueNone
            currentValue <- null

    member private this.CompleteComputeClaim(key: NodeKey, nr: NodeResult, tiers: InputTiers) =
        let toWake = ResizeArray<Fiber>()

        lock sessionGate (fun () ->
            completed[key] <- CompletedClaim (nr, tiers)

            match inFlight.TryGetValue key with
            | true, claim ->
                inFlight.Remove key |> ignore

                for i = 0 to claim.Waiters.Count - 1 do
                    let w = claim.Waiters[i].Fiber
                    w.WaitingFor <- WaitNone
                    this.PatchContReaderTiers (w, key, tiers)
                    w.ResumeWithValue (box nr)
                    toWake.Add w
            | _ -> ())

        for i = 0 to toWake.Count - 1 do
            engine.EnqueueFiber toWake[i]

    member private _.FailClaim(key: NodeKey, edi: ExceptionDispatchInfo) =
        let toFail = ResizeArray<Fiber>()

        lock sessionGate (fun () ->
            match inFlight.TryGetValue key with
            | true, claim ->
                inFlight.Remove key |> ignore

                for i = 0 to claim.Waiters.Count - 1 do
                    let w = claim.Waiters[i].Fiber
                    w.WaitingFor <- WaitNone
                    toFail.Add w
            | _ -> ())

        for i = 0 to toFail.Count - 1 do
            engine.FailFiber (toFail[i], edi)

    member private this.ResolveValidateChild
        (
            fiber: Fiber,
            childKey: NodeKey,
            wantsCompute: bool,
            currentInstr: byref<Instr voption>,
            currentValue: byref<obj>,
            outcome: byref<StepOutcome voption>
        ) =
        checkSelfStack fiber childKey

        let mutable action = 0
        let mutable cachedClaim: CompletedClaim = null
        let mutable ruleDesc: IRuleDescriptor = null
        let mutable boxedArg: obj = null

        let residentSpec =
            if wantsCompute then
                match engine.TryFindRuleByTag childKey.Op with
                | ValueSome r ->
                    match engine.TryGetResidentArgAndEntries (r, childKey.Arg) with
                    | ValueSome (struct (argObj, _)) -> ValueSome (struct (r, argObj))
                    | ValueNone -> ValueNone
                | ValueNone -> ValueNone
            else
                ValueNone

        lock sessionGate (fun () ->
            match completed.TryGetValue childKey with
            | true, cc ->
                action <- 1
                cachedClaim <- cc
            | _ ->
                match inFlight.TryGetValue childKey with
                | true, existingClaim ->
                    checkWaitGraphCycle fiber existingClaim

                    if wantsCompute && not existingClaim.HasComputeSpec then
                        match residentSpec with
                        | ValueSome (struct (r, argObj)) ->
                            existingClaim.Rule <- r
                            existingClaim.BoxedArg <- argObj
                            existingClaim.HasComputeSpec <- true
                        | ValueNone -> ()

                    fiber.EnsureTcs () |> ignore
                    fiber.WaitingFor <- WaitClaim existingClaim

                    existingClaim.Waiters.Add
                        {
                            Fiber = fiber
                            WantsCompute = wantsCompute
                        }

                    action <- 2
                | _ ->
                    match residentSpec with
                    | ValueSome (struct (r, argObj)) ->
                        ruleDesc <- r
                        boxedArg <- argObj
                        let c = InFlightClaim (childKey, fiber, true)
                        c.Rule <- r
                        c.BoxedArg <- argObj
                        c.HasComputeSpec <- true
                        inFlight[childKey] <- c
                        action <- 3
                    | ValueNone when wantsCompute -> action <- 4
                    | ValueNone ->
                        let c = InFlightClaim (childKey, fiber, false)
                        inFlight[childKey] <- c
                        action <- 5)

        match action with
        | 1 ->
            engine.TouchIfResident childKey
            currentInstr <- ValueNone
            currentValue <- box cachedClaim
        | 2 ->
            currentInstr <- ValueNone
            outcome <- ValueSome Suspended
        | 3 ->
            let pool = engine.GetOrCreatePool ruleDesc

            match engine.PinResidentEntries (pool, childKey.Arg) with
            | ValueSome entries when entries.Length > 0 ->
                fiber.ActiveKeys.Add childKey
                fiber.Frames.Add (ContinueValidate (childKey, pool, entries, 0, 0, InputTiers.None, true))
                currentInstr <- ValueNone
            | ValueSome _ ->
                engine.UnpinValidated (pool, childKey.Arg)
                this.StartComputeBody (fiber, childKey, ruleDesc, pool, boxedArg, true, &currentInstr)
            | ValueNone -> this.StartComputeBody (fiber, childKey, ruleDesc, pool, boxedArg, true, &currentInstr)
        | 4 ->
            currentInstr <- ValueNone
            currentValue <- null
        | _ ->
            match engine.PinResidentByTag childKey with
            | ValueSome (struct (childPool, childEntries)) when childEntries.Length > 0 ->
                fiber.ActiveKeys.Add childKey
                fiber.Frames.Add (ContinueValidate (childKey, childPool, childEntries, 0, 0, InputTiers.None, true))
                currentInstr <- ValueNone
            | ValueSome (struct (childPool, _)) ->
                engine.UnpinValidated (childPool, childKey.Arg)
                this.CompleteValidateMiss childKey
                currentInstr <- ValueNone
                currentValue <- null
            | ValueNone ->
                this.CompleteValidateMiss childKey
                currentInstr <- ValueNone
                currentValue <- null

    member private this.AdvanceDepInEntry
        (
            fiber: Fiber,
            key: NodeKey,
            pool: IRulePool,
            entries: TraceEntry[],
            ei: byref<int>,
            di: byref<int>,
            tiers: byref<InputTiers>,
            ownsClaim: bool,
            stepping: byref<bool>,
            currentInstr: byref<Instr voption>,
            currentValue: byref<obj>,
            outcome: byref<StepOutcome voption>
        ) =
        let entry = entries[ei]

        if di >= entry.Deps.Length then
            stepping <- false

            if fiber.ActiveKeys.Count > 0 then
                fiber.ActiveKeys.RemoveAt (fiber.ActiveKeys.Count - 1)

            engine.PromoteValidated (pool, key.Arg, ei, snapshot.Revisions, tiers, true)
            engine.UnpinValidated (pool, key.Arg)
            currentInstr <- ValueNone
            currentValue <- box entry.Result

            if ownsClaim then
                this.CompleteValidateHit (fiber, key, pool, entry, tiers, &currentInstr)
        else
            let dep = entry.Deps[di]

            if dep.Key.Op.Equals DepIdentity.inputOpTag then
                match snapshot.TryFindByKeyHash dep.Key.Arg with
                | ValueSome (struct (inputKey, hashed)) when hashed.Hash.Equals dep.Observed ->
                    tiers <- tiers ||| inputKey.Tier
                    di <- di + 1
                | _ ->
                    ei <- ei + 1
                    di <- 0
                    tiers <- InputTiers.None
            else
                stepping <- false

                let childWantsCompute =
                    lock sessionGate (fun () ->
                        match inFlight.TryGetValue key with
                        | true, c -> c.IsComputing
                        | _ -> false)

                fiber.Frames.Add (FinishValidate (key, pool, entries, ei, di, tiers, ownsClaim))

                this.ResolveValidateChild (fiber, dep.Key, childWantsCompute, &currentInstr, &currentValue, &outcome)

    member private this.BeginValidateStep
        (
            fiber: Fiber,
            key: NodeKey,
            pool: IRulePool,
            entries: TraceEntry[],
            entryIdx: int,
            depIdx: int,
            accTiers: InputTiers,
            ownsClaim: bool,
            currentInstr: byref<Instr voption>,
            currentValue: byref<obj>,
            outcome: byref<StepOutcome voption>
        ) =
        let mutable ei = entryIdx
        let mutable di = depIdx
        let mutable tiers = accTiers
        let mutable stepping = true

        while stepping do
            if ei >= entries.Length then
                stepping <- false

                if fiber.ActiveKeys.Count > 0 then
                    fiber.ActiveKeys.RemoveAt (fiber.ActiveKeys.Count - 1)

                engine.UnpinValidated (pool, key.Arg)

                if ownsClaim then
                    this.OnValidationExhausted (fiber, key, pool, &currentInstr, &currentValue, &outcome)
                else
                    currentInstr <- ValueNone
                    currentValue <- null
            elif ei = 0 && di = 0 then
                let mutable revHitIdx = -1
                let mutable revHitTiers = InputTiers.None

                if not (ownsClaim && this.ClaimWantsDetCheck key) then
                    let mutable j = 0

                    while j < entries.Length && revHitIdx = -1 do
                        match entries[j].TryMatchRevisions snapshot.Revisions with
                        | ValueSome matchedTiers ->
                            revHitIdx <- j
                            revHitTiers <- matchedTiers
                        | ValueNone -> j <- j + 1

                if revHitIdx >= 0 then
                    stepping <- false
                    let hitEntry = entries[revHitIdx]

                    if fiber.ActiveKeys.Count > 0 then
                        fiber.ActiveKeys.RemoveAt (fiber.ActiveKeys.Count - 1)

                    engine.PromoteValidated (pool, key.Arg, revHitIdx, snapshot.Revisions, revHitTiers, revHitIdx > 0)
                    engine.UnpinValidated (pool, key.Arg)
                    currentInstr <- ValueNone
                    currentValue <- box hitEntry.Result

                    if ownsClaim then
                        this.CompleteValidateHit (fiber, key, pool, hitEntry, revHitTiers, &currentInstr)
                else
                    engine.RecordValidationWalk ()

                    this.AdvanceDepInEntry (fiber, key, pool, entries, &ei, &di, &tiers, ownsClaim, &stepping, &currentInstr, &currentValue, &outcome)
            else
                this.AdvanceDepInEntry (fiber, key, pool, entries, &ei, &di, &tiers, ownsClaim, &stepping, &currentInstr, &currentValue, &outcome)

    member private _.StepValidateFrame
        (
            fiber: Fiber,
            key: NodeKey,
            pool: IRulePool,
            entries: TraceEntry[],
            entryIdx: int,
            depIdx: int,
            accTiers: InputTiers,
            ownsClaim: bool,
            currentInstr: byref<Instr voption>,
            currentValue: byref<obj>
        ) =
        let dep = entries[entryIdx].Deps[depIdx]
        let v = currentValue
        currentValue <- null
        currentInstr <- ValueNone

        match v with
        | null -> fiber.Frames.Add (ContinueValidate (key, pool, entries, entryIdx + 1, 0, InputTiers.None, ownsClaim))
        | :? CompletedClaim as cc ->
            if cc.Result.Hash.Equals dep.Observed then
                fiber.Frames.Add (ContinueValidate (key, pool, entries, entryIdx, depIdx + 1, accTiers ||| cc.Tiers, ownsClaim))
            else
                fiber.Frames.Add (ContinueValidate (key, pool, entries, entryIdx + 1, 0, InputTiers.None, ownsClaim))
        | :? NodeResult as childRes ->
            let childTiers =
                lock sessionGate (fun () ->
                    match completed.TryGetValue dep.Key with
                    | true, cc -> cc.Tiers
                    | _ -> InputTiers.Low ||| InputTiers.High)

            if childRes.Hash.Equals dep.Observed then
                fiber.Frames.Add (ContinueValidate (key, pool, entries, entryIdx, depIdx + 1, accTiers ||| childTiers, ownsClaim))
            else
                fiber.Frames.Add (ContinueValidate (key, pool, entries, entryIdx + 1, 0, InputTiers.None, ownsClaim))
        | _ -> fiber.Frames.Add (ContinueValidate (key, pool, entries, entryIdx + 1, 0, InputTiers.None, ownsClaim))

    member private this.ResolveDemand
        (
            fiber: Fiber,
            key: NodeKey,
            rule: IRuleDescriptor,
            boxedArg: obj,
            reader: NodeResult -> obj,
            currentInstr: byref<Instr voption>,
            currentValue: byref<obj>,
            outcome: byref<StepOutcome voption>
        ) =
        checkSelfStack fiber key

        let mutable action = 0
        let mutable cachedClaim: CompletedClaim = null

        lock sessionGate (fun () ->
            match completed.TryGetValue key with
            | true, cc when not engine.IsCheckingDeterminism ->
                action <- 1
                cachedClaim <- cc
            | _ ->
                match inFlight.TryGetValue key with
                | true, existingClaim ->
                    checkWaitGraphCycle fiber existingClaim

                    if not existingClaim.HasComputeSpec then
                        existingClaim.Rule <- rule
                        existingClaim.BoxedArg <- boxedArg
                        existingClaim.HasComputeSpec <- true

                    fiber.EnsureTcs () |> ignore
                    fiber.WaitingFor <- WaitClaim existingClaim
                    existingClaim.Waiters.Add { Fiber = fiber; WantsCompute = true }
                    action <- 2
                | _ ->
                    let c = InFlightClaim (key, fiber, true)
                    c.Rule <- rule
                    c.BoxedArg <- boxedArg
                    c.HasComputeSpec <- true
                    inFlight[key] <- c
                    action <- 3)

        match action with
        | 1 ->
            engine.TouchIfResident key

            if not (isNull fiber.CurrentBody) then
                fiber.CurrentBody.Record (
                    {
                        Key = key
                        Observed = cachedClaim.Result.Hash
                    },
                    cachedClaim.Tiers
                )

            currentInstr <- ValueNone
            currentValue <- reader cachedClaim.Result
        | 2 ->
            fiber.Frames.Add (ContReader (reader, not (isNull fiber.CurrentBody), key, InputTiers.Low ||| InputTiers.High))
            currentInstr <- ValueNone
            outcome <- ValueSome Suspended
        | _ ->
            fiber.Frames.Add (ContReader (reader, not (isNull fiber.CurrentBody), key, InputTiers.None))
            let pool = engine.GetOrCreatePool rule

            match engine.PinResidentEntries (pool, key.Arg) with
            | ValueSome entries when entries.Length > 0 ->
                fiber.ActiveKeys.Add key
                fiber.Frames.Add (ContinueValidate (key, pool, entries, 0, 0, InputTiers.None, true))
                currentInstr <- ValueNone
            | ValueSome _ ->
                engine.UnpinValidated (pool, key.Arg)
                this.StartComputeBody (fiber, key, rule, pool, boxedArg, true, &currentInstr)
            | ValueNone -> this.StartComputeBody (fiber, key, rule, pool, boxedArg, true, &currentInstr)

    member private this.BeginRootValidate
        (
            fiber: Fiber,
            key: NodeKey,
            rule: IRuleDescriptor,
            currentInstr: byref<Instr voption>,
            currentValue: byref<obj>,
            outcome: byref<StepOutcome voption>
        ) =
        let mutable action = 0
        let mutable cachedRes: NodeResult = null

        lock sessionGate (fun () ->
            match completed.TryGetValue key with
            | true, cc ->
                action <- 1
                cachedRes <- cc.Result
            | _ ->
                match inFlight.TryGetValue key with
                | true, existingClaim ->
                    checkWaitGraphCycle fiber existingClaim
                    fiber.EnsureTcs () |> ignore
                    fiber.WaitingFor <- WaitClaim existingClaim
                    existingClaim.Waiters.Add { Fiber = fiber; WantsCompute = false }
                    action <- 2
                | _ ->
                    let c = InFlightClaim (key, fiber, false)
                    c.Rule <- rule
                    inFlight[key] <- c
                    action <- 3)

        match action with
        | 1 ->
            engine.TouchIfResident key
            currentInstr <- ValueNone
            currentValue <- box cachedRes
        | 2 ->
            currentInstr <- ValueNone
            outcome <- ValueSome Suspended
        | _ ->
            let pool = engine.GetOrCreatePool rule

            match engine.PinResidentEntries (pool, key.Arg) with
            | ValueSome entries when entries.Length > 0 ->
                fiber.ActiveKeys.Add key
                fiber.Frames.Add (ContinueValidate (key, pool, entries, 0, 0, InputTiers.None, true))
                currentInstr <- ValueNone
            | ValueSome _ ->
                engine.UnpinValidated (pool, key.Arg)
                this.CompleteValidateMiss key
                currentInstr <- ValueNone
                currentValue <- null
            | ValueNone ->
                this.CompleteValidateMiss key
                currentInstr <- ValueNone
                currentValue <- null

    member private this.LaunchFork
        (parent: Fiber, branches: Instr[], join: obj[] -> Instr, currentInstr: byref<Instr voption>, outcome: byref<StepOutcome voption>)
        =
        let forkState = ForkState (parent, branches.Length, join)
        let children = Array.zeroCreate<Fiber> branches.Length
        let ancestorKeys = parent.SnapshotActiveKeys ValueNone
        let parentBody = parent.CurrentBody
        parent.EnsureTcs () |> ignore

        lock sessionGate (fun () ->
            for i = 0 to branches.Length - 1 do
                children[i] <- Fiber (engine.NextFiberId (), this :> ISessionDriver, branches[i], forkState, i, ancestorKeys, parentBody)

            parent.WaitingFor <- WaitFork children)

        currentInstr <- ValueNone
        outcome <- ValueSome Suspended

        for i = 0 to children.Length - 1 do
            engine.EnqueueFiber children[i]

    member private _.AwaitExternalTask(fiber: Fiber, taskObj: Task<obj>) =
        let mutable settled = 0

        let finishWithCancel () =
            if Interlocked.CompareExchange (&settled, 1, 0) = 0 then
                let oce = TaskCanceledException () :> exn
                engine.FailFiber (fiber, ExceptionDispatchInfo.Capture oce)

        let finishFromTask (completedTask: Task<obj>) =
            if Interlocked.CompareExchange (&settled, 1, 0) = 0 then
                if
                    cancellation.IsCancellationRequested
                    || completedTask.IsCanceled
                then
                    let tce = TaskCanceledException () :> exn
                    engine.FailFiber (fiber, ExceptionDispatchInfo.Capture tce)
                elif completedTask.IsFaulted then
                    let inner =
                        if
                            not (isNull completedTask.Exception)
                            && completedTask.Exception.InnerExceptions.Count = 1
                        then
                            completedTask.Exception.InnerExceptions[0]
                        else
                            completedTask.Exception :> exn

                    engine.FailFiber (fiber, ExceptionDispatchInfo.Capture inner)
                else
                    fiber.ResumeWithValue completedTask.Result
                    engine.EnqueueFiber fiber

        if cancellation.CanBeCanceled then
            let reg = cancellation.Register (Action finishWithCancel)

            taskObj.ContinueWith (
                (fun (t: Task<obj>) ->
                    reg.Dispose ()
                    finishFromTask t),
                TaskScheduler.Default
            )
            |> ignore
        else
            taskObj.ContinueWith (Action<Task<obj>> finishFromTask, TaskScheduler.Default)
            |> ignore

    interface ISessionDriver with
        member _.Priority = priority
        member _.Snapshot = snapshot
        member _.HasConcurrentClaims = lock sessionGate (fun () -> inFlight.Count > 1)

        member _.OnForkChildDone(child, forkState, resultOrNull, ediOrNull) =
            let parent = forkState.Parent

            let allDone =
                if isNull ediOrNull then
                    forkState.OnChildSuccess (child.ForkIndex, resultOrNull)
                else
                    forkState.OnChildFailure ediOrNull

            if allDone then
                lock sessionGate (fun () -> parent.WaitingFor <- WaitNone)
                let err = forkState.Failure

                if not (isNull err) then
                    engine.FailFiber (parent, err)
                else
                    parent.ResumeWithInstr (forkState.Join forkState.Results)
                    engine.EnqueueFiber parent

        member this.UnwindFiber(fiber, error) =
            let mutable effective = error
            let frames = fiber.Frames
            let activeKeys = fiber.ActiveKeys

            while frames.Count > 0 do
                let top = frames[frames.Count - 1]
                frames.RemoveAt (frames.Count - 1)

                match top with
                | ContFinally compensation ->
                    try
                        compensation ()
                    with ex ->
                        effective <- ExceptionDispatchInfo.Capture ex
                | FinishCompute (key, _rule, pool, _boxedArg, bodyCtx, prevBodyCtx, ownsClaim) ->
                    fiber.CurrentBody <- prevBodyCtx

                    if activeKeys.Count > 0 then
                        activeKeys.RemoveAt (activeKeys.Count - 1)

                    engine.AbortRuleBody (pool, key.Arg, bodyCtx)

                    if ownsClaim then
                        this.FailClaim (key, effective)
                | FinishDetCheck (key, _rule, _rem, checkCtx, prevBodyCtx, ownsClaim) ->
                    fiber.CurrentBody <- prevBodyCtx

                    if activeKeys.Count > 0 then
                        activeKeys.RemoveAt (activeKeys.Count - 1)

                    engine.UnregisterActiveBody checkCtx

                    if ownsClaim then
                        this.FailClaim (key, effective)
                | ContinueValidate (key, pool, _entries, _ei, _di, _tiers, ownsClaim)
                | FinishValidate (key, pool, _entries, _ei, _di, _tiers, ownsClaim) ->
                    if activeKeys.Count > 0 then
                        activeKeys.RemoveAt (activeKeys.Count - 1)

                    engine.UnpinValidated (pool, key.Arg)

                    if ownsClaim then
                        this.FailClaim (key, effective)
                | ContBind _
                | ContReader _ -> ()

            effective

        member this.StepFiberSlice(fiber, maxSteps) =
            let frames = fiber.Frames
            let activeKeys = fiber.ActiveKeys
            let mutable curInstr = fiber.CurrentInstr
            let mutable curVal = fiber.CurrentValue
            let mutable steps = 0
            let mutable outcome: StepOutcome voption = ValueNone

            try
                while outcome.IsNone do
                    if cancellation.IsCancellationRequested then
                        raise (TaskCanceledException () :> exn)

                    match curInstr with
                    | ValueSome instr ->
                        steps <- steps + 1

                        match instr with
                        | Done v ->
                            curInstr <- ValueNone
                            curVal <- v
                        | Delay thunk -> curInstr <- ValueSome (thunk ())
                        | Bind (inner, cont) ->
                            frames.Add (ContBind cont)
                            curInstr <- ValueSome inner
                        | TryFinallyInstr (inner, compensation) ->
                            frames.Add (ContFinally compensation)
                            curInstr <- ValueSome inner
                        | ReadInput (inputKey, reader) ->
                            let entry = this.ReadInputEntry (inputKey, fiber.CurrentBody)
                            curInstr <- ValueNone
                            curVal <- reader entry
                        | Demand (rule, argHash, boxedArg, reader) ->
                            let nodeKey = NodeKey (rule.Tag, argHash)
                            this.ResolveDemand (fiber, nodeKey, rule, boxedArg, reader, &curInstr, &curVal, &outcome)
                        | ValidateRoot (nodeKey, rule) -> this.BeginRootValidate (fiber, nodeKey, rule, &curInstr, &curVal, &outcome)
                        | Fork (branches, join) ->
                            if branches.Length = 0 then
                                curInstr <- ValueSome (join Array.empty)
                            else
                                this.LaunchFork (fiber, branches, join, &curInstr, &outcome)
                        | Await startTask ->
                            let taskObj = startTask cancellation

                            if taskObj.IsCompletedSuccessfully then
                                curInstr <- ValueNone
                                curVal <- taskObj.Result
                            elif taskObj.IsCanceled then
                                raise (TaskCanceledException () :> exn)
                            elif taskObj.IsFaulted then
                                curInstr <- ValueNone
                                curVal <- taskObj.GetAwaiter().GetResult()
                            else
                                fiber.EnsureTcs () |> ignore
                                curInstr <- ValueNone
                                outcome <- ValueSome Suspended
                                this.AwaitExternalTask (fiber, taskObj)
                    | ValueNone ->
                        if frames.Count = 0 then
                            outcome <- ValueSome (Completed curVal)
                        else
                            steps <- steps + 1
                            let top = frames[frames.Count - 1]
                            frames.RemoveAt (frames.Count - 1)

                            match top with
                            | ContBind cont ->
                                let v = curVal
                                curVal <- null
                                curInstr <- ValueSome (cont v)
                            | ContFinally compensation -> compensation ()
                            | ContReader (reader, recordDep, depKey, depTiers) ->
                                let nr = curVal :?> NodeResult

                                if recordDep && not (isNull fiber.CurrentBody) then
                                    fiber.CurrentBody.Record ({ Key = depKey; Observed = nr.Hash }, depTiers)

                                curVal <- reader nr
                            | FinishCompute (key, rule, pool, boxedArg, bodyCtx, prevBodyCtx, ownsClaim) ->
                                fiber.CurrentBody <- prevBodyCtx

                                if activeKeys.Count > 0 then
                                    activeKeys.RemoveAt (activeKeys.Count - 1)

                                let deps = bodyCtx.ToArray ()
                                let resultHash = rule.ComputeHash (key.Arg, deps, curVal)
                                let weight = rule.EstimateWeight curVal
                                let nr = NodeResult (resultHash, curVal)
                                let entry = TraceEntry (deps, nr, weight, snapshot.Revisions, bodyCtx.Tiers)
                                engine.CommitComputed (pool, key.Arg, boxedArg, entry, bodyCtx)
                                this.PatchContReaderTiers (fiber, key, bodyCtx.Tiers)
                                curVal <- box nr

                                if ownsClaim then
                                    this.CompleteComputeClaim (key, nr, bodyCtx.Tiers)
                            | FinishDetCheck (key, rule, remembered, checkCtx, prevBodyCtx, ownsClaim) ->
                                fiber.CurrentBody <- prevBodyCtx

                                if activeKeys.Count > 0 then
                                    activeKeys.RemoveAt (activeKeys.Count - 1)

                                engine.UnregisterActiveBody checkCtx
                                let recomputedDeps = checkCtx.ToArray ()
                                let recomputedHash = rule.ComputeHash (key.Arg, recomputedDeps, curVal)
                                engine.VerifyDeterminism (key, remembered, recomputedHash, recomputedDeps)
                                this.PatchContReaderTiers (fiber, key, remembered.Tiers)
                                curVal <- box remembered.Result

                                if ownsClaim then
                                    this.CompleteComputeClaim (key, remembered.Result, remembered.Tiers)
                            | ContinueValidate (key, pool, entries, entryIdx, depIdx, accTiers, ownsClaim) ->
                                this.BeginValidateStep (
                                    fiber,
                                    key,
                                    pool,
                                    entries,
                                    entryIdx,
                                    depIdx,
                                    accTiers,
                                    ownsClaim,
                                    &curInstr,
                                    &curVal,
                                    &outcome
                                )
                            | FinishValidate (key, pool, entries, entryIdx, depIdx, accTiers, ownsClaim) ->
                                this.StepValidateFrame (fiber, key, pool, entries, entryIdx, depIdx, accTiers, ownsClaim, &curInstr, &curVal)

                    if
                        outcome.IsNone
                        && steps >= maxSteps
                        && engine.ShouldYieldSlice (this :> ISessionDriver)
                    then
                        outcome <- ValueSome Yielded
            finally
                // Only write back if not concurrently overwritten by ResumeWithValue/ResumeWithInstr while Suspended
                match outcome with
                | ValueSome Suspended -> ()
                | _ ->
                    fiber.CurrentInstr <- curInstr
                    fiber.CurrentValue <- curVal

            outcome.Value

    member internal this.ExecuteRootTask<'T>(instr: Instr) : Task<'T> =
        let fiber =
            Fiber (engine.NextFiberId (), this :> ISessionDriver, instr, null, -1, null, null)

        match engine.RunOrScheduleRoot fiber with
        | ValueSome boxedResult -> Task.FromResult (unbox<'T> boxedResult)
        | ValueNone ->
            let tcs = fiber.EnsureTcs ()

            task {
                let! boxed = tcs.Task
                return unbox<'T> boxed
            }

    member internal this.ExecuteRootSync<'T>(instr: Instr) : 'T =
        let fiber =
            Fiber (engine.NextFiberId (), this :> ISessionDriver, instr, null, -1, null, null)

        match engine.RunOrScheduleRoot fiber with
        | ValueSome boxedResult -> unbox<'T> boxedResult
        | ValueNone ->
            let tcs = fiber.EnsureTcs ()
            unbox<'T>(tcs.Task.GetAwaiter().GetResult())

    member internal this.ValidateRootTask<'A, 'B>
        (rule: IRuleDescriptor, argHash: Hash, readRef: NodeKey -> NodeResult -> NodeRef<'B>)
        : Task<NodeRef<'B> option> =
        let key = NodeKey (rule.Tag, argHash)

        let fiber =
            Fiber (engine.NextFiberId (), this :> ISessionDriver, ValidateRoot (key, rule), null, -1, null, null)

        match engine.RunOrScheduleRoot fiber with
        | ValueSome boxedOpt ->
            match boxedOpt with
            | null -> Task.FromResult None
            | :? CompletedClaim as cc -> Task.FromResult (Some (readRef key cc.Result))
            | :? NodeResult as nr -> Task.FromResult (Some (readRef key nr))
            | _ -> Task.FromResult None
        | ValueNone ->
            let tcs = fiber.EnsureTcs ()

            task {
                let! boxedOpt = tcs.Task

                return
                    match boxedOpt with
                    | null -> None
                    | :? CompletedClaim as cc -> Some (readRef key cc.Result)
                    | :? NodeResult as nr -> Some (readRef key nr)
                    | _ -> None
            }

    member internal this.ValidateRootSync<'A, 'B>
        (rule: IRuleDescriptor, argHash: Hash, readRef: NodeKey -> NodeResult -> NodeRef<'B>)
        : NodeRef<'B> option =
        let key = NodeKey (rule.Tag, argHash)

        let fiber =
            Fiber (engine.NextFiberId (), this :> ISessionDriver, ValidateRoot (key, rule), null, -1, null, null)

        let boxedOpt =
            match engine.RunOrScheduleRoot fiber with
            | ValueSome b -> b
            | ValueNone -> (fiber.EnsureTcs ()).Task.GetAwaiter().GetResult()

        match boxedOpt with
        | null -> None
        | :? CompletedClaim as cc -> Some (readRef key cc.Result)
        | :? NodeResult as nr -> Some (readRef key nr)
        | _ -> None

and [<Sealed; AllowNullLiteral>] internal SlotMeta<'A, 'B>(graph: Graph, argBox: ArgBox<'A>) =
    let pulse = graph.Run (fun () -> createSignal 0)
    member _.ArgBox = argBox
    member _.Pulse = pulse
    member val Entries: TraceEntry[] = Array.empty with get, set
    member val Weight = 0L with get, set
    member val IsResident = false with get, set
    member val NurseryLink: NurseryItem = null with get, set
    member val MarkEpoch = 0L with get, set
    member val Pins = 0 with get, set
    member val PoolEpoch = 0L with get, set
    member val Prev: SlotMeta<'A, 'B> = null with get, set
    member val Next: SlotMeta<'A, 'B> = null with get, set

    member _.BumpPulse() =
        pulse.Value <- pulse.Value + 1

and [<Sealed>] internal RulePool<'A, 'B>
    (engine: Engine, ruleId: int, tag: OpTag, retention: Retention, estimate: 'B -> int64, mode: HashMode<'B>, body: 'A -> Computed<'B>) as self =

    let metas = Dictionary<Hash, SlotMeta<'A, 'B>>(HashComparer.Instance)
    let mutable head: SlotMeta<'A, 'B> = null
    let mutable tail: SlotMeta<'A, 'B> = null
    let mutable nodeCount = 0
    let mutable totalWeight = 0L
    let mutable runs = 0
    let mutable poolEpoch = engine.ClearEpoch

    let isBudgeted =
        match retention with
        | Retention.Count _
        | Retention.Weight _ -> true
        | Retention.WhileReferenced -> false

    let mutable pendingCommit: struct (SlotMeta<'A, 'B> * TraceEntry * SlotSummary) voption =
        ValueNone

    let computeSlot (argBox: ArgBox<'A>) : SlotSummary =
        match pendingCommit with
        | ValueSome (struct (m, primary, summary)) when m.ArgBox.Hash.Equals argBox.Hash ->
            pendingCommit <- ValueNone
            m.Pulse.Value |> ignore

            for i = 0 to primary.Deps.Length - 1 do
                engine.ReplayDepOnGraph primary.Deps[i]

            summary
        | _ ->
            match metas.TryGetValue argBox.Hash with
            | true, m when m.Entries.Length > 0 ->
                m.Pulse.Value |> ignore
                let primary = m.Entries[0]

                for i = 0 to primary.Deps.Length - 1 do
                    engine.ReplayDepOnGraph primary.Deps[i]

                {
                    PrimaryHash = primary.Result.Hash
                    TotalWeight = max 1L m.Weight
                }
            | _ ->
                {
                    PrimaryHash = Hash.zero
                    TotalWeight = 1L
                }

    let mutable poolGraph = engine.Graph

    let mutable table: MemoTable<ArgBox<'A>, SlotSummary> =
        poolGraph.Run (fun () ->
            match retention with
            | Retention.Count count ->
                MemoTable.CreateByStamp (
                    count,
                    (fun (p: SlotSummary) -> p.PrimaryHash),
                    computeSlot,
                    stampComparer = HashComparer.Instance,
                    keyComparer = ArgBoxComparer<'A>.Instance,
                    maxDormantNodes = min count 64,
                    graph = poolGraph
                )
            | Retention.Weight budget ->
                MemoTable.CreateByStampWeighted (
                    budget,
                    (fun (p: SlotSummary) -> p.TotalWeight),
                    (fun (p: SlotSummary) -> p.PrimaryHash),
                    computeSlot,
                    stampComparer = HashComparer.Instance,
                    keyComparer = ArgBoxComparer<'A>.Instance,
                    maxDormantNodes = 64,
                    graph = poolGraph
                )
            | Retention.WhileReferenced ->
                MemoTable.CreateByStamp (
                    Int32.MaxValue,
                    (fun (p: SlotSummary) -> p.PrimaryHash),
                    computeSlot,
                    stampComparer = HashComparer.Instance,
                    keyComparer = ArgBoxComparer<'A>.Instance,
                    maxDormantNodes = 64,
                    graph = poolGraph
                ))

    let unlinkList (m: SlotMeta<'A, 'B>) =
        let p = m.Prev
        let n = m.Next
        if isNull p then head <- n else p.Next <- n
        if isNull n then tail <- p else n.Prev <- p
        m.Prev <- null
        m.Next <- null

    let insertFront (m: SlotMeta<'A, 'B>) =
        m.Prev <- null
        m.Next <- head
        if isNull head then tail <- m else head.Prev <- m
        head <- m

    let moveToFront (m: SlotMeta<'A, 'B>) =
        if
            m.IsResident
            && not (obj.ReferenceEquals (head, m))
        then
            unlinkList m
            insertFront m

    let evictMeta (m: SlotMeta<'A, 'B>) =
        if m.IsResident then
            m.IsResident <- false
            metas.Remove m.ArgBox.Hash |> ignore
            unlinkList m
            nodeCount <- nodeCount - 1
            totalWeight <- totalWeight - m.Weight
            m.Weight <- 0L

            if not (isNull m.NurseryLink) then
                engine.RemoveNurseryItem m.NurseryLink
                m.NurseryLink <- null

            let oldEntries = m.Entries
            m.Entries <- Array.empty

            if not (obj.ReferenceEquals (box table, null)) then
                poolGraph.Run (fun () -> table.Evict m.ArgBox |> ignore)

            engine.RecordEviction ()

            for i = 0 to oldEntries.Length - 1 do
                engine.AddWork oldEntries[i].Deps.Length

            if nodeCount = 0 then
                engine.NotifyPoolEmpty (ruleId, tag)

    let touchMeta (m: SlotMeta<'A, 'B>) =
        if m.IsResident then
            if isBudgeted then
                moveToFront m

                if
                    m.Entries.Length > 0
                    && not (obj.ReferenceEquals (box table, null))
                then
                    poolGraph.Run (fun () -> untrack (fun () -> table.Get m.ArgBox |> ignore))
            elif not (isNull m.NurseryLink) then
                engine.TouchNurseryItem m.NurseryLink

    let weightWithin (budget: int64) (entries: TraceEntry[]) : int64 voption =
        if entries.Length = 0 then
            ValueSome 1L
        else
            let mutable total = ValueSome 0L

            for i = 0 to entries.Length - 1 do
                let ew = entries[i].Weight

                match total with
                | ValueSome sum when ew <= budget - sum -> total <- ValueSome (sum + ew)
                | _ -> total <- ValueNone

            total

    let admitResident (m: SlotMeta<'A, 'B>) =
        if not m.IsResident then
            m.IsResident <- true
            m.PoolEpoch <- poolEpoch
            insertFront m
            nodeCount <- nodeCount + 1

            match retention with
            | Retention.Count limit ->
                while m.IsResident
                      && nodeCount > limit
                      && not (isNull tail) do
                    evictMeta tail
            | Retention.Weight budget ->
                match weightWithin budget m.Entries with
                | ValueSome w ->
                    while m.IsResident
                          && totalWeight > budget - w
                          && not (isNull tail) do
                        evictMeta tail

                    if m.IsResident then
                        m.Weight <- w
                        totalWeight <- totalWeight + w
                | ValueNone -> evictMeta m
            | Retention.WhileReferenced ->
                engine.AddWork 1
                m.NurseryLink <- engine.AddNurseryItem (self :> IRulePool, m.ArgBox.Hash)

    do ignore (mode, body, estimate)

    interface IRulePool with
        member _.RuleId = ruleId
        member _.Tag = tag
        member _.Retention = retention
        member _.IsBudgeted = isBudgeted
        member _.Runs = runs

        member _.IncrementRuns() =
            runs <- runs + 1

        member _.ResetStats() = runs <- 0
        member _.NodeCount = nodeCount

        member _.RetainedNodes =
            {
                Nodes = nodeCount
                Weight = totalWeight
            }

        member _.EdgeCounts =
            if nodeCount = 0 then
                Array.empty
            else
                let acc = ResizeArray<obj * int>(nodeCount)
                let mutable cur = head

                while not (isNull cur) do
                    if cur.Entries.Length > 0 then
                        acc.Add (box cur.ArgBox.Value, cur.Entries[0].Deps.Length)

                    cur <- cur.Next

                acc.ToArray ()

        member _.EvictAll() =
            while not (isNull head) do
                evictMeta head

        member _.ClearAll() =
            poolEpoch <- engine.ClearEpoch
            let mutable cur = head

            while not (isNull cur) do
                let nxt = cur.Next
                cur.IsResident <- false
                cur.Prev <- null
                cur.Next <- null
                cur.NurseryLink <- null
                cur.Weight <- 0L
                cur.Entries <- Array.empty
                cur <- nxt

            head <- null
            tail <- null
            metas.Clear ()
            nodeCount <- 0
            totalWeight <- 0L
            pendingCommit <- ValueNone

            if not (obj.ReferenceEquals (box table, null)) then
                let oldTable = table
                let oldGraph = poolGraph
                table <- Unchecked.defaultof<_>
                poolGraph <- Unchecked.defaultof<_>
                oldGraph.Run (fun () -> (oldTable :> IDisposable).Dispose())

        member _.LeaveNurseryFlag(keyHash: Hash) =
            match metas.TryGetValue keyHash with
            | true, m -> m.NurseryLink <- null
            | _ -> ()

        member _.MarkReferenced(keyHash: Hash) =
            match metas.TryGetValue keyHash with
            | true, m when m.IsResident && not (isNull m.NurseryLink) ->
                engine.RemoveNurseryItem m.NurseryLink
                m.NurseryLink <- null
            | _ -> ()

        member _.PinOrCreate(keyHash: Hash, boxedArg: obj) =
            match metas.TryGetValue keyHash with
            | true, m when m.IsResident ->
                touchMeta m
                m.Pins <- m.Pins + 1
            | _ ->
                let argBox =
                    {
                        Hash = keyHash
                        Value = unbox<'A> boxedArg
                    }

                let m = SlotMeta<'A, 'B>(poolGraph, argBox)
                m.Pins <- 1
                metas[keyHash] <- m
                admitResident m
                engine.CollectWhenDue ()

        member _.PinIfResident(keyHash: Hash) =
            match metas.TryGetValue keyHash with
            | true, m when m.IsResident ->
                touchMeta m
                m.Pins <- m.Pins + 1
                ValueSome m.Entries
            | _ -> ValueNone

        member _.TryGetBoxedArg(keyHash: Hash) =
            match metas.TryGetValue keyHash with
            | true, m when m.IsResident -> ValueSome (box m.ArgBox.Value)
            | _ -> ValueNone

        member _.Unpin(keyHash: Hash) =
            match metas.TryGetValue keyHash with
            | true, m ->
                if m.Pins > 0 then
                    m.Pins <- m.Pins - 1
            | _ -> ()

        member _.TouchNode(keyHash: Hash) =
            match metas.TryGetValue keyHash with
            | true, m when m.IsResident -> touchMeta m
            | _ -> ()

        member _.PromoteEntry(keyHash: Hash, index: int, revisions: InputRevisions, tiers: InputTiers) =
            match metas.TryGetValue keyHash with
            | true, m when m.IsResident && index < m.Entries.Length ->
                let chosen = m.Entries[index]
                chosen.MarkVerified (revisions, tiers)

                if index > 0 then
                    let next = Array.copy m.Entries
                    Array.Copy (next, 0, next, 1, index)
                    next[0] <- chosen
                    m.Entries <- next

                    if isBudgeted then
                        moveToFront m
                    elif not (isNull m.NurseryLink) then
                        engine.TouchNurseryItem m.NurseryLink

                    let summary =
                        {
                            PrimaryHash = chosen.Result.Hash
                            TotalWeight = max 1L m.Weight
                        }

                    pendingCommit <- ValueSome (struct (m, chosen, summary))

                    if not (obj.ReferenceEquals (box table, null)) then
                        poolGraph.Run (fun () ->
                            batch (fun () -> m.BumpPulse ())

                            untrack (fun () ->
                                table.Get m.ArgBox |> ignore
                                pendingCommit <- ValueNone))
                    else
                        pendingCommit <- ValueNone
                else
                    touchMeta m
            | _ -> ()

        member _.RememberEntry(keyHash: Hash, _boxedArg: obj, entry: TraceEntry, bodyCtx: ActiveRuleBody) =
            engine.UnregisterActiveBody bodyCtx

            match metas.TryGetValue keyHash with
            | true, m when m.IsResident && m.PoolEpoch = poolEpoch ->
                let old = m.Entries
                let keep = min old.Length (engine.Options.MaxEntriesPerNode - 1)
                let next = Array.zeroCreate<TraceEntry>(keep + 1)
                next[0] <- entry

                if keep > 0 then
                    Array.blit old 0 next 1 keep

                m.Entries <- next

                for i = 0 to entry.Deps.Length - 1 do
                    engine.MarkDepReferenced entry.Deps[i].Key

                for i = keep to old.Length - 1 do
                    engine.AddWork old[i].Deps.Length

                let mutable keepResident = true
                let mutable computedWeight = 1L

                match retention with
                | Retention.Weight budget ->
                    totalWeight <- totalWeight - m.Weight
                    m.Weight <- 0L

                    match weightWithin budget next with
                    | ValueSome w ->
                        while m.IsResident
                              && totalWeight > budget - w
                              && not (isNull tail) do
                            evictMeta tail

                        if m.IsResident then
                            m.Weight <- w
                            totalWeight <- totalWeight + w
                            computedWeight <- w
                        else
                            keepResident <- false
                    | ValueNone ->
                        evictMeta m
                        keepResident <- false
                | Retention.Count _ ->
                    moveToFront m
                    computedWeight <- 1L
                | Retention.WhileReferenced -> computedWeight <- 1L

                if
                    keepResident
                    && m.IsResident
                    && not (obj.ReferenceEquals (box table, null))
                then
                    let summary =
                        {
                            PrimaryHash = entry.Result.Hash
                            TotalWeight = computedWeight
                        }

                    pendingCommit <- ValueSome (struct (m, entry, summary))

                    poolGraph.Run (fun () ->
                        batch (fun () -> m.BumpPulse ())

                        untrack (fun () ->
                            table.Get m.ArgBox |> ignore
                            pendingCommit <- ValueNone))

                engine.CollectWhenDue ()
            | _ -> ()

        member _.ReplayTracked(keyHash: Hash) =
            match metas.TryGetValue keyHash with
            | true, m when
                m.IsResident
                && m.Entries.Length > 0
                && not (obj.ReferenceEquals (box table, null))
                ->
                table.Get m.ArgBox |> ignore
            | _ -> ()

        member _.CollectRoots(epoch: int64, stack: Stack<Dep>) =
            let mutable pushed = 0
            let mutable cur = head

            while not (isNull cur) do
                if isBudgeted || cur.Pins > 0 then
                    if not isBudgeted then
                        cur.MarkEpoch <- epoch

                    pushed <- pushed + 1
                    let entries = cur.Entries

                    for i = 0 to entries.Length - 1 do
                        let deps = entries[i].Deps

                        for j = 0 to deps.Length - 1 do
                            stack.Push deps[j]

                cur <- cur.Next

            pushed

        member _.MarkReachable(keyHash: Hash, epoch: int64, stack: Stack<Dep>) =
            if isBudgeted then
                false
            else
                match metas.TryGetValue keyHash with
                | true, m when m.IsResident && m.MarkEpoch <> epoch ->
                    m.MarkEpoch <- epoch
                    let entries = m.Entries

                    for i = 0 to entries.Length - 1 do
                        let deps = entries[i].Deps

                        for j = 0 to deps.Length - 1 do
                            stack.Push deps[j]

                    true
                | _ -> false

        member _.SweepUnmarked(epoch: int64) =
            if isBudgeted then
                0
            else
                let victims = ResizeArray<SlotMeta<'A, 'B>>()
                let mutable cur = head

                while not (isNull cur) do
                    if cur.MarkEpoch <> epoch && cur.Pins = 0 then
                        victims.Add cur

                    cur <- cur.Next

                for i = 0 to victims.Count - 1 do
                    evictMeta victims[i]

                victims.Count
