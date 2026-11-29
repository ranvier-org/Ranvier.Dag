namespace Ranvier.Dag

open System
open System.Threading
open System.Threading.Tasks

[<AutoOpen>]
module internal ApiShared =
    let mutable nextRuleId = -1
    let doneUnit = Done (box ())
    let readRawValue: NodeResult -> obj = fun nr -> nr.Value

/// <summary>
/// A named, hash-moded incremental computation rule from <typeparamref name="A"/> to <typeparamref name="B"/> with an
/// independent per-rule <see cref="T:Ranvier.Dag.Retention"/> budget and a captured <see cref="T:Ranvier.Dag.IHasher`1"/>
/// argument policy.
/// </summary>
/// <remarks>
/// Define each rule once per process as a non-generic module-level value. Every rule definition allocates a fresh
/// <see cref="T:Ranvier.Dag.OpTag"/>, so duplicate definitions of the same computation do not share memoized nodes.
/// </remarks>
[<Sealed>]
type Rule<'A, 'B>
    internal
    (ruleId: int, tag: OpTag, retention: Retention, argHasher: IHasher<'A>, estimate: 'B -> int64, body: 'A -> Computed<'B>, mode: HashMode<'B>) =

    do
        if obj.ReferenceEquals (argHasher, null) then
            nullArg "argHasher"

        match retention with
        | Retention.Count count when count < 1 ->
            invalidArg
                "retention"
                ("The node count of rule '"
                 + tag.DisplayName
                 + "' must be positive.")
        | Retention.Weight budget when budget < 1L ->
            invalidArg
                "retention"
                ("The weight budget of rule '"
                 + tag.DisplayName
                 + "' must be positive.")
        | Retention.Count _
        | Retention.Weight _
        | Retention.WhileReferenced -> ()

    let readRef (key: NodeKey) (nr: NodeResult) : NodeRef<'B> =
        NodeRef<'B>({ Key = key; Observed = nr.Hash }, unbox<'B> nr.Value)

    /// <summary>The unique operation tag of this rule.</summary>
    member _.Tag = tag

    /// <summary>The human-readable display name of this rule.</summary>
    member _.Name = tag.DisplayName

    /// <summary>The retention policy governing this rule's memoized nodes.</summary>
    member _.Retention = retention

    /// <summary>The argument hashing policy captured by this rule.</summary>
    member _.ArgumentHasher = argHasher

    member internal _.RuleId = ruleId

    member internal _.HashArgument(arg: 'A) : Hash =
        argHasher.Hash arg

    member internal _.ReadRef(key: NodeKey) : NodeResult -> NodeRef<'B> =
        readRef key

    member internal _.ReadRefBoxed(key: NodeKey) : NodeResult -> obj =
        fun nr -> box (NodeRef<'B>({ Key = key; Observed = nr.Hash }, unbox<'B> nr.Value))

    interface IRuleDescriptor with
        member _.RuleId = ruleId
        member _.Tag = tag
        member _.Retention = retention

        member _.CreatePool(engineObj: obj) =
            RulePool<'A, 'B>(engineObj :?> Engine, ruleId, tag, retention, estimate, mode, body) :> IRulePool

        member _.ExecuteBody(boxedArg: obj) =
            (body (unbox<'A> boxedArg)).Code

        member _.ComputeHash(argHash: Hash, deps: Dep[], boxedValue: obj) =
            match mode with
            | HashMode.Firewall resultHasher -> resultHasher.Hash (unbox<'B> boxedValue)
            | HashMode.Derived -> DepIdentity.computeDerivedHash tag argHash deps

        member _.EstimateWeight(boxedValue: obj) =
            match retention with
            | Retention.Weight _ -> max 1L (estimate (unbox<'B> boxedValue))
            | _ -> 1L

/// <summary>
/// Constructors for defining derived, weighted, recursive, and content-firewall <see cref="T:Ranvier.Dag.Rule`2"/> values
/// with explicit <see cref="T:Ranvier.Dag.IHasher`1"/> policies.
/// </summary>
[<RequireQualifiedAccess>]
module Rule =
    let private unitWeight (_: 'B) = 1L

    let private allocRuleId () =
        Interlocked.Increment (&nextRuleId)

    /// <summary>
    /// Defines a derived rule whose argument is hashed with <paramref name="argHasher"/>.
    /// Result digests combine the rule tag, argument digest, and sorted dependency edge digests.
    /// Under <see cref="F:Ranvier.Dag.Retention.Weight"/>, each remembered entry weighs <c>1L</c>.
    /// </summary>
    let derived (name: string) (retention: Retention) (argHasher: IHasher<'A>) (body: 'A -> Computed<'B>) : Rule<'A, 'B> =
        Rule<'A, 'B>(allocRuleId (), Op.define name, retention, argHasher, unitWeight, body, HashMode.Derived)

    /// <summary>
    /// Defines a weight-budgeted derived rule whose argument is hashed with <paramref name="argHasher"/>.
    /// Each remembered entry weighs <c>max 1L (estimate result)</c>.
    /// </summary>
    let derivedWeighted (name: string) (budget: int64) (argHasher: IHasher<'A>) (estimate: 'B -> int64) (body: 'A -> Computed<'B>) : Rule<'A, 'B> =
        Rule<'A, 'B>(allocRuleId (), Op.define name, Retention.Weight budget, argHasher, estimate, body, HashMode.Derived)

    /// <summary>
    /// Defines a self-referencing derived rule whose argument is hashed with <paramref name="argHasher"/>.
    /// </summary>
    let derivedRec (name: string) (retention: Retention) (argHasher: IHasher<'A>) (body: Rule<'A, 'B> -> 'A -> Computed<'B>) : Rule<'A, 'B> =
        let rec compute argument =
            body rule argument

        and rule: Rule<'A, 'B> = derived name retention argHasher compute
        rule

    /// <summary>
    /// Defines a content-firewall rule whose argument is hashed with <paramref name="argHasher"/> and whose output payload
    /// is hashed with <paramref name="resultHasher"/>. Downstream invalidation stops whenever <paramref name="resultHasher"/>
    /// produces an unchanged 128-bit digest.
    /// </summary>
    let firewall
        (name: string)
        (retention: Retention)
        (argHasher: IHasher<'A>)
        (resultHasher: IHasher<'B>)
        (body: 'A -> Computed<'B>)
        : Rule<'A, 'B> =
        if obj.ReferenceEquals (resultHasher, null) then
            nullArg "resultHasher"

        Rule<'A, 'B>(allocRuleId (), Op.define name, retention, argHasher, unitWeight, body, HashMode.Firewall resultHasher)

    /// <summary>
    /// Defines a weight-budgeted content-firewall rule whose argument is hashed with <paramref name="argHasher"/> and
    /// whose output payload is hashed with <paramref name="resultHasher"/>.
    /// </summary>
    let firewallWeighted
        (name: string)
        (budget: int64)
        (argHasher: IHasher<'A>)
        (estimate: 'B -> int64)
        (resultHasher: IHasher<'B>)
        (body: 'A -> Computed<'B>)
        : Rule<'A, 'B> =
        if obj.ReferenceEquals (resultHasher, null) then
            nullArg "resultHasher"

        Rule<'A, 'B>(allocRuleId (), Op.define name, Retention.Weight budget, argHasher, estimate, body, HashMode.Firewall resultHasher)

/// <summary>
/// Top-level demand primitives for reading external snapshot inputs and demanding rules inside <c>computed { ... }</c>.
/// </summary>
[<AutoOpen>]
module Demand =
    /// <summary>
    /// Reads external snapshot input <paramref name="key"/>, recording a dependency edge from the enclosing rule and
    /// returning a <see cref="T:Ranvier.Dag.NodeRef`1"/> carrying the observed content digest and value.
    /// </summary>
    let input (key: Input<'T>) : Computed<NodeRef<'T>> =
        let nodeKey = NodeKey (DepIdentity.inputOpTag, key.Key.Hash)

        {
            Code =
                ReadInput (
                    key.Key,
                    fun entry ->
                        let typed = entry :?> SnapshotCell<'T>
                        box (NodeRef<'T>({ Key = nodeKey; Observed = typed.Hash }, typed.Value))
                )
        }

    /// <summary>
    /// Reads external snapshot input <paramref name="key"/>, recording a dependency edge and returning its unwrapped value directly.
    /// </summary>
    let inputValue (key: Input<'T>) : Computed<'T> =
        {
            Code = ReadInput (key.Key, (fun entry -> entry.BoxedValue))
        }

    /// <summary>
    /// Demands <paramref name="rule"/> at <paramref name="arg"/>, recording a dependency edge from the enclosing rule and
    /// returning a <see cref="T:Ranvier.Dag.NodeRef`1"/> carrying the observed result digest and value.
    /// </summary>
    let demand (rule: Rule<'A, 'B>) (arg: 'A) : Computed<NodeRef<'B>> =
        let hash = rule.HashArgument arg
        let nodeKey = NodeKey (rule.Tag, hash)

        {
            Code = Demand (rule :> IRuleDescriptor, hash, box arg, rule.ReadRefBoxed nodeKey)
        }

    /// <summary>
    /// Demands <paramref name="rule"/> at <paramref name="arg"/>, recording a dependency edge and returning the unwrapped
    /// result value without allocating a <see cref="T:Ranvier.Dag.NodeRef`1"/> wrapper.
    /// </summary>
    let demandValue (rule: Rule<'A, 'B>) (arg: 'A) : Computed<'B> =
        let hash = rule.HashArgument arg

        {
            Code = Demand (rule :> IRuleDescriptor, hash, box arg, readRawValue)
        }

/// <summary>
/// Computation expression builder for <see cref="T:Ranvier.Dag.Computed`1"/> supporting <c>let!</c>, <c>and!</c> parallel
/// forks, <c>Task&lt;'T&gt;</c> awaiting, loops, <c>use</c>, and <c>try..finally</c>.
/// </summary>
[<Sealed>]
type ComputedBuilder() =
    /// <summary>Wraps a pure value in <see cref="T:Ranvier.Dag.Computed`1"/>.</summary>
    member _.Return(x: 'T) : Computed<'T> =
        { Code = Done (box x) }

    /// <summary>Returns an existing <see cref="T:Ranvier.Dag.Computed`1"/> unchanged.</summary>
    member _.ReturnFrom(m: Computed<'T>) : Computed<'T> = m

    /// <summary>Sequentially binds <paramref name="m"/> into continuation <paramref name="f"/>.</summary>
    member _.Bind(m: Computed<'a>, f: 'a -> Computed<'b>) : Computed<'b> =
        {
            Code = Bind (m.Code, (fun o -> (f (unbox<'a> o)).Code))
        }

    /// <summary>Awaits external <see cref="T:System.Threading.Tasks.Task`1"/> <paramref name="t"/>, releasing the worker while suspended.</summary>
    member _.Bind(t: Task<'a>, f: 'a -> Computed<'b>) : Computed<'b> =
        {
            Code =
                Bind (
                    Await (fun _ ->
                        if t.IsCompletedSuccessfully then
                            Task.FromResult (box t.Result)
                        else
                            task {
                                let! a = t
                                return box a
                            }),
                    (fun o -> (f (unbox<'a> o)).Code)
                )
        }

    /// <summary>Executes <paramref name="left"/> and <paramref name="right"/> concurrently via <c>let! ... and! ...</c>.</summary>
    member _.MergeSources(left: Computed<'a>, right: Computed<'b>) : Computed<'a * 'b> =
        {
            Code = Fork ([| left.Code; right.Code |], fun rs -> Done (box (unbox<'a> rs[0], unbox<'b> rs[1])))
        }

    /// <summary>Returns a no-op <c>unit</c> computation.</summary>
    member _.Zero() : Computed<unit> =
        { Code = doneUnit }

    /// <summary>Defers construction of a computation block until stepped by the heap-stack interpreter.</summary>
    member _.Delay(f: unit -> Computed<'T>) : Computed<'T> =
        { Code = Delay (fun () -> (f ()).Code) }

    /// <summary>Sequences <paramref name="a"/> before <paramref name="b"/>.</summary>
    member _.Combine(a: Computed<unit>, b: Computed<'T>) : Computed<'T> =
        {
            Code = Bind (a.Code, (fun _ -> b.Code))
        }

    /// <summary>Iterates sequentially over <paramref name="xs"/>.</summary>
    member _.For(xs: seq<'a>, f: 'a -> Computed<unit>) : Computed<unit> =
        {
            Code =
                Delay (fun () ->
                    let items = Seq.toArray xs

                    let rec go i : Instr =
                        if i >= items.Length then
                            doneUnit
                        else
                            Bind ((f items[i]).Code, (fun _ -> go (i + 1)))

                    go 0)
        }

    /// <summary>Repeatedly evaluates <paramref name="body"/> while <paramref name="guard"/> returns <c>true</c>.</summary>
    member _.While(guard: unit -> bool, body: Computed<unit>) : Computed<unit> =
        let rec go () : Instr =
            if guard () then
                Bind (body.Code, (fun _ -> go ()))
            else
                doneUnit

        { Code = Delay go }

    /// <summary>Runs <paramref name="compensation"/> when <paramref name="body"/> completes or faults.</summary>
    member _.TryFinally(body: Computed<'T>, compensation: unit -> unit) : Computed<'T> =
        {
            Code = TryFinallyInstr (body.Code, compensation)
        }

    /// <summary>Disposes <paramref name="resource"/> deterministically when <paramref name="body"/> finishes or faults.</summary>
    member this.Using(resource: 'd :> IDisposable, body: 'd -> Computed<'T>) : Computed<'T> =
        this.TryFinally (
            this.Delay (fun () -> body resource),
            fun () ->
                if not (obj.ReferenceEquals (box resource, null)) then
                    resource.Dispose ()
        )

/// <summary>
/// Provides the <c>computed</c> and <c>dag</c> computation expression instances.
/// </summary>
[<AutoOpen>]
module ComputedBuilderInstances =
    /// <summary>Builds incremental <see cref="T:Ranvier.Dag.Computed`1"/> workflows.</summary>
    let computed = ComputedBuilder ()

    /// <summary>Alias for <see cref="P:Ranvier.Dag.ComputedBuilderInstances.computed"/> matching Ranvier DSL conventions.</summary>
    let dag = computed

/// <summary>
/// Functional combinators over <see cref="T:Ranvier.Dag.Computed`1"/>.
/// </summary>
[<RequireQualifiedAccess>]
module Computed =
    /// <summary>Lifts a pure value into <see cref="T:Ranvier.Dag.Computed`1"/>.</summary>
    let ret (x: 'T) : Computed<'T> =
        { Code = Done (box x) }

    /// <summary>Transforms the result of <paramref name="m"/> with <paramref name="f"/>.</summary>
    let map (f: 'a -> 'b) (m: Computed<'a>) : Computed<'b> =
        {
            Code = Bind (m.Code, (fun o -> Done (box (f (unbox<'a> o)))))
        }

    /// <summary>Sequentially binds <paramref name="m"/> into <paramref name="f"/>.</summary>
    let bind (f: 'a -> Computed<'b>) (m: Computed<'a>) : Computed<'b> =
        {
            Code = Bind (m.Code, (fun o -> (f (unbox<'a> o)).Code))
        }

    /// <summary>Executes <paramref name="a"/> and <paramref name="b"/> concurrently and pairs their results.</summary>
    let zipParallel (a: Computed<'a>) (b: Computed<'b>) : Computed<'a * 'b> =
        {
            Code = Fork ([| a.Code; b.Code |], fun rs -> Done (box (unbox<'a> rs[0], unbox<'b> rs[1])))
        }

    /// <summary>Executes <paramref name="a"/> and <paramref name="b"/> concurrently and combines their results with <paramref name="f"/>.</summary>
    let map2Parallel (f: 'a -> 'b -> 'c) (a: Computed<'a>) (b: Computed<'b>) : Computed<'c> =
        {
            Code = Fork ([| a.Code; b.Code |], fun rs -> Done (box (f (unbox<'a> rs[0]) (unbox<'b> rs[1]))))
        }

    /// <summary>Awaits a cancellation-aware asynchronous task inside a rule body.</summary>
    let ofTask (start: CancellationToken -> Task<'T>) : Computed<'T> =
        {
            Code =
                Await (fun ct ->
                    let t = start ct

                    if t.IsCompletedSuccessfully then
                        Task.FromResult (box t.Result)
                    else
                        task {
                            let! r = t
                            return box r
                        })
        }

    /// <summary>Traverses <paramref name="xs"/> sequentially from left to right, collecting results in a list.</summary>
    let traverse (f: 'a -> Computed<'b>) (xs: 'a list) : Computed<'b list> =
        let items = List.toArray xs

        let rec go i (acc: 'b list) : Instr =
            if i >= items.Length then
                Done (box (List.rev acc))
            else
                Bind ((f items[i]).Code, (fun o -> go (i + 1) (unbox<'b> o :: acc)))

        { Code = go 0 [] }

    /// <summary>Traverses <paramref name="xs"/> concurrently across engine workers, returning results in input order.</summary>
    let traverseParallel (f: 'a -> Computed<'b>) (xs: 'a list) : Computed<'b[]> =
        let items = List.toArray xs

        if items.Length = 0 then
            { Code = Done (box Array.empty<'b>) }
        else
            let branches = Array.init items.Length (fun i -> (f items[i]).Code)

            {
                Code =
                    Fork (
                        branches,
                        fun rs ->
                            let out = Array.zeroCreate<'b> rs.Length

                            for i = 0 to rs.Length - 1 do
                                out[i] <- unbox<'b> rs[i]

                            Done (box out)
                    )
            }

    /// <summary>Traverses array <paramref name="items"/> sequentially from left to right.</summary>
    let traverseArray (f: 'a -> Computed<'b>) (items: 'a[]) : Computed<'b[]> =
        if items.Length = 0 then
            { Code = Done (box Array.empty<'b>) }
        else
            {
                Code =
                    Delay (fun () ->
                        let out = Array.zeroCreate<'b> items.Length

                        let rec go i : Instr =
                            if i >= items.Length then
                                Done (box out)
                            else
                                Bind (
                                    (f items[i]).Code,
                                    fun o ->
                                        out[i] <- unbox<'b> o
                                        go (i + 1)
                                )

                        go 0)
            }

    /// <summary>Traverses array <paramref name="items"/> concurrently across engine workers.</summary>
    let traverseArrayParallel (f: 'a -> Computed<'b>) (items: 'a[]) : Computed<'b[]> =
        if items.Length = 0 then
            { Code = Done (box Array.empty<'b>) }
        else
            let branches = Array.init items.Length (fun i -> (f items[i]).Code)

            {
                Code =
                    Fork (
                        branches,
                        fun rs ->
                            let out = Array.zeroCreate<'b> rs.Length

                            for i = 0 to rs.Length - 1 do
                                out[i] <- unbox<'b> rs[i]

                            Done (box out)
                    )
            }

/// <summary>
/// Typed rule query, eviction, demand, and validation members on <see cref="T:Ranvier.Dag.Engine"/> and <see cref="T:Ranvier.Dag.Session"/>.
/// </summary>
[<AutoOpen>]
module EngineAndSessionExtensions =
    type Engine with
        /// <summary>Number of body executions started for <paramref name="rule"/>, including determinism-check recomputations.</summary>
        member this.RunsOf(rule: Rule<'A, 'B>) : int =
            this.RunsFor rule.RuleId

        /// <summary>Currently retained node count and summed weight for <paramref name="rule"/>.</summary>
        member this.RetainedOf(rule: Rule<'A, 'B>) : RetainedNodes =
            this.RetainedFor rule.RuleId

        /// <summary>Dependency edge counts of the most recent remembered execution of each retained node of <paramref name="rule"/>.</summary>
        member this.EdgeCountsOf(rule: Rule<'A, 'B>) : int[] =
            this.EdgeCountsFor rule.RuleId |> Array.map snd

        /// <summary>Arguments and dependency edge counts of each retained node of <paramref name="rule"/>.</summary>
        member this.EdgeCountsByArgOf(rule: Rule<'A, 'B>) : ('A * int)[] =
            this.EdgeCountsFor rule.RuleId
            |> Array.map (fun (a, c) -> unbox<'A> a, c)

        /// <summary>Evicts all retained nodes of <paramref name="rule"/> and collects any newly unreachable <c>WhileReferenced</c> nodes.</summary>
        member this.Evict(rule: Rule<'A, 'B>) : unit =
            this.EvictRule rule.RuleId

    type Session with
        /// <summary>Executes computation <paramref name="m"/> at the root of the session against <see cref="P:Ranvier.Dag.Session.Snapshot"/>.</summary>
        member this.Run(m: Computed<'T>) : Task<'T> =
            this.ExecuteRootTask<'T> m.Code

        /// <summary>Executes computation <paramref name="m"/> synchronously without allocating a <c>Task</c> wrapper on synchronous hits.</summary>
        member this.RunSync(m: Computed<'T>) : 'T =
            this.ExecuteRootSync<'T> m.Code

        /// <summary>Demands <paramref name="rule"/> at <paramref name="arg"/>, returning a <see cref="T:Ranvier.Dag.NodeRef`1"/>.</summary>
        member this.Demand(rule: Rule<'A, 'B>, arg: 'A) : Task<NodeRef<'B>> =
            this.Run (demand rule arg)

        /// <summary>Demands <paramref name="rule"/> at <paramref name="arg"/> synchronously, returning a <see cref="T:Ranvier.Dag.NodeRef`1"/>.</summary>
        member this.DemandSync(rule: Rule<'A, 'B>, arg: 'A) : NodeRef<'B> =
            this.RunSync (demand rule arg)

        /// <summary>Demands <paramref name="rule"/> at <paramref name="arg"/>, returning the unwrapped result value.</summary>
        member this.DemandValue(rule: Rule<'A, 'B>, arg: 'A) : Task<'B> =
            this.Run (demandValue rule arg)

        /// <summary>Demands <paramref name="rule"/> at <paramref name="arg"/> synchronously, returning the unwrapped result value.</summary>
        member this.DemandValueSync(rule: Rule<'A, 'B>, arg: 'A) : 'B =
            this.RunSync (demandValue rule arg)

        /// <summary>
        /// Validates remembered traces of <paramref name="rule"/> at <paramref name="arg"/> against this session's snapshot
        /// without executing any rule bodies. Returns <c>None</c> when computation would be required.
        /// </summary>
        member this.Validate(rule: Rule<'A, 'B>, arg: 'A) : Task<NodeRef<'B> option> =
            let argHash = rule.HashArgument arg
            this.ValidateRootTask<'A, 'B>(rule :> IRuleDescriptor, argHash, fun k nr -> rule.ReadRef k nr)

        /// <summary>
        /// Synchronously validates remembered traces of <paramref name="rule"/> at <paramref name="arg"/> without executing
        /// any rule bodies.
        /// </summary>
        member this.ValidateSync(rule: Rule<'A, 'B>, arg: 'A) : NodeRef<'B> option =
            let argHash = rule.HashArgument arg
            this.ValidateRootSync<'A, 'B>(rule :> IRuleDescriptor, argHash, fun k nr -> rule.ReadRef k nr)
