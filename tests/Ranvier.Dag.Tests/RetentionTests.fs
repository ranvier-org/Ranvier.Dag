module Ranvier.Dag.Tests.RetentionTests

open System
open System.Runtime.CompilerServices
open System.Threading
open System.Threading.Tasks
open Expecto
open Ranvier.Dag

let private finish (work: Task<'T>) =
    work.GetAwaiter().GetResult()

let private demandOn (engine: Engine) (snapshot: Snapshot) (rule: Rule<'A, 'B>) (argument: 'A) : 'B =
    finish (engine.NewSession(snapshot).DemandValue(rule, argument))

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private demandSiblings (engine: Engine) (rule: Rule<int, byte[]>) : WeakReference =
    let first = demandOn engine Snapshot.Empty rule 1

    for argument in 2..32 do
        demandOn engine Snapshot.Empty rule argument
        |> ignore

    WeakReference first

let tests =
    testList
        "Retention"
        [
            test "a rule's budget is independent of another rule's churn" {
                use engine = new Engine ()

                let stable =
                    Rule.derived "stable" (Retention.Count 1) Hasher.int (fun (_: int) -> Computed.ret 42)

                let churn =
                    Rule.derived "churn" (Retention.Count 2) Hasher.int (fun (argument: int) ->
                        computed {
                            let! value = demandValue stable 0
                            return value + argument
                        })

                for argument in 0..99 do
                    Expect.equal (demandOn engine Snapshot.Empty churn argument) (42 + argument) "demand result"

                Expect.equal (engine.RunsOf stable) 1 "the stable node survives the churn"
                Expect.equal (engine.RetainedOf churn).Nodes 2 "the churning rule keeps its own budget"
                Expect.equal (engine.RetainedOf stable).Nodes 1 "the stable rule keeps its node"
            }

            test "edge counts report the most recent remembered execution of each retained node" {
                use engine = new Engine ()
                let fanOutInput = Input.define "fan-out" Hasher.int

                let leaf =
                    Rule.derived "leaf" (Retention.Count 8) Hasher.int (fun (argument: int) -> Computed.ret argument)

                let fan =
                    Rule.derived "fan" (Retention.Count 8) Hasher.int (fun (argument: int) ->
                        computed {
                            let! width = input fanOutInput.Key
                            let! values = Computed.traverse (demandValue leaf) [ 1 .. width.Value + argument ]
                            return List.sum values
                        })

                demandOn engine (Snapshot.Empty.Set (fanOutInput, 1)) fan 0
                |> ignore

                demandOn engine (Snapshot.Empty.Set (fanOutInput, 1)) fan 2
                |> ignore

                Expect.equal (Array.sort (engine.EdgeCountsOf fan)) [| 2; 4 |] "the input and each leaf"

                Expect.equal (Array.sort (engine.EdgeCountsByArgOf fan)) [| 0, 2; 2, 4 |] "each count is paired with the argument of its node"

                Expect.equal (engine.EdgeCountsOf leaf) (Array.create 3 0) "a leaf demands nothing"

                demandOn engine (Snapshot.Empty.Set (fanOutInput, 3)) fan 0
                |> ignore

                Expect.equal (Array.sort (engine.EdgeCountsOf fan)) [| 4; 4 |] "the rerun's edges replace the earlier count"

                use fresh = new Engine ()
                Expect.isEmpty (fresh.EdgeCountsOf fan) "an engine without the rule's nodes"
            }

            test "a weight budget evicts the least recently used node and drops a node heavier than the budget" {
                use engine = new Engine ()

                let rule =
                    Rule.derivedWeighted "weighed" 10L Hasher.int int64 (fun (argument: int) -> Computed.ret argument)

                for argument in [ 3; 4 ] do
                    demandOn engine Snapshot.Empty rule argument
                    |> ignore

                Expect.equal (engine.RetainedOf rule) { Nodes = 2; Weight = 7L } "both fit"

                demandOn engine Snapshot.Empty rule 3 |> ignore
                demandOn engine Snapshot.Empty rule 5 |> ignore

                Expect.equal (engine.RetainedOf rule) { Nodes = 2; Weight = 8L } "the least recently used node is evicted"

                Expect.equal (engine.RunsOf rule) 3 "the touched node was reused"

                demandOn engine Snapshot.Empty rule 11 |> ignore
                Expect.equal (engine.RetainedOf rule) { Nodes = 2; Weight = 8L } "an overweight node alone is evicted"
                Expect.equal (demandOn engine Snapshot.Empty rule 11) 11 "an overweight node still returns its value"
                Expect.equal (engine.RunsOf rule) 5 "an overweight node reruns"
            }

            test "weighted multi-entry history serves A-B-A undo with zero recomputations while accounting every entry's weight" {
                use engine =
                    new Engine (
                        { EngineOptions.Default with
                            MaxEntriesPerNode = 4
                        }
                    )

                let src = Input.define "src" Hasher.string

                let parseWeighted =
                    Rule.derivedWeighted "parse-weighted" 10L Hasher.int (fun (s: string) -> int64 s.Length) (fun (_: int) -> inputValue src.Key)

                let sA = Snapshot.Empty.Set (src, "abcd")
                let sB = Snapshot.Empty.Set (src, "efgh")

                Expect.equal (demandOn engine sA parseWeighted 0) "abcd" "A"
                Expect.equal (engine.RetainedOf parseWeighted) { Nodes = 1; Weight = 4L } "1 entry of weight 4"
                Expect.equal (demandOn engine sB parseWeighted 0) "efgh" "B"
                Expect.equal (engine.RetainedOf parseWeighted) { Nodes = 1; Weight = 8L } "2 entries summed to weight 8"

                engine.ResetStats ()
                Expect.equal (demandOn engine sA parseWeighted 0) "abcd" "undo back to A"
                Expect.equal (engine.RunsOf parseWeighted) 0 "A-B-A undo hits remembered entry without running body"
                Expect.equal (demandOn engine sB parseWeighted 0) "efgh" "redo back to B"
                Expect.equal (engine.RunsOf parseWeighted) 0 "B hits remembered entry without running body"
            }

            test "a revision hit refreshes the recency of the validated node alone" {
                use engine = new Engine ()
                let source = Input.define "recency-source" Hasher.int
                let unrelated = Input.define "recency-unrelated" Hasher.int

                let child =
                    Rule.derived "recency-child" (Retention.Count 2) Hasher.int (fun (argument: int) ->
                        computed {
                            let! value = input source.Key
                            return value.Value + argument
                        })

                let parent =
                    Rule.derived "recency-parent" (Retention.Count 16) Hasher.int (fun (argument: int) -> demandValue child argument)

                let snapshot = Snapshot.Empty.Set (source, 0)

                for argument in [ 1; 2 ] do
                    demandOn engine snapshot parent argument |> ignore

                engine.ResetStats ()
                Expect.equal (demandOn engine snapshot parent 1) 1 "result of the warm demand"
                Expect.equal engine.Validations 0 "a warm demand is a revision hit"

                demandOn engine snapshot parent 3 |> ignore
                let edited = snapshot.Set (unrelated, 1)
                engine.ResetStats ()

                Expect.equal (demandOn engine edited parent 2) 2 "result of the walked demand"
                Expect.equal (engine.RunsOf child) 0 "the child resolved by a walk is retained"
                Expect.equal (demandOn engine edited parent 1) 1 "the parent of the revision hit returns its value"
                Expect.equal (engine.RunsOf child) 1 "the child behind the revision hit was evicted"
            }

            test "weights near the largest budget neither overflow nor exceed it" {
                use engine = new Engine ()

                let heaviest =
                    Rule.derivedWeighted "heaviest" Int64.MaxValue Hasher.int (fun (_: int) -> Int64.MaxValue) (fun (argument: int) ->
                        Computed.ret argument)

                for argument in 0..2 do
                    demandOn engine Snapshot.Empty heaviest argument
                    |> ignore

                Expect.equal (engine.RetainedOf heaviest) { Nodes = 1; Weight = Int64.MaxValue } "one node of the largest weight"

                let textInput = Input.define "text" Hasher.string
                let half = Int64.MaxValue / 2L + 1L

                let halves =
                    Rule.derivedWeighted "halves" Int64.MaxValue Hasher.int (fun (_: int) -> half) (fun (_: int) ->
                        computed {
                            let! text = input textInput.Key
                            return text.Value.Length
                        })

                demandOn engine (Snapshot.Empty.Set (textInput, "a")) halves 0
                |> ignore

                Expect.equal (engine.RetainedOf halves) { Nodes = 1; Weight = half } "one entry"

                demandOn engine (Snapshot.Empty.Set (textInput, "ab")) halves 0
                |> ignore

                Expect.equal (engine.RetainedOf halves) { Nodes = 0; Weight = 0L } "two entries exceed the budget"
            }

            test "entries estimated at zero still bound a weighted rule" {
                use engine = new Engine ()

                let weightless =
                    Rule.derivedWeighted "weightless" 10L Hasher.int (fun (_: int) -> 0L) (fun (argument: int) -> Computed.ret argument)

                for argument in 0..99 do
                    demandOn engine Snapshot.Empty weightless argument
                    |> ignore

                Expect.equal (engine.RetainedOf weightless) { Nodes = 10; Weight = 10L } "each entry weighs 1"

                let unweighed =
                    Rule.derived "unweighed" (Retention.Weight 4L) Hasher.int (fun (argument: int) -> Computed.ret argument)

                for argument in 0..99 do
                    demandOn engine Snapshot.Empty unweighed argument
                    |> ignore

                Expect.equal (engine.RetainedOf unweighed) { Nodes = 4; Weight = 4L } "a rule without an estimate"
            }

            test "a while-referenced node and its inputs are collected after their last referrer" {
                let textInput = Input.define "text" Hasher.string

                let leaf =
                    Rule.derived "referenced-leaf" Retention.WhileReferenced Hasher.int (fun (argument: int) ->
                        computed {
                            let! text = input textInput.Key
                            return text.Value.Length + argument
                        })

                let middle =
                    Rule.derived "referenced-middle" Retention.WhileReferenced Hasher.int (fun (argument: int) -> demandValue leaf argument)

                let root =
                    Rule.derived "counted-root" (Retention.Count 1) Hasher.int (fun (argument: int) -> demandValue middle argument)

                use engine = new Engine ()
                let snapshot = Snapshot.Empty.Set (textInput, "abc")
                Expect.equal (demandOn engine snapshot root 0) 3 "first root"
                Expect.equal engine.NodeCount 4 "a root, its two referenced nodes and their input"
                Expect.equal engine.UnreferencedCount 0 "every referenced node has its referrer"
                Expect.equal (demandOn engine snapshot root 1) 4 "second root"
                engine.Collect ()
                Expect.equal (engine.RetainedOf leaf).Nodes 1 "the first leaf left with the first root"
                Expect.equal (engine.RetainedOf middle).Nodes 1 "the first middle node left with the first root"
                Expect.equal engine.NodeCount 4 "the input is shared by the retained leaf"
                engine.Evict root
                Expect.equal engine.NodeCount 0 "the input leaves with its last reader"
            }

            test "while-referenced nodes referring to each other across snapshots are collected" {
                let directionInput = Input.define "forward" Hasher.bool
                let nodes = Array.zeroCreate<Rule<int, int>> 2

                let towards (target: int) (whenForward: bool) =
                    Rule.derived $"cyclic-{1 - target}" Retention.WhileReferenced Hasher.int (fun (argument: int) ->
                        computed {
                            let! forward = input directionInput.Key

                            if forward.Value = whenForward then
                                let! value = demandValue nodes[target] argument
                                return value + 1
                            else
                                return argument
                        })

                nodes[0] <- towards 1 true
                nodes[1] <- towards 0 false

                let roots =
                    [|
                        for i in 0..1 ->
                            Rule.derived $"cyclic-root-{i}" (Retention.Count 1) Hasher.int (fun (argument: int) -> demandValue nodes[i] argument)
                    |]

                use engine = new Engine ()
                let forward = Snapshot.Empty.Set (directionInput, true)
                let backward = Snapshot.Empty.Set (directionInput, false)

                for argument in 0..9 do
                    demandOn engine forward roots[0] argument
                    |> ignore

                    demandOn engine backward roots[1] argument
                    |> ignore

                engine.Collect ()
                Expect.equal (engine.RetainedOf nodes[0]).Nodes 1 "the first node of the retained root"
                Expect.equal (engine.RetainedOf nodes[1]).Nodes 1 "the second node of the retained root"
                engine.Evict roots[0]
                engine.Evict roots[1]
                Expect.equal (engine.RetainedOf nodes[0]).Nodes 0 "the first node is collected"
                Expect.equal (engine.RetainedOf nodes[1]).Nodes 0 "the second node is collected"
                Expect.equal engine.NodeCount 0 "every node is collected"
            }

            test "churning referrers keep while-referenced retention bounded without an explicit collection" {
                let leaf =
                    Rule.derived "churned-leaf" Retention.WhileReferenced Hasher.int (fun (argument: int) -> Computed.ret argument)

                let middle =
                    Rule.derived "churned-middle" Retention.WhileReferenced Hasher.int (fun (argument: int) -> demandValue leaf argument)

                let root =
                    Rule.derived "churned-root" (Retention.Count 1) Hasher.int (fun (argument: int) -> demandValue middle argument)

                use engine = new Engine ()
                let mutable most = 0

                for argument in 0..9999 do
                    demandOn engine Snapshot.Empty root argument
                    |> ignore

                    most <- max most engine.NodeCount

                Expect.isLessThan most 2100 "retention stays within twice the minimum collection work"
                Expect.isGreaterThan engine.Evictions 19000L "collections evicted the released nodes"
            }

            test "nodes used by completed sessions are collected" {
                use engine =
                    new Engine (
                        { EngineOptions.Default with
                            MaxUnreferenced = 1
                        }
                    )

                let rule =
                    Rule.derived "used-unreferenced" Retention.WhileReferenced Hasher.int (fun (argument: int) -> Computed.ret argument)

                let mutable most = 0

                for batchIdx in 0..15 do
                    for argument in 0 .. batchIdx * 1024 - 1 do
                        finish (engine.NewSession(Snapshot.Empty).Validate(rule, argument))
                        |> ignore

                    for argument in batchIdx * 1024 .. batchIdx * 1024 + 1023 do
                        demandOn engine Snapshot.Empty rule argument
                        |> ignore

                    most <- max most engine.NodeCount

                Expect.isLessThan most 2100 "validated nodes of completed sessions are not roots"
            }

            test "a running body protects the nodes it has observed until it ends, fails or is cancelled" {
                use engine =
                    new Engine (
                        { EngineOptions.Default with
                            MaxUnreferenced = 1
                        }
                    )

                let observed =
                    Rule.derived "observed" Retention.WhileReferenced Hasher.int (fun (argument: int) -> Computed.ret argument)

                let failing =
                    Rule.derived "failing-observer" Retention.WhileReferenced Hasher.int (fun (argument: int) ->
                        computed {
                            let! value = demandValue observed argument
                            return if value >= 0 then failwith "the body fails" else value
                        })

                let started =
                    TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

                let never = TaskCompletionSource<unit>()

                let paused =
                    Rule.derived "paused-observer" Retention.WhileReferenced Hasher.int (fun (argument: int) ->
                        computed {
                            let! value = demandValue observed argument
                            started.TrySetResult () |> ignore
                            let! _ = never.Task
                            return value
                        })

                let pushOut (argument: int) =
                    demandOn engine Snapshot.Empty observed argument
                    |> ignore

                    engine.Collect ()

                Expect.throwsT<Exception> (fun () -> demandOn engine Snapshot.Empty failing 0 |> ignore) "the failure"
                pushOut 100
                Expect.equal (engine.RetainedOf observed).Nodes 1 "a failed body releases what it observed"
                Expect.equal (engine.RetainedOf failing).Nodes 0 "a failed body releases its own node"

                use cancellation = new CancellationTokenSource ()

                let pending =
                    engine.NewSession(Snapshot.Empty, cancellation.Token).DemandValue(paused, 1)

                started.Task.Wait ()
                pushOut 101
                Expect.equal (engine.RetainedOf observed).Nodes 2 "a running body protects what it observed"
                Expect.equal (engine.RetainedOf paused).Nodes 1 "a running body protects its own node"
                cancellation.Cancel ()

                Expect.throwsT<TaskCanceledException> (fun () -> finish pending |> ignore) "the cancellation"

                pushOut 102
                Expect.equal (engine.RetainedOf observed).Nodes 1 "a cancelled body releases what it observed"
                Expect.equal (engine.RetainedOf paused).Nodes 0 "a cancelled body releases its own node"
            }

            test "Clear releases the pool of a node held by a paused frame" {
                use engine = new Engine ()

                let started =
                    TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

                let release = TaskCompletionSource<unit>()

                let rule =
                    Rule.derived "pooled-results" (Retention.Count 64) Hasher.int (fun (argument: int) ->
                        computed {
                            if argument = 0 then
                                started.TrySetResult () |> ignore
                                let! _ = release.Task
                                return Array.zeroCreate<byte> 1
                            else
                                return Array.zeroCreate<byte> 1024
                        })

                let sibling = demandSiblings engine rule
                let pending = engine.NewSession(Snapshot.Empty).DemandValue(rule, 0)
                started.Task.Wait ()
                engine.Clear ()
                GC.Collect ()
                GC.WaitForPendingFinalizers ()
                GC.Collect ()
                Expect.isFalse sibling.IsAlive "a sibling's result is collectible after Clear"
                release.TrySetResult () |> ignore
                Expect.equal (finish pending).Length 1 "the paused demand completes"
            }

            test "unreferenced nodes of while-referenced rules are bounded" {
                use engine =
                    new Engine (
                        { EngineOptions.Default with
                            MaxUnreferenced = 3
                        }
                    )

                let rule =
                    Rule.derived "unreferenced" Retention.WhileReferenced Hasher.int (fun (argument: int) -> Computed.ret argument)

                for argument in 0..9 do
                    demandOn engine Snapshot.Empty rule argument
                    |> ignore

                Expect.equal engine.UnreferencedCount 3 "the bound"
                engine.Collect ()
                Expect.equal (engine.RetainedOf rule).Nodes 3 "a collection keeps the most recent nodes"
                engine.ResetStats ()
                demandOn engine Snapshot.Empty rule 9 |> ignore
                demandOn engine Snapshot.Empty rule 0 |> ignore
                Expect.equal (engine.RunsOf rule) 1 "the oldest node was collected"
            }

            test "Evict drops one rule's nodes, Clear drops every node, and empty rules are released" {
                use engine = new Engine ()

                let evicted =
                    Rule.derived "evicted" (Retention.Count 8) Hasher.int (fun (argument: int) -> Computed.ret argument)

                let kept =
                    Rule.derived "kept" (Retention.Count 8) Hasher.int (fun (argument: int) -> Computed.ret argument)

                demandOn engine Snapshot.Empty evicted 0 |> ignore
                demandOn engine Snapshot.Empty kept 0 |> ignore
                Expect.equal engine.RetainedRules 2 "two rules"
                engine.Evict evicted
                Expect.equal (engine.RetainedOf evicted).Nodes 0 "the evicted rule"
                Expect.equal (engine.RetainedOf kept).Nodes 1 "another rule"
                Expect.equal engine.RetainedRules 1 "the evicted rule is released"
                demandOn engine Snapshot.Empty evicted 0 |> ignore
                demandOn engine Snapshot.Empty kept 0 |> ignore
                Expect.equal (engine.RunsOf evicted) 2 "the evicted rule reruns"
                Expect.equal (engine.RunsOf kept) 1 "another rule is reused"
                engine.Clear ()
                Expect.equal engine.NodeCount 0 "nothing is retained"
                Expect.equal (engine.RetainedOf kept).Nodes 0 "per-rule accounting is reset"

                let transient =
                    Rule.derived "transient" (Retention.Count 1) Hasher.int (fun (argument: int) -> Computed.ret argument)

                let rules =
                    [
                        for i in 0..99 -> Rule.derived $"short-lived-{i}" (Retention.Count 1) Hasher.int (fun (_: int) -> demandValue transient i)
                    ]

                for rule in rules do
                    demandOn engine Snapshot.Empty rule 0 |> ignore
                    engine.Evict rule

                Expect.equal engine.RetainedRules 1 "only the transient rule's pool remains"
            }

            test "a budget below one is rejected at definition" {
                Expect.throwsT<ArgumentException>
                    (fun () ->
                        Rule.derived "no-nodes" (Retention.Count 0) Hasher.int (fun (_: int) -> Computed.ret 0)
                        |> ignore)
                    "a count below one"

                Expect.throwsT<ArgumentException>
                    (fun () ->
                        Rule.derived "no-weight" (Retention.Weight 0L) Hasher.int (fun (_: int) -> Computed.ret 0)
                        |> ignore)
                    "a weight budget below one"

                Expect.throwsT<ArgumentException>
                    (fun () ->
                        Rule.derivedWeighted "no-estimated-weight" 0L Hasher.int int64 (fun (_: int) -> Computed.ret 0)
                        |> ignore)
                    "an estimated weight budget below one"
            }
        ]
