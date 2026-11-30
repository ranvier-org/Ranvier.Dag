module Ranvier.Dag.Tests.ProductionTests

open System
open System.Collections.Generic
open System.Threading
open System.Threading.Tasks
open Expecto
open Ranvier.Dag

let private finish (work: Task<'T>) =
    work.GetAwaiter().GetResult()

let private oneWorker =
    { EngineOptions.Default with
        Workers = 1
        StepsPerSlice = 32
    }

let private asyncDispose (value: IDisposable) =
    { new IAsyncDisposable with
        member _.DisposeAsync() =
            value.Dispose ()
            ValueTask ()
    }

let tests =
    testList
        "Production Gates"
        [
            for suspended in [ false; true ] do
                testCase (
                    if suspended then
                        "throwing finalizers after suspension"
                    else
                        "throwing finalizers inline"
                )
                <| fun () ->
                    use engine = new Engine (oneWorker)
                    let session = engine.NewSession Snapshot.Empty

                    let gate =
                        TaskCompletionSource<int>(TaskCreationOptions.RunContinuationsAsynchronously)

                    let order = ResizeArray<string>()
                    let inner = InvalidOperationException "inner"
                    let outer = InvalidOperationException "outer"
                    let mutable attempts = 0

                    let rule =
                        Rule.derived "throwing-finalizers" (Retention.Count 1) Hasher.unit (fun () ->
                            computed {
                                attempts <- attempts + 1

                                if attempts = 1 then
                                    try
                                        try
                                            if suspended then
                                                return! Computed.ofTask (fun _ -> gate.Task)
                                            else
                                                return failwith "body"
                                        finally
                                            order.Add "inner"
                                            raise inner
                                    finally
                                        order.Add "outer"
                                        raise outer
                                else
                                    return 42
                            })

                    let demand () =
                        session.DemandValue (rule, ())

                    let bounded (work: Task<int>) =
                        finish (work.WaitAsync (TimeSpan.FromSeconds 5.0))

                    let checkFault run =
                        try
                            run () |> ignore
                            failtest "expected a finalizer exception"
                        with :? InvalidOperationException as ex ->
                            Expect.isTrue (obj.ReferenceEquals (ex, outer)) "outer finalizer replaces inner failure"

                    if suspended then
                        let owner = demand ()
                        let waiter = demand ()
                        gate.SetException (Exception "body")
                        checkFault (fun () -> bounded owner)
                        checkFault (fun () -> bounded waiter)
                    else
                        checkFault (fun () -> bounded (demand ()))

                    Expect.sequenceEqual order [ "inner"; "outer" ] "finalizers execute once in unwind order"
                    Expect.equal (bounded (demand ())) 42 "same-session retry acquires the claim and the only worker"
                    Expect.equal attempts 2 "the retry executed the body"

            test "list traverse defers tail callbacks and replays them on each run" {
                use engine = new Engine (oneWorker)
                let session = engine.NewSession Snapshot.Empty
                let calls = ResizeArray<int>()

                let visit n =
                    calls.Add n
                    Computed.ret (n * 2)

                let traversal = Computed.traverse visit [ 1; 2; 3 ]
                Expect.sequenceEqual calls [ 1 ] "construction visits the head"
                Expect.equal (session.RunSync traversal) [ 2; 4; 6 ] "first run preserves order"
                Expect.sequenceEqual calls [ 1; 2; 3 ] "first run visits the tail"
                Expect.equal (session.RunSync traversal) [ 2; 4; 6 ] "second run has a fresh accumulator"
                Expect.sequenceEqual calls [ 1; 2; 3; 2; 3 ] "only tail callbacks replay"
                Expect.equal (session.RunSync (Computed.traverse visit [])) [] "empty traversal"
                Expect.equal calls.Count 5 "empty traversal invokes no callback"
            }

            test "a missing input invalidates a validation and fails a computing demand" {
                let countInput = Input.define "count" Hasher.int

                let rule =
                    Rule.derived "read-count" (Retention.Count 4) Hasher.unit (fun () -> input countInput.Key)

                use engine = new Engine ()

                finish (engine.NewSession(Snapshot.Empty.Set (countInput, 7)).DemandValue(rule, ()))
                |> ignore

                let missing = engine.NewSession Snapshot.Empty
                Expect.isNone (finish (missing.Validate (rule, ()))) "validation cannot reuse a missing dependency"

                Expect.throwsT<KeyNotFoundException>
                    (fun () -> finish (missing.DemandValue (rule, ())) |> ignore)
                    "a computing demand reports the missing input"
            }

            test "warm validation skips unchanged tiers across sessions and identical overlays" {
                use engine = new Engine ()
                let stable = Input.defineWithDurability InputDurability.High "stable" Hasher.int
                let overlay = Input.defineWithDurability InputDurability.High "overlay" Hasher.int
                let source = Input.define "source" Hasher.int

                let child =
                    Rule.derived "stable-reader" (Retention.Count 64) Hasher.unit (fun () ->
                        computed {
                            let! value = input stable.Key
                            let! offset = input overlay.Key
                            return value.Value + offset.Value
                        })

                let parent =
                    Rule.derived "stable-parent" (Retention.Count 64) Hasher.unit (fun () -> demandValue child ())

                let initial = Snapshot.Empty.Set(stable, 10).Set(source, 0)

                let bind (snapshot: Snapshot) =
                    snapshot.Set (overlay, 2)

                Expect.equal (finish (engine.NewSession(bind initial).DemandValue(parent, ()))) 12 "cold demand"
                engine.ResetStats ()

                let edited = initial.Set(source, 1).Set(source, 2)

                Expect.equal
                    (finish (engine.NewSession(bind edited).Validate(parent, ()))
                     |> Option.map _.Value)
                    (Some 12)
                    "an identical overlay from the same tier revision validates after multiple low-tier edits"

                Expect.equal
                    (finish (engine.NewSession((bind initial).Set(stable, 10)).DemandValue(parent, ())))
                    12
                    "a same-content write preserves the tier revision"

                Expect.equal engine.Validations 0 "neither warm demand checks any edges"

                let removed = (bind edited).Remove stable
                Expect.isNone (finish (engine.NewSession(removed).Validate(parent, ()))) "removal invalidates the trace"
                Expect.isGreaterThan engine.Validations 0 "the dirty tier requires edge validation"
            }

            test "sibling revisions with different inputs validate independently" {
                use engine = new Engine ()
                let source = Input.define "branch-source" Hasher.int
                let overlay = Input.define "branch-overlay" Hasher.int

                let reader =
                    Rule.derived "branch-reader" (Retention.Count 64) Hasher.unit (fun () ->
                        computed {
                            let! value = input source.Key
                            return value.Value
                        })

                let initial = Snapshot.Empty.Set (source, 0)
                let left = initial.Set(source, 1).Set(overlay, 42)
                let right = initial.Set(source, 2).Set(overlay, 42)

                Expect.equal (finish (engine.NewSession(left).DemandValue(reader, ()))) 1 "first sibling"

                Expect.isNone (finish (engine.NewSession(right).Validate(reader, ()))) "the same final write differs by base"

                Expect.equal (finish (engine.NewSession(right).DemandValue(reader, ()))) 2 "second sibling"

                engine.ResetStats ()

                Expect.equal (finish (engine.NewSession(left).DemandValue(reader, ()))) 1 "returning to the earlier sibling"

                Expect.equal engine.Runs 0 "the earlier trace is reused"
                Expect.equal engine.Validations 0 "the known earlier trace skips the more recent one"
            }

            test "a firewall hit refreshes its parent's transitive tiers" {
                use engine = new Engine ()

                let selector =
                    Input.defineWithDurability InputDurability.High "choose-stable" Hasher.bool

                let stable =
                    Input.defineWithDurability InputDurability.High "stable-value" Hasher.int

                let source = Input.define "source-value" Hasher.int

                let firewall =
                    Rule.firewall "tier-switch" (Retention.Count 64) Hasher.unit Hasher.int (fun () ->
                        computed {
                            let! select = input selector.Key
                            let! value = input (if select.Value then stable.Key else source.Key)
                            return value.Value
                        })

                let parent =
                    Rule.derived "tier-switch-parent" (Retention.Count 64) Hasher.unit (fun () -> demandValue firewall ())

                let first = Snapshot.Empty.Set(selector, true).Set(stable, 1).Set(source, 1)
                let switched = first.Set (selector, false)

                Expect.equal (finish (engine.NewSession(first).DemandValue(parent, ()))) 1 "reads a high-tier input"

                Expect.equal (finish (engine.NewSession(switched).DemandValue(parent, ()))) 1 "switches to a low-tier input"

                Expect.equal (engine.RunsOf parent) 1 "the firewall kept its result hash"

                engine.ResetStats ()

                Expect.equal (finish (engine.NewSession(switched).DemandValue(parent, ()))) 1 "reuses the refreshed trace"

                Expect.equal engine.Validations 0 "the refreshed trace skips its edges"

                let edited = switched.Set (source, 2)

                Expect.isNone (finish (engine.NewSession(edited).Validate(parent, ()))) "the new low-tier dependency is dirty"

                Expect.equal (finish (engine.NewSession(edited).DemandValue(parent, ()))) 2 "the edit reaches the parent"
            }

            test "per-rule counts include determinism recomputation and reset independently" {
                use engine = new Engine ()

                let rule =
                    Rule.derived "counted" (Retention.Count 64) Hasher.int (fun value -> Computed.ret (value + 1))

                let other =
                    Rule.derived "other-counted" (Retention.Count 64) Hasher.int (fun value -> Computed.ret (value + 2))

                let argument = 1

                finish (engine.NewSession(Snapshot.Empty).DemandValue(rule, argument))
                |> ignore

                Expect.equal (engine.RunsOf rule) 1 "cold body start"
                Expect.equal (engine.RunsOf other) 0 "another rule has an independent count"
                engine.DeterminismCheck <- Raise

                finish (engine.NewSession(Snapshot.Empty).DemandValue(rule, argument))
                |> ignore

                Expect.equal (engine.RunsOf rule) 2 "a checked hit starts the body again"
                engine.ResetStats ()

                finish (engine.NewSession(Snapshot.Empty).Validate(rule, argument))
                |> ignore

                Expect.equal (engine.RunsOf rule) 0 "validation stays noncomputing with determinism checking enabled"
                Expect.equal engine.Runs 0 "validation starts no bodies"

                finish (engine.NewSession(Snapshot.Empty).DemandValue(rule, argument))
                |> ignore

                Expect.equal (engine.RunsOf rule) 1 "reset clears per-rule counts"
            }

            test "exchanging leaf values changes a derived hash and invalidates its dependent" {
                let aInput = Input.define "a" Hasher.string
                let bInput = Input.define "b" Hasher.string

                let child =
                    Rule.derived "ordered-inputs" (Retention.Count 64) Hasher.int (fun (_: int) ->
                        computed {
                            let! a = input aInput.Key
                            let! b = input bInput.Key
                            return Int32.Parse a.Value - Int32.Parse b.Value
                        })

                let parent =
                    Rule.derived "ordered-parent" (Retention.Count 64) Hasher.int (fun arg ->
                        computed {
                            let! difference = demandValue child arg
                            return difference * 10
                        })

                use engine = new Engine ()
                let before = Snapshot.Empty.Set(aInput, "1").Set(bInput, "2")
                let after = before.Set(aInput, "2").Set(bInput, "1")
                let argument = 0
                let first = finish (engine.NewSession(before).Demand(child, argument))

                Expect.equal (finish (engine.NewSession(before).DemandValue(parent, argument))) -10 "initial ordered result"

                let second = finish (engine.NewSession(after).Demand(child, argument))
                Expect.notEqual first.Hash second.Hash "hashes bind values to dependency keys"

                Expect.equal (finish (engine.NewSession(after).DemandValue(parent, argument))) 10 "dependent observes exchange"
            }

            test "validation does not compute a missing or changed rule" {
                let textInput = Input.define "text" Hasher.string

                let rule =
                    Rule.derived "length" (Retention.Count 64) Hasher.int (fun (_: int) ->
                        computed {
                            let! text = input textInput.Key
                            return text.Value.Length
                        })

                use engine = new Engine ()
                let first = Snapshot.Empty.Set (textInput, "old")
                let arg = 0
                let coldSession = engine.NewSession first
                Expect.isNone (finish (coldSession.Validate (rule, arg))) "a cold probe is unknown"
                Expect.equal (engine.RunsOf rule) 0 "a probe cannot compute"
                let original = finish (coldSession.Demand (rule, arg))

                Expect.equal
                    (finish (engine.NewSession(first).Validate(rule, arg))
                     |> Option.map _.Hash)
                    (Some original.Hash)
                    "warm validation"

                let changed = first.Set (textInput, "changed")
                let changedSession = engine.NewSession changed

                Expect.isNone (finish (changedSession.Validate (rule, arg))) "changed input requires computation"
                Expect.equal (engine.RunsOf rule) 1 "neither validation executes the body"

                Expect.equal (finish (changedSession.DemandValue (rule, arg))) 7 "the same session can compute after an unknown validation"

                Expect.isNone (finish (engine.NewSession(Snapshot.Empty).Validate(rule, arg))) "a missing input requires computation"

                Expect.equal (engine.RunsOf rule) 2 "missing-input validation starts no body"

                Expect.equal (finish (engine.NewSession(first).Demand(rule, arg))).Hash original.Hash "undo finds its old trace"

                Expect.equal (engine.RunsOf rule) 2 "undo does not recompute"
            }

            test "validation reads completed session claims after memo eviction" {
                use engine = new Engine (oneWorker)
                let textInput = Input.define "text" Hasher.string

                let rule =
                    Rule.derived "evicted-claim" (Retention.Count 1) Hasher.int (fun (_: int) ->
                        computed {
                            let! text = input textInput.Key
                            return text.Value.Length
                        })

                let session = engine.NewSession (Snapshot.Empty.Set (textInput, "old"))
                let argument = 0
                let expected = finish (session.Demand (rule, argument))
                engine.Clear ()

                Expect.equal
                    (finish (session.Validate (rule, argument))
                     |> Option.map _.Hash)
                    (Some expected.Hash)
                    "completed claims survive memo eviction"

                Expect.equal (engine.RunsOf rule) 1 "validation reuses the claim"
            }

            testTask "a computing demand retries a validation-only claim that returns unknown" {
                use engine = new Engine ({ oneWorker with StepsPerSlice = 1 })
                let textInput = Input.define "text" Hasher.string

                let chain =
                    Rule.derivedRec "validation-claim" (Retention.Count 64) Hasher.int (fun self argument ->
                        computed {
                            if argument = 0 then
                                let! text = input textInput.Key
                                return text.Value.Length
                            else
                                let! value = demandValue self (argument - 1)
                                return value + 1
                        })

                let argument = 20
                let original = Snapshot.Empty.Set (textInput, "old")
                let! _ = engine.NewSession(original).DemandValue(chain, argument)
                engine.ResetStats ()
                let session = engine.NewSession (original.Set (textInput, "changed"))
                let validation = session.Validate (chain, argument)
                let demanded = session.DemandValue (chain, argument)
                let! completed = Task.WhenAny (demanded :> Task, Task.Delay 10000)
                Expect.isTrue (obj.ReferenceEquals (completed, demanded)) "an unknown validation releases its claim"
                let! validated = validation
                let! value = demanded
                Expect.isNone validated "the changed trace requires computation"
                Expect.equal value 27 "the waiting demand computes against the changed snapshot"
                Expect.equal (engine.RunsOf chain) 21 "each body starts once"
            }

            testTask "validation shares an in-flight computing claim" {
                use engine = new Engine (oneWorker)
                let textInput = Input.define "text" Hasher.string

                let started =
                    TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

                let release =
                    TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

                let rule =
                    Rule.derived "in-flight-validation" (Retention.Count 64) Hasher.int (fun (_: int) ->
                        computed {
                            let! text = input textInput.Key

                            if text.Value = "changed" then
                                started.TrySetResult () |> ignore
                                let! _ = release.Task
                                return text.Value.Length
                            else
                                return text.Value.Length
                        })

                let argument = 0
                let original = Snapshot.Empty.Set (textInput, "old")
                let! _ = engine.NewSession(original).DemandValue(rule, argument)
                let session = engine.NewSession (original.Set (textInput, "changed"))
                let demanded = session.Demand (rule, argument)
                do! started.Task
                let validation = session.Validate (rule, argument)
                release.TrySetResult () |> ignore
                let! (expected: NodeRef<int>) = demanded
                let! (actual: NodeRef<int> option) = validation

                Expect.equal (actual |> Option.map _.Hash) (Some expected.Hash) "the computing claim supplies the validated value"

                Expect.equal (engine.RunsOf rule) 2 "validation does not start a third body"
            }

            testTask "validation and computation report a cross-fiber cycle" {
                use engine = new Engine ({ oneWorker with StepsPerSlice = 1 })
                let textInput = Input.define "cycle-mode" Hasher.string
                let rules = Array.zeroCreate<Rule<int, int>> 2

                rules[0] <- Rule.derived "validated-cycle" (Retention.Count 64) Hasher.int (fun argument -> demandValue rules[1] argument)

                rules[1] <-
                    Rule.derived "computed-cycle" (Retention.Count 64) Hasher.int (fun argument ->
                        computed {
                            let! text = input textInput.Key

                            if text.Value = "old" then
                                return 0
                            else
                                return! demandValue rules[0] argument
                        })

                let argument = 0
                let original = Snapshot.Empty.Set (textInput, "old")
                let! _ = engine.NewSession(original).DemandValue(rules[0], argument)
                let release = new ManualResetEventSlim (false)
                use _release = asyncDispose release

                let started =
                    TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

                let blocker =
                    Rule.derived "validation-cycle-blocker" (Retention.Count 64) Hasher.int (fun (_: int) ->
                        computed {
                            started.TrySetResult () |> ignore

                            if not (release.Wait 10000) then
                                failwith "test did not release the worker"

                            return ()
                        })

                let blocked =
                    Task.Run (Func<Task>(fun () -> engine.NewSession(Snapshot.Empty).DemandValue(blocker, argument) :> Task))

                do! started.Task
                let session = engine.NewSession (original.Set (textInput, "changed"))
                let validation = session.Validate (rules[0], argument)
                let computation = session.DemandValue (rules[1], argument)
                release.Set ()
                do! blocked
                let all = Task.WhenAll [| validation :> Task; computation :> Task |]
                let! completed = Task.WhenAny (all, Task.Delay 10000)
                Expect.isTrue (obj.ReferenceEquals (completed, all)) "a mixed validation/computation cycle cannot hang"
                Expect.throwsT<CycleDetected> (fun () -> finish validation |> ignore) "validation observes the cycle"
                Expect.throwsT<CycleDetected> (fun () -> finish computation |> ignore) "computation observes the cycle"
            }

            test "eviction bounds retention and preserves demand results" {
                use engine = new Engine (oneWorker)

                let rule =
                    Rule.derived "double" (Retention.Count 4) Hasher.int (fun value -> Computed.ret (value * 2))

                for i in 0..19 do
                    Expect.equal (finish (engine.NewSession(Snapshot.Empty).DemandValue(rule, i))) (i * 2) "demand result"

                    Expect.isLessThanOrEqual (engine.RetainedOf rule).Nodes 4 "retention limit"

                Expect.isGreaterThan engine.Evictions 0L "nodes were evicted"

                Expect.equal (finish (engine.NewSession(Snapshot.Empty).DemandValue(rule, 0))) 0 "an evicted result recomputes"
            }

            test "a deep cold chain and its validation use the heap stack" {
                use engine = new Engine ({ oneWorker with StepsPerSlice = 128 })
                let leaf = Input.define "chain-leaf" Hasher.int
                let unrelated = Input.define "unrelated" Hasher.int

                let rule =
                    Rule.derivedRec "chain" (Retention.Count 25000) Hasher.int (fun self arg ->
                        computed {
                            if arg = 0 then
                                let! value = input leaf.Key
                                return value.Value
                            else
                                let! previous = demandValue self (arg - 1)
                                return previous + 1
                        })

                let arg = 20000
                let snapshot = Snapshot.Empty.Set (leaf, 0)
                Expect.equal (finish (engine.NewSession(snapshot).DemandValue(rule, arg))) 20000 "deep evaluation"
                engine.ResetStats ()
                let dirty = snapshot.Set (unrelated, 1)

                Expect.equal
                    (finish (engine.NewSession(dirty).Validate(rule, arg))
                     |> Option.map _.Value)
                    (Some 20000)
                    "deep validation"

                Expect.equal engine.Runs 0 "validation computes nothing"
                Expect.equal engine.Validations (arg + 1) "the changed tier requires a deep trace walk"
            }

            testTask "forks finish with one worker and deduplicate shared nodes" {
                use engine = new Engine (oneWorker)

                let shared =
                    Rule.derived "shared" (Retention.Count 64) Hasher.int (fun (_: int) -> Computed.ret 42)

                let session = engine.NewSession Snapshot.Empty

                let work =
                    session.Run (Computed.traverseParallel (fun _ -> demandValue shared 0) [ 0..31 ])

                let! completed = Task.WhenAny (work :> Task, Task.Delay 10000)
                Expect.isTrue (obj.ReferenceEquals (completed, work)) "forks cannot hold worker capacity while waiting"
                let! values = work
                Expect.all values ((=) 42) "shared demand results"
                Expect.equal (engine.RunsOf shared) 1 "one body execution per session"
            }

            testTask "a fork demanding its parent reports a cycle" {
                use engine = new Engine (oneWorker)

                let rule =
                    Rule.derivedRec "parent-cycle" (Retention.Count 64) Hasher.int (fun self arg ->
                        computed {
                            let! values = Computed.traverseParallel (fun _ -> demandValue self arg) [ 0 ]
                            return values[0] + 1
                        })

                let work = engine.NewSession(Snapshot.Empty).DemandValue(rule, 0)
                let! completed = Task.WhenAny (work :> Task, Task.Delay 10000)
                Expect.isTrue (obj.ReferenceEquals (completed, work)) "a parent/child cycle cannot hang"
                Expect.throwsT<CycleDetected> (fun () -> finish work |> ignore) "cycle diagnostic"
            }

            testTask "two fibers waiting on each other report a cycle" {
                use engine = new Engine (oneWorker)

                let barrier =
                    TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

                let mutable started = 0
                let rules = Array.zeroCreate<Rule<int, int>> 2

                for i in 0..1 do
                    rules[i] <-
                        Rule.derived $"peer-{i}" (Retention.Count 64) Hasher.int (fun arg ->
                            computed {
                                if Interlocked.Increment (&started) = 2 then
                                    barrier.TrySetResult () |> ignore

                                let! _ = barrier.Task
                                return! demandValue rules[1 - i] arg
                            })

                let work =
                    engine.NewSession(Snapshot.Empty).Run(Computed.traverseParallel (fun i -> demandValue rules[i] 0) [ 0; 1 ])

                let! completed = Task.WhenAny (work :> Task, Task.Delay 10000)
                Expect.isTrue (obj.ReferenceEquals (completed, work)) "cross-fiber cycle cannot hang"
                Expect.throwsT<CycleDetected> (fun () -> finish work |> ignore) "cycle diagnostic"
            }

            testTask "foreground work precedes queued background work" {
                use engine = new Engine (oneWorker)
                let release = new ManualResetEventSlim (false)
                use _release = asyncDispose release

                let started =
                    TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

                let blocker =
                    Rule.derived "blocker" (Retention.Count 64) Hasher.int (fun (_: int) ->
                        computed {
                            started.TrySetResult () |> ignore

                            if not (release.Wait 10000) then
                                failwith "test did not release the worker"

                            return ()
                        })

                let order = ResizeArray<string>()

                let record =
                    Rule.derived "record" (Retention.Count 64) Hasher.string (fun arg ->
                        computed {
                            lock order (fun () -> order.Add arg)
                            return ()
                        })

                let blocked =
                    Task.Run (Func<Task>(fun () -> engine.NewSession(Snapshot.Empty).DemandValue(blocker, 0) :> Task))

                do! started.Task

                let background =
                    engine.NewSession(Snapshot.Empty, priority = Priority.Background).DemandValue(record, "background")

                let foreground =
                    engine.NewSession(Snapshot.Empty, priority = Priority.Foreground).DemandValue(record, "foreground")

                release.Set ()
                do! Task.WhenAll [| blocked; background :> Task; foreground :> Task |]
                Expect.sequenceEqual order [ "foreground"; "background" ] "priority then FIFO"
            }

            testTask "cancellation retains completed children and a later session retries" {
                use engine = new Engine (oneWorker)
                let cancellation = new CancellationTokenSource ()
                use _cancellation = asyncDispose cancellation

                let started =
                    TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

                let release =
                    TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

                let child =
                    Rule.derived "completed-child" (Retention.Count 64) Hasher.int (fun (_: int) -> Computed.ret 42)

                let parent =
                    Rule.derived "cancelled-parent" (Retention.Count 64) Hasher.int (fun arg ->
                        computed {
                            let! value = demandValue child arg
                            started.TrySetResult () |> ignore
                            let! _ = release.Task
                            return value
                        })

                let work =
                    engine.NewSession(Snapshot.Empty, cancellation = cancellation.Token).DemandValue(parent, 0)

                do! started.Task
                cancellation.Cancel ()
                let! completed = Task.WhenAny (work :> Task, Task.Delay 10000)
                Expect.isTrue (obj.ReferenceEquals (completed, work)) "cancelled demand terminates"
                Expect.throwsT<TaskCanceledException> (fun () -> finish work |> ignore) "cancellation is observable"
                release.TrySetResult () |> ignore
                let! value = engine.NewSession(Snapshot.Empty).DemandValue(parent, 0)
                Expect.equal value 42 "retry completes"
                Expect.equal (engine.RunsOf child) 1 "completed child was retained"
            }

            test "failed claims can retry within the same session" {
                use engine = new Engine (oneWorker)
                let mutable first = true

                let rule =
                    Rule.derived "retry" (Retention.Count 64) Hasher.int (fun (_: int) ->
                        computed {
                            if first then
                                first <- false
                                failwith "first attempt"

                            return 42
                        })

                let session = engine.NewSession Snapshot.Empty

                Expect.throwsT<System.Exception> (fun () -> finish (session.DemandValue (rule, 0)) |> ignore) "initial failure"

                Expect.equal (finish (session.DemandValue (rule, 0))) 42 "claim is released"
                Expect.equal (engine.RunsOf rule) 2 "failed body starts are counted"
            }
        ]
