module Ranvier.Dag.Tests.ParallelAndPropertyTests

open System
open System.Threading
open Expecto
open Ranvier.Dag

type private NodeSpec =
    {
        Deps: int[]
        Inputs: string[]
        FirewallMod: int option
        Dynamic: bool
        Parallel: bool
    }

let private textScore (s: string) =
    let mutable acc = 17

    for c in s do
        acc <- acc * 31 + int c

    acc &&& 0x7FFFFFFF

let private evalOracle (nodes: NodeSpec[]) (inputs: Map<string, string>) (nodeIdx: int) (arg: int) : int =
    let memo = System.Collections.Generic.Dictionary<struct (int * int), int>()

    let rec go i a =
        match memo.TryGetValue (struct (i, a)) with
        | true, v -> v
        | _ ->
            let spec = nodes[i]
            let mutable sum = a * 7 + i * 13

            for inp in spec.Inputs do
                sum <- sum + textScore inputs[inp]

            let chosenDeps =
                if spec.Dynamic && spec.Deps.Length > 0 then
                    let pick = (sum &&& 0x7FFFFFFF) % spec.Deps.Length
                    [| spec.Deps[pick] |]
                else
                    spec.Deps

            for d in chosenDeps do
                sum <- sum + go d ((a + 1) % 3)

            let finalVal =
                match spec.FirewallMod with
                | Some m -> ((sum % m) + m) % m
                | None -> sum

            memo[struct (i, a)] <- finalVal
            finalVal

    go nodeIdx arg

let private snapshotInputOf (name: string) =
    let tier =
        if name.StartsWith "hi_" then
            InputDurability.High
        else
            InputDurability.Low

    Input.defineWithDurability tier name Hasher.string

let private buildSnapshot (inputs: Map<string, string>) : Snapshot =
    let mutable s = Snapshot.Empty

    for KeyValue (k, v) in inputs do
        s <- s.Set (snapshotInputOf k, v)

    s

let private buildRules (nodes: NodeSpec[]) : Rule<int, int>[] =
    let rules = Array.zeroCreate<Rule<int, int>> nodes.Length

    for i = 0 to nodes.Length - 1 do
        let idx = i
        let spec = nodes[idx]

        let body (arg: int) : Computed<int> =
            computed {
                let mutable sum = arg * 7 + idx * 13

                for inp in spec.Inputs do
                    let bound = snapshotInputOf inp
                    let! r = input bound.Key
                    sum <- sum + textScore r.Value

                let chosenDeps =
                    if spec.Dynamic && spec.Deps.Length > 0 then
                        let pick = (sum &&& 0x7FFFFFFF) % spec.Deps.Length
                        [| spec.Deps[pick] |]
                    else
                        spec.Deps

                if spec.Parallel && chosenDeps.Length > 1 then
                    let! vals =
                        Computed.traverseArrayParallel (fun d -> demandValue rules[d] ((arg + 1) % 3)) chosenDeps

                    let mutable total = sum

                    for v in vals do
                        total <- total + v

                    return
                        match spec.FirewallMod with
                        | Some m -> ((total % m) + m) % m
                        | None -> total
                else
                    let! vals =
                        Computed.traverseArray (fun d -> demandValue rules[d] ((arg + 1) % 3)) chosenDeps

                    let mutable total = sum

                    for v in vals do
                        total <- total + v

                    return
                        match spec.FirewallMod with
                        | Some m -> ((total % m) + m) % m
                        | None -> total
            }

        rules[idx] <-
            match spec.FirewallMod with
            | Some _ -> Rule.firewall $"node-{idx}" (Retention.Count 32) Hasher.int Hasher.int body
            | None -> Rule.derived $"node-{idx}" (Retention.Count 32) Hasher.int body

    rules

let tests =
    testList
        "Parallel Execution, Determinism, and Differential Oracle"
        [
            test "randomized differential oracle matches across single-worker, 8-worker, edits, undo, and Validate" {
                for seed in 1..40 do
                    let rng = Random (seed * 7919)
                    let inputNames = [| "i0"; "i1"; "i2"; "hi_sdk"; "hi_flags" |]
                    let nodeCount = 6 + rng.Next 8

                    let specs =
                        Array.init nodeCount (fun i ->
                            let depCount = if i = 0 then 0 else rng.Next (min i 4 + 1)

                            let deps =
                                [| for _ in 1..depCount -> rng.Next i |]
                                |> Array.distinct

                            let inCount = rng.Next 3

                            let ins =
                                [| for _ in 1..inCount -> inputNames[rng.Next inputNames.Length] |]
                                |> Array.distinct

                            let fw = if rng.Next 3 = 0 then Some (2 + rng.Next 5) else None

                            {
                                Deps = deps
                                Inputs = ins
                                FirewallMod = fw
                                Dynamic = rng.Next 3 = 0
                                Parallel = rng.Next 2 = 0
                            })

                    let rules = buildRules specs

                    use eng1 =
                        new Engine (
                            { EngineOptions.Default with
                                Workers = 1
                                MaxEntriesPerNode = 4
                            }
                        )

                    use eng8 =
                        new Engine (
                            { EngineOptions.Default with
                                Workers = 8
                                MaxEntriesPerNode = 4
                            }
                        )

                    let mutable curMap =
                        inputNames
                        |> Array.mapi (fun idx k -> k, $"val_{seed}_{idx}")
                        |> Map.ofArray

                    let history = ResizeArray<Map<string, string>>()
                    history.Add curMap

                    for step in 0..8 do
                        if step > 0 then
                            if step % 4 = 0 && history.Count >= 2 then
                                curMap <- history[history.Count - 2]
                            else
                                let k = inputNames[rng.Next inputNames.Length]
                                curMap <- curMap.Add (k, $"edit_{seed}_{step}_{rng.Next 5}")
                                history.Add curMap

                        let snap = buildSnapshot curMap
                        let s1 = eng1.NewSession snap
                        let s8 = eng8.NewSession snap

                        for n = 0 to nodeCount - 1 do
                            for arg in 0..1 do
                                let expected = evalOracle specs curMap n arg
                                let actual1 = s1.DemandValueSync (rules[n], arg)
                                let actual8 = s8.DemandValueSync (rules[n], arg)
                                Expect.equal actual1 expected $"seed={seed} step={step} node={n} arg={arg} (W=1)"
                                Expect.equal actual8 expected $"seed={seed} step={step} node={n} arg={arg} (W=8)"

                        let v8 = eng8.NewSession snap
                        let runsBefore = eng8.Runs

                        for n = 0 to nodeCount - 1 do
                            let validated = v8.ValidateSync (rules[n], 0)
                            Expect.equal (validated |> Option.map _.Value) (Some (evalOracle specs curMap n 0)) "warm validate"

                        Expect.equal eng8.Runs runsBefore "ValidateSync never executes bodies"
            }

            test "multi-core traverseParallel achieves true concurrent worker overlap and single-flight deduplication" {
                use engine =
                    new Engine (
                        { EngineOptions.Default with
                            Workers = 4
                        }
                    )

                let mutable inFlight = 0
                let mutable peakInFlight = 0
                use gate = new ManualResetEventSlim (false)

                let shared =
                    Rule.derived "shared-dep" (Retention.Count 16) Hasher.int (fun (x: int) ->
                        computed {
                            Thread.SpinWait 2000
                            return x * 10
                        })

                let branchRule =
                    Rule.derived "parallel-branch" (Retention.Count 32) Hasher.int (fun (idx: int) ->
                        computed {
                            let cur = Interlocked.Increment (&inFlight)
                            let mutable prev = Volatile.Read (&peakInFlight)

                            while cur > prev
                                  && Interlocked.CompareExchange (&peakInFlight, cur, prev)
                                     <> prev do
                                prev <- Volatile.Read (&peakInFlight)

                            if cur >= 2 then
                                gate.Set ()

                            gate.Wait 250 |> ignore
                            Interlocked.Decrement (&inFlight) |> ignore
                            let! baseVal = demandValue shared (idx % 2)
                            return baseVal + idx
                        })

                let session = engine.NewSession Snapshot.Empty

                let values =
                    session.RunSync (Computed.traverseParallel (demandValue branchRule) [ 0..7 ])

                Expect.equal values [| 0; 11; 2; 13; 4; 15; 6; 17 |] "ordered parallel results"
                Expect.isGreaterThanOrEqual peakInFlight 2 "branches ran concurrently across worker threads"
                Expect.equal (engine.RunsOf shared) 2 "shared dependency deduplicated across concurrent workers"
            }

            test "applicative let! ... and! ... syntax executes independent demands in parallel" {
                use engine =
                    new Engine (
                        { EngineOptions.Default with
                            Workers = 4
                        }
                    )

                let kA = Input.define "a" Hasher.int
                let kB = Input.define "b" Hasher.int

                let rA =
                    Rule.derived "rA" (Retention.Count 8) Hasher.unit (fun () -> inputValue kA.Key |> Computed.map ((*) 2))

                let rB =
                    Rule.derived "rB" (Retention.Count 8) Hasher.unit (fun () -> inputValue kB.Key |> Computed.map ((+) 5))

                let combined =
                    Rule.derived "combined-and" (Retention.Count 8) Hasher.unit (fun () ->
                        dag {
                            let! a = demandValue rA ()
                            and! b = demandValue rB ()
                            return a + b
                        })

                let snap = Snapshot.Empty.Set(kA, 10).Set(kB, 3)
                Expect.equal (engine.NewSession(snap).DemandValueSync(combined, ())) 28 "let! ... and! ... result"
            }

            test "DeterminismCheck.Raise and Report surface impure rules and dependency drift" {
                let mutable rogueCounter = 0

                let impure =
                    Rule.firewall "impure-counter" (Retention.Count 8) Hasher.int Hasher.int (fun (_: int) ->
                        computed {
                            rogueCounter <- rogueCounter + 1
                            return rogueCounter
                        })

                use engine = new Engine ()
                Expect.equal (engine.NewSession(Snapshot.Empty).DemandValueSync(impure, 0)) 1 "initial run"

                engine.DeterminismCheck <- DeterminismCheck.Raise

                Expect.throwsT<NondeterministicRule>
                    (fun () ->
                        engine.NewSession(Snapshot.Empty).DemandValueSync(impure, 0)
                        |> ignore)
                    "Raise throws NondeterministicRule"

                let reports = ResizeArray<DeterminismReport>()
                engine.DeterminismCheck <- DeterminismCheck.Report (fun r -> lock reports (fun () -> reports.Add r))
                Expect.equal (engine.NewSession(Snapshot.Empty).DemandValueSync(impure, 0)) 1 "Report returns remembered value"
                Expect.equal reports.Count 1 "callback received 1 report"
                Expect.equal reports[0].Op "impure-counter" "report names offending rule"
                Expect.equal engine.Violations 2 "both violations counted"
            }

            test "a firewall stops propagation when its coarse value is unchanged" {
                let src = Input.define "i0" Hasher.string

                let leaf =
                    Rule.derived "fw-leaf" (Retention.Count 16) Hasher.int (fun (_: int) ->
                        computed {
                            let! s = inputValue src.Key
                            return s.Length
                        })

                let coarse =
                    Rule.firewall "fw-coarse" (Retention.Count 16) Hasher.int Hasher.int (fun (arg: int) ->
                        computed {
                            let! len = demandValue leaf arg
                            return len % 2
                        })

                let top =
                    Rule.derived "fw-top" (Retention.Count 16) Hasher.int (fun (arg: int) ->
                        computed {
                            let! parity = demandValue coarse arg
                            return parity * 100
                        })

                use engine = new Engine ()
                let s1 = Snapshot.Empty.Set (src, "ab")
                let s2 = Snapshot.Empty.Set (src, "abcd")

                let r1 = engine.NewSession(s1).DemandSync(top, 0)
                Expect.equal r1.Value 0 "even length"
                engine.ResetStats ()

                let r2 = engine.NewSession(s2).DemandSync(top, 0)
                Expect.equal r2.Value 0 "still even length"
                Expect.equal (engine.RunsOf leaf) 1 "leaf reran"
                Expect.equal (engine.RunsOf coarse) 1 "firewall reran to inspect new parity"
                Expect.equal (engine.RunsOf top) 0 "node above firewall was spared recomputation"
                Expect.equal r1.Hash r2.Hash "top hash unchanged"
            }
        ]
