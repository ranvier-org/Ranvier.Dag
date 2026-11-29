module Ranvier.Dag.Tests.SnapshotTests

open System.Threading.Tasks
open Expecto
open Ranvier.Dag

let private finish (work: Task<'T>) =
    work.GetAwaiter().GetResult()

let tests =
    testList
        "Snapshots and Bound SnapshotInputs"
        [
            test "input identity includes its name, value type and durability tier, and equivalent keys alias" {
                let textInput = Input.define "shared" Hasher.string
                let countKey = Input<int> "shared"

                let stableCountInput =
                    Input.defineWithDurability InputDurability.High "shared" Hasher.int

                let snapshot =
                    Snapshot.Empty.Set(textInput, "text").Set(countKey, Hash.ofInt 7, 7).Set(stableCountInput, 8)

                use engine = new Engine ()

                let rule =
                    Rule.derived "typed-inputs" (Retention.Count 64) Hasher.int (fun (_: int) ->
                        computed {
                            let! text = input (Input<string> "shared")
                            let! count = input countKey
                            let! stableCount = input (Input<int>("shared", InputDurability.High))

                            return
                                {|
                                    Text = text.Value
                                    Count = count.Value
                                    StableCount = stableCount.Value
                                |}
                        })

                Expect.equal snapshot.Count 3 "same-name inputs with different types or tiers coexist"

                Expect.equal
                    (snapshot.TryFind (Input<string> "shared")
                     |> ValueOption.map _.Value)
                    (ValueSome "text")
                    "independently constructed equivalent keys find the same input"

                Expect.equal
                    (finish (engine.NewSession(snapshot).DemandValue(rule, 0)))
                    {|
                        Text = "text"
                        Count = 7
                        StableCount = 8
                    |}
                    "demands retain their value types"

                let removed = snapshot.Remove textInput
                Expect.equal (removed.TryFind textInput) ValueNone "removal addresses the typed key"

                Expect.equal
                    (removed.TryFind countKey
                     |> ValueOption.map _.Value)
                    (ValueSome 7)
                    "removal preserves a different value type"
            }

            test "setting an input with the same hash and a different value replaces it" {
                let key = Input<int> "count"
                let hash = Hash.ofInt 0
                let original = Snapshot.Empty.Set (key, hash, 1)
                let updated = original.Set (key, hash, 2)

                Expect.equal (original.TryFind key) (ValueSome { Hash = hash; Value = 1 }) "old snapshot retains its value"

                Expect.equal (updated.TryFind key) (ValueSome { Hash = hash; Value = 2 }) "updated snapshot has the new value"
            }

            test "a snapshot builder can keep editing after publishing" {
                let builder = SnapshotBuilder ()
                let countKey = Input<int> "shared"
                let textInput = Input.define "shared" Hasher.string
                let hash = Hash.ofInt 0

                Expect.equal (builder.TryFind countKey) ValueNone "a new builder has no inputs"
                builder.Set (countKey, hash, 1)
                builder.Set (textInput, "text")
                let small = builder.ToSnapshot ()

                for i in 1..127 do
                    builder.Set (Input.define $"extra-{i}" Hasher.int, i)

                let large = builder.ToSnapshot ()
                builder.Set (Input<int> "shared", hash, 2)
                let edited = builder.ToSnapshot ()

                Expect.equal small.Count 2 "later additions leave the published array alone"
                Expect.equal large.Count 129 "the builder publishes large snapshots"
                Expect.equal edited.Count 129 "replacing an equivalent key keeps the count"

                Expect.equal (builder.TryFind countKey) (ValueSome { Hash = hash; Value = 2 }) "the builder sees the latest value"

                Expect.equal (small.TryFind countKey) (ValueSome { Hash = hash; Value = 1 }) "the array retains its value"

                Expect.equal (large.TryFind countKey) (ValueSome { Hash = hash; Value = 1 }) "the dictionary retains its value"

                Expect.equal (edited.TryFind countKey) (ValueSome { Hash = hash; Value = 2 }) "a changed value can share the same hash"

                Expect.equal
                    (edited.TryFind textInput
                     |> ValueOption.map _.Value)
                    (ValueSome "text")
                    "same-name typed keys coexist"
            }

            test "snapshot edits preserve typed inputs across the 128-entry cutover" {
                let keys = Array.init 128 (fun i -> Input<int> $"input-{i}")
                let otherType = Input.define "input-0" Hasher.string
                let equivalent = Input<int> "input-0"
                let extra = Input.define "extra" Hasher.int

                let small =
                    keys
                    |> Array.indexed
                    |> Array.fold (fun (snapshot: Snapshot) (i, key) -> snapshot.Set (key, Hash.ofInt i, i)) Snapshot.Empty

                let large = small.Set (otherType, "text")
                let changed = large.Set (equivalent, Hash.ofInt 0, 999)
                let larger = changed.Set (extra, 1)
                let trimmed = larger.Remove extra
                let shrunk = trimmed.Remove otherType
                let regrown = shrunk.Set (otherType, "new text")

                Expect.equal
                    [
                        small.Count
                        large.Count
                        changed.Count
                        larger.Count
                        trimmed.Count
                        shrunk.Count
                        regrown.Count
                    ]
                    [ 128; 129; 129; 130; 129; 128; 129 ]
                    "only inserting or removing a distinct key changes the count"

                for i in 0 .. keys.Length - 1 do
                    let before = ValueSome { Hash = Hash.ofInt i; Value = i }

                    let after =
                        ValueSome
                            {
                                Hash = Hash.ofInt i
                                Value = if i = 0 then 999 else i
                            }

                    Expect.equal (small.TryFind keys[i]) before "the original array retains its values"
                    Expect.equal (large.TryFind keys[i]) before "promotion preserves every input"
                    Expect.equal (shrunk.TryFind keys[i]) after "demotion preserves the replacement"
                    Expect.equal (regrown.TryFind keys[i]) after "promotion works after a removal"

                Expect.equal (large.TryFind otherType |> ValueOption.map _.Value) (ValueSome "text") "typed keys coexist"

                Expect.equal (trimmed.TryFind extra) ValueNone "removal works while the snapshot stays large"
                Expect.equal (shrunk.TryFind otherType) ValueNone "removal works across the cutover"

                Expect.equal
                    (regrown.TryFind otherType
                     |> ValueOption.map _.Value)
                    (ValueSome "new text")
                    "an input can be reinserted"
            }

            test "snapshot builders publish independent revisions for the tiers they change" {
                let stable = Input.defineWithDurability InputDurability.High "stable" Hasher.int
                let volatileInput = Input.define "volatile" Hasher.int
                let first = SnapshotBuilder ()
                first.Set (stable, 1)
                first.Set (volatileInput, 0)

                let other = SnapshotBuilder ()
                other.Set (stable, 2)
                use engine = new Engine ()

                let reader =
                    Rule.derived "read-stable" (Retention.Count 4) Hasher.unit (fun () -> input stable.Key)

                let initial = first.ToSnapshot ()
                let cold = finish (engine.NewSession(initial).DemandValue(reader, ()))
                Expect.equal cold.Value 1 "the initial publication is observed"

                engine.ResetStats ()
                first.Set (volatileInput, 1)
                let unchanged = finish (engine.NewSession(first.ToSnapshot ()).Validate(reader, ()))

                Expect.equal
                    (unchanged
                     |> Option.map (fun result -> result.Value.Value))
                    (Some 1)
                    "the other tier is reusable"

                Expect.equal engine.Validations 0 "publishing preserves the untouched tier revision"

                Expect.isNone (finish (engine.NewSession(other.ToSnapshot ()).Validate(reader, ()))) "another builder has its own revision"

                first.Set (stable, 3)

                Expect.isNone (finish (engine.NewSession(first.ToSnapshot ()).Validate(reader, ()))) "a later write changes the tier revision"
            }
        ]
