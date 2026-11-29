module Ranvier.Dag.AotSmoke.Program

open System
open Ranvier.Dag

[<Sealed>]
type PackageId(id: int, label: string) =
    member _.Id = id
    member _.Label = label

    static member Hasher: IHasher<PackageId> =
        Hasher.nullable (Hasher.contramap (fun (p: PackageId) -> p.Id) Hasher.int)

let check (condition: bool) (message: string) =
    if not condition then
        Console.Error.WriteLine ("AOT check failed: " + message)
        exit 1

[<EntryPoint>]
let main _ =
    let srcInput = Input.define "source.fs" Hasher.string
    let flagsInput = Input.defineWithDurability InputDurability.High "flags" Hasher.int

    let reqHasher: IHasher<PackageId * int> = Hasher.tuple2 PackageId.Hasher Hasher.int

    let lexRule =
        Rule.derived "aot-lex" Retention.WhileReferenced Hasher.int (fun offset ->
            dag {
                let! src = inputValue srcInput.Key
                return src.Length + offset
            })

    let surfaceRule =
        Rule.firewall "aot-surface" (Retention.Count 16) reqHasher Hasher.int (fun (_pkg, offset) ->
            dag {
                let! len = demandValue lexRule offset
                let! flags = inputValue flagsInput.Key
                return (len / 2) + flags
            })

    let bundleRule =
        Rule.derivedWeighted "aot-bundle" 64L Hasher.int (fun (arr: int[]) -> int64 (max 1 arr.Length)) (fun count ->
            dag {
                let items = [ for i in 0 .. count - 1 -> PackageId (i, "pkg"), i ]
                return! Computed.traverseParallel (demandValue surfaceRule) items
            })

    use engine =
        new Engine (
            { EngineOptions.Default with
                Workers = 4
            }
        )

    let builder = SnapshotBuilder ()
    builder.Set (srcInput, "abcd")
    builder.Set (flagsInput, 10)
    let s1 = builder.ToSnapshot ()

    let res1 = engine.NewSession(s1).DemandValueSync(bundleRule, 4)
    check (res1.Length = 4 && res1[0] = 12 && res1[3] = 13) "initial parallel AOT evaluation"

    let s2 = s1.Set (srcInput, "abcde")
    engine.ResetStats ()
    let validated = engine.NewSession(s1).ValidateSync(bundleRule, 4)
    check validated.IsSome "warm non-computing validation"
    check (engine.Runs = 0) "ValidateSync ran zero bodies"

    let res2 = engine.NewSession(s2).DemandValueSync(bundleRule, 4)
    check (res2[0] = 12 && res2[1] = 13) "incremental AOT update"
    engine.Collect ()
    engine.Evict bundleRule
    check ((engine.RetainedOf bundleRule).Nodes = 0) "eviction under NativeAOT"

    Console.WriteLine "Ranvier.Dag NativeAOT smoke checks passed."
    0
