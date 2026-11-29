module Ranvier.Dag.Tests.ArgumentTests

open System
open System.Collections.Immutable
open System.Threading.Tasks
open Expecto
open FsCheck
open Ranvier.Dag

[<Measure>]
type slot

type SampleKind =
    | Plain
    | Weighted of int
    | Named of string * int

type Sample =
    {
        Name: string
        Count: int
        Flag: bool
        Tags: string list
        Note: string option
        Kind: SampleKind
        Data: byte[]
        Counts: int[]
    }

type Tree<'T> =
    | Leaf
    | Node of left: Tree<'T> * value: 'T * right: Tree<'T>

type Labelled = { Label: string }

[<Struct>]
type HiddenPath =
    private
        {
            FullPath: string
            Target: string
        }

    static member Of(path, target) =
        { FullPath = path; Target = target }

    static member Hasher: IHasher<HiddenPath> =
        Hasher.ofFn (fun p -> StructuralPrimitives.record2 (Hasher.string.Hash p.FullPath) (Hasher.string.Hash p.Target))

[<Sealed>]
type Keyed(key: int, note: string) =
    member _.Key: int = key
    member _.Note: string = note

    static member Hasher: IHasher<Keyed> =
        Hasher.nullable (Hasher.contramap (fun (k: Keyed) -> k.Key) Hasher.int)

type KeyedPair = { Left: Keyed; Right: Keyed }

let sampleKindHasher: IHasher<SampleKind> =
    Hasher.nullable (
        Hasher.ofFn (function
            | Plain -> StructuralPrimitives.unionCase0 0
            | Weighted w -> StructuralPrimitives.unionCase1 1 (Hasher.int.Hash w)
            | Named (t, w) -> StructuralPrimitives.unionCase2 2 (Hasher.string.Hash t) (Hasher.int.Hash w))
    )

/// CST-generator-style explicit hasher for Sample with direct field reads and full record witness.
let sampleHasher: IHasher<Sample> =
    let tagsH = Hasher.list Hasher.string
    let noteH = Hasher.option Hasher.string
    let countsH = Hasher.array Hasher.int

    Hasher.nullable (
        Hasher.ofFn (fun (s: Sample) ->
            StructuralPrimitives.recordArray
                [|
                    Hasher.string.Hash s.Name
                    Hasher.int.Hash s.Count
                    Hasher.bool.Hash s.Flag
                    tagsH.Hash s.Tags
                    noteH.Hash s.Note
                    sampleKindHasher.Hash s.Kind
                    Hasher.bytes.Hash s.Data
                    countsH.Hash s.Counts
                |])
    )

let treeHasher (elem: IHasher<'T>) : IHasher<Tree<'T>> =
    Hasher.rec' (fun self ->
        let leafHash = StructuralPrimitives.unionCase0 0

        Hasher.nullable (
            Hasher.ofFn (function
                | Leaf -> leafHash
                | Node (l, v, r) -> StructuralPrimitives.unionCaseArray 1 [| self.Hash l; elem.Hash v; self.Hash r |])
        ))

let private textGen = Gen.elements [ null; ""; "a"; "b"; "ab" ]

let private bytesGen =
    Gen.elements [ null; [||]; [| 0uy |]; [| 1uy |]; [| 0uy; 1uy |] ]

let private countsGen = Gen.elements [ null; [||]; [| 0 |]; [| 1 |]; [| 0; 1 |] ]

let private sampleGen =
    gen {
        let! name = textGen
        let! count = Gen.choose (-1, 2)
        let! flag = Gen.elements [ true; false ]
        let! tagCount = Gen.choose (0, 2)
        let! tags = Gen.listOfLength tagCount textGen
        let! note = Gen.optionOf textGen

        let! kind =
            Gen.oneof
                [
                    Gen.constant Plain
                    Gen.map Weighted (Gen.choose (0, 2))
                    Gen.map2 (fun text weight -> Named (text, weight)) textGen (Gen.choose (0, 2))
                ]

        let! data = bytesGen
        let! counts = countsGen

        return
            {
                Name = name
                Count = count
                Flag = flag
                Tags = tags
                Note = note
                Kind = kind
                Data = data
                Counts = counts
            }
    }

type SampleArbs =
    static member Sample() : Arbitrary<Sample> =
        Arb.fromGen sampleGen

let private sampleConfig =
    { FsCheckConfig.defaultConfig with
        maxTest = 1500
        arbitrary = [ typeof<SampleArbs> ]
    }

let private copy (text: string) =
    match text with
    | null -> null
    | text -> String (text.ToCharArray ())

let private copyArray (values: 'T[]) =
    match values with
    | null -> null
    | values -> Array.copy values

let private rebuilt (sample: Sample) =
    {
        Name = copy sample.Name
        Count = sample.Count
        Flag = sample.Flag
        Tags = sample.Tags |> List.map copy
        Note = sample.Note |> Option.map copy
        Kind =
            match sample.Kind with
            | Named (text, weight) -> Named (copy text, weight)
            | kind -> kind
        Data = copyArray sample.Data
        Counts = copyArray sample.Counts
    }

let private finish (work: Task<'T>) =
    work.GetAwaiter().GetResult()

let tests =
    testList
        "Arguments and IHasher Combinators"
        [
            testPropertyWithConfig sampleConfig "equal structural values have equal hashes"
            <| fun (sample: Sample) -> Expect.equal (sampleHasher.Hash (rebuilt sample)) (sampleHasher.Hash sample) "rebuilt value"

            testPropertyWithConfig sampleConfig "composed IHasher digests are equal exactly when values are equal"
            <| fun (a: Sample) (b: Sample) -> Expect.equal (sampleHasher.Hash a = sampleHasher.Hash b) (a = b) "structural bijectivity"

            test "IHasher marker supports heterogeneous storage of typed hashers" {
                let table: IHasher[] =
                    [| Hasher.int :> IHasher; Hasher.string :> IHasher; sampleHasher :> IHasher |]

                Expect.equal table.Length 3 "heterogeneous storage"
                let strH = table[1] :?> IHasher<string>
                Expect.equal (strH.Hash "abc") (Hasher.string.Hash "abc") "downcast invokes same policy"
            }

            test "hashers separate values that share a flattened encoding" {
                let listStr = Hasher.list Hasher.string
                let optStr = Hasher.option Hasher.string
                let tupStr = Hasher.tuple2 Hasher.string Hasher.string
                let setStr = Hasher.set Hasher.string

                Expect.notEqual (listStr.Hash [ "ab"; "c" ]) (listStr.Hash [ "a"; "bc" ]) "element boundaries"
                Expect.notEqual (listStr.Hash [ "" ]) (listStr.Hash []) "an empty element"
                Expect.notEqual (optStr.Hash (Some "")) (optStr.Hash None) "an empty option payload"
                Expect.notEqual (tupStr.Hash ("a", "")) (tupStr.Hash ("", "a")) "tuple order"
                Expect.notEqual (setStr.Hash (Set.ofList [ "a" ])) (setStr.Hash (Set.ofList [ "a"; "b" ])) "set membership"
                Expect.notEqual (sampleKindHasher.Hash (Weighted 0)) (sampleKindHasher.Hash Plain) "union cases"

                Expect.notEqual
                    (HiddenPath.Hasher.Hash (HiddenPath.Of ("a", "clr")))
                    (HiddenPath.Hasher.Hash (HiddenPath.Of ("a", "js")))
                    "private struct records"

                Expect.equal
                    (HiddenPath.Hasher.Hash (HiddenPath.Of ("a", "clr")))
                    (HiddenPath.Hasher.Hash (HiddenPath.Of (copy "a", copy "clr")))
                    "equal private struct records"
            }

            test "null hashes apart from every empty or default value, and None hashes apart from Some null" {
                let intArrH = Hasher.array Hasher.int
                let intListH = Hasher.list Hasher.int
                let intSetH = Hasher.set Hasher.int
                let lblH = Hasher.record1 (fun (l: Labelled) -> l.Label) Hasher.string
                let optStrH = Hasher.option Hasher.string
                let listStrH = Hasher.list Hasher.string

                Expect.notEqual (Hasher.string.Hash null) (Hasher.string.Hash "") "string"
                Expect.notEqual (Hasher.bytes.Hash null) (Hasher.bytes.Hash [||]) "byte array"
                Expect.notEqual (intArrH.Hash null) (intArrH.Hash [||]) "array"
                Expect.notEqual (intListH.Hash Unchecked.defaultof<int list>) (intListH.Hash []) "list"
                Expect.notEqual (intSetH.Hash Unchecked.defaultof<Set<int>>) (intSetH.Hash Set.empty) "set"
                Expect.notEqual (lblH.Hash Unchecked.defaultof<Labelled>) (lblH.Hash { Label = null }) "record"
                Expect.notEqual (sampleKindHasher.Hash Unchecked.defaultof<SampleKind>) (sampleKindHasher.Hash Plain) "union"
                Expect.notEqual (optStrH.Hash (Some null)) (optStrH.Hash None) "Some null apart from None"
                Expect.notEqual (listStrH.Hash [ null ]) (listStrH.Hash [ "" ]) "nested null"
                Expect.equal (Hasher.bytes.Hash null) (Hasher.bytes.Hash null) "null has one hash per type"
            }

            test "a rule demanded with null and then an empty array runs once for each" {
                let rule =
                    Rule.derived "null-or-empty" (Retention.Count 64) Hasher.bytes (fun (bytes: byte[]) ->
                        Computed.ret (if isNull bytes then 1 else 2))

                use engine = new Engine ()

                let results =
                    [
                        for bytes in [ null; [||]; null; [||] ] -> finish (engine.NewSession(Snapshot.Empty).DemandValue(rule, bytes))
                    ]

                Expect.equal results [ 1; 2; 1; 2 ] "null and empty address different nodes"
                Expect.equal (engine.RunsOf rule) 2 "each argument runs once"
            }

            test "an input set from null to an empty array invalidates its readers" {
                let bytesInput = Input.define "bytes" Hasher.bytes

                let rule =
                    Rule.derived "null-input" (Retention.Count 64) Hasher.int (fun (_: int) ->
                        computed {
                            let! bytes = input bytesInput.Key
                            return if isNull bytes.Value then 1 else 2
                        })

                use engine = new Engine ()
                let empty = Snapshot.Empty.Set (bytesInput, (null: byte[]))

                let demandOver (snapshot: Snapshot) =
                    finish (engine.NewSession(snapshot).DemandValue(rule, 0))

                Expect.equal (demandOver empty) 1 "null input"
                Expect.equal (demandOver (empty.Set (bytesInput, [||]))) 2 "empty input"
                Expect.equal (engine.RunsOf rule) 2 "the changed input hash invalidates the reader"
            }

            test "integers, measured scalars, floats, decimals, bigints, enums, spans, immutable arrays, maps, and recursive trees hash accurately" {
                Expect.equal (Hasher.byte.Hash 7uy) (Hasher.byte.Hash 7uy) "byte equal"
                Expect.notEqual (Hasher.byte.Hash 7uy) (Hasher.byte.Hash 8uy) "byte distinct"
                Expect.notEqual (Hasher.sbyte.Hash -1y) (Hasher.sbyte.Hash 1y) "sbyte"
                Expect.notEqual (Hasher.int16.Hash -1s) (Hasher.int16.Hash 1s) "int16"
                Expect.notEqual (Hasher.uint16.Hash 0us) (Hasher.uint16.Hash UInt16.MaxValue) "uint16"
                Expect.notEqual (Hasher.uint32.Hash 0u) (Hasher.uint32.Hash UInt32.MaxValue) "uint32"
                Expect.notEqual (Hasher.uint64.Hash 0UL) (Hasher.uint64.Hash UInt64.MaxValue) "uint64"

                let choiceH = Hasher.choice2 Hasher.byte Hasher.int
                Expect.notEqual (choiceH.Hash (Choice1Of2 1uy)) (choiceH.Hash (Choice2Of2 1)) "Choice<byte, int>"

                Expect.equal (Hasher.floatM<slot>.Hash 1.5<slot>) (Hasher.double.Hash 1.5) "measured float"
                Expect.equal (Hasher.intM<slot>.Hash 42<slot>) (Hasher.int.Hash 42) "measured int"

                Expect.notEqual (Hasher.double.Hash 0.0) (Hasher.double.Hash -0.0) "double signed zeros"
                Expect.notEqual (Hasher.single.Hash 0.0f) (Hasher.single.Hash -0.0f) "single signed zeros"

                Expect.notEqual
                    (Hasher.double.Hash (BitConverter.Int64BitsToDouble 0x7FF8000000000001L))
                    (Hasher.double.Hash nan)
                    "double NaN payloads"

                Expect.equal (Hasher.double.Hash nan) (Hasher.double.Hash nan) "same NaN payload"

                Expect.notEqual (Hasher.decimal.Hash 1.0m) (Hasher.decimal.Hash 1.00m) "decimal scale"
                Expect.notEqual (Hasher.bigint.Hash -1I) (Hasher.bigint.Hash 255I) "bigint -1 vs 255"
                Expect.notEqual (Hasher.bigint.Hash (pown 2I 64)) (Hasher.bigint.Hash (pown 2I 64 + 1I)) "bigint > 64 bits"

                Expect.notEqual (Hasher.enumInt32.Hash DayOfWeek.Monday) (Hasher.enumInt32.Hash DayOfWeek.Tuesday) "enum values"

                // Span hashing (matching Vesper BlockM.AsSpan() traversal)
                let rawArr = [| "a"; "b"; "c" |]

                Expect.equal
                    (StructuralPrimitives.hashSpan Hasher.string (ReadOnlySpan<string>(rawArr)))
                    ((Hasher.array Hasher.string).Hash rawArr)
                    "ReadOnlySpan matches array digest"

                // ImmutableArray IsDefault vs Empty
                let immH = Hasher.immutableArray Hasher.string

                Expect.notEqual
                    (immH.Hash Unchecked.defaultof<ImmutableArray<string>>)
                    (immH.Hash ImmutableArray<string>.Empty)
                    "ImmutableArray.IsDefault apart from Empty"

                // Map key order & separation from tuple array
                let mapH = Hasher.map Hasher.string Hasher.int
                let pairArrH = Hasher.array (Hasher.tuple2 Hasher.string Hasher.int)

                Expect.equal
                    (mapH.Hash (Map.ofList [ "a", 1; "b", 2 ]))
                    (mapH.Hash (Map.ofList [ copy "b", 2; copy "a", 1 ]))
                    "Map order independence"

                Expect.notEqual (mapH.Hash (Map.ofList [ "a", 1 ])) (pairArrH.Hash [| "a", 1 |]) "Map apart from array of pairs"

                // Recursive Tree<'T>
                let tH = treeHasher Hasher.int
                Expect.notEqual (tH.Hash (Node (Leaf, 1, Node (Leaf, 2, Leaf)))) (tH.Hash (Node (Leaf, 1, Leaf))) "recursive tree shapes"
            }

            test "two NodeRefs with equal result digests from distinct nodes hash apart" {
                let constDigest = Hash.ofInt 42
                let sameDigestH = Hasher.ofFn (fun (_: int) -> constDigest)

                let nodeA =
                    Rule.firewall "node-a" (Retention.Count 8) Hasher.int sameDigestH (fun x -> Computed.ret x)

                let nodeB =
                    Rule.firewall "node-b" (Retention.Count 8) Hasher.int sameDigestH (fun x -> Computed.ret (x + 100))

                use engine = new Engine ()
                let session = engine.NewSession Snapshot.Empty
                let refA = session.DemandSync (nodeA, 0)
                let refB = session.DemandSync (nodeB, 0)

                Expect.equal refA.Hash refB.Hash "both firewalls produced identical result digest"
                Expect.notEqual (Hasher.nodeRef.Hash refA) (Hasher.nodeRef.Hash refB) "NodeRef hasher includes demanded NodeKey"
            }

            test "a node keyed by a reference runs once per observed result, and edge belongs to creator" {
                let textInput = Input.define "text" Hasher.string

                let length =
                    Rule.firewall "length" (Retention.Count 64) Hasher.int Hasher.int (fun (_: int) ->
                        computed {
                            let! text = input textInput.Key
                            return text.Value.Length
                        })

                let consumer =
                    Rule.derived "scaled-length" (Retention.Count 64) Hasher.nodeRef (fun (len: NodeRef<int>) -> Computed.ret (len.Value * 10))

                let parent =
                    Rule.derived "length-parent" (Retention.Count 64) Hasher.int (fun (_: int) ->
                        computed {
                            let! reference = demand length 0
                            return! demandValue consumer reference
                        })

                use engine = new Engine ()
                let original = Snapshot.Empty.Set (textInput, "abc")
                let sameLength = original.Set (textInput, "xyz")
                let longer = original.Set (textInput, "abcd")

                let demandParent snapshot =
                    finish (engine.NewSession(snapshot).DemandValue(parent, 0))

                Expect.equal (demandParent original) 30 "initial result"
                Expect.equal (demandParent sameLength) 30 "an equal observed result"
                Expect.equal (engine.RunsOf length) 2 "the referenced node reruns on its input edit"
                Expect.equal (engine.RunsOf parent) 1 "the referencing node keeps its trace"
                Expect.equal (engine.RunsOf consumer) 1 "an equal reference addresses the remembered node"
                Expect.equal (demandParent longer) 40 "a changed observed result"
                Expect.equal (engine.RunsOf parent) 2 "the edge to the referenced node invalidates the parent"
                Expect.equal (engine.RunsOf consumer) 2 "a changed reference addresses a new node"
                Expect.equal (demandParent original) 30 "undo"
                Expect.equal (engine.RunsOf parent) 2 "undo validates the parent's earlier trace"
                Expect.equal (engine.RunsOf consumer) 2 "undo reuses the earlier node"

                // Consumer result is a pure function of its NodeRef even on an edited snapshot
                let origRef = finish (engine.NewSession(original).Demand(length, 0))

                Expect.equal
                    (finish (engine.NewSession(longer).Validate(consumer, origRef))
                     |> Option.map _.Value)
                    (Some 30)
                    "consumer validates against edited snapshot when given original reference"
            }

            test "alternating input contents address distinct nodes keyed by the input reference" {
                let imagesInput = Input.define "images" Hasher.string

                let metadata =
                    Rule.derived "images-metadata" (Retention.Count 64) Hasher.nodeRef (fun (images: NodeRef<string>) ->
                        Computed.ret images.Value.Length)

                let contract =
                    Rule.derived "images-contract" (Retention.Count 64) Hasher.int (fun (_: int) ->
                        computed {
                            let! images = input imagesInput.Key
                            return! demandValue metadata images
                        })

                use engine =
                    new Engine (
                        { EngineOptions.Default with
                            MaxEntriesPerNode = 1
                        }
                    )

                let lengths =
                    [
                        for images in [ "a"; "bb"; "a"; "bb" ] ->
                            finish (engine.NewSession(Snapshot.Empty.Set (imagesInput, images)).DemandValue(contract, 0))
                    ]

                Expect.equal lengths [ 1; 2; 1; 2 ] "results"
                Expect.equal (engine.RunsOf contract) 4 "one remembered trace per node"
                Expect.equal (engine.RunsOf metadata) 2 "each input content has its own node"
            }
        ]
