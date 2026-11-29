namespace Ranvier.Dag

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Numerics

[<Sealed>]
type internal FnHasher<'T>(fn: 'T -> Hash) =
    interface IHasher<'T> with
        member _.Hash(value: 'T) = fn value

module internal HasherTags =
    let unitTag = Op.define "structural-unit"
    let boolTag = Op.define "structural-bool"
    let charTag = Op.define "structural-char"
    let int32Tag = Op.define "structural-int32"
    let int64Tag = Op.define "structural-int64"
    let nativeintTag = Op.define "structural-nativeint"
    let unativeintTag = Op.define "structural-unativeint"
    let byteTag = Op.define "structural-byte"
    let sbyteTag = Op.define "structural-sbyte"
    let int16Tag = Op.define "structural-int16"
    let uint16Tag = Op.define "structural-uint16"
    let uint32Tag = Op.define "structural-uint32"
    let uint64Tag = Op.define "structural-uint64"
    let singleTag = Op.define "structural-single"
    let doubleTag = Op.define "structural-double"
    let decimalTag = Op.define "structural-decimal"
    let bigintTag = Op.define "structural-bigint"
    let guidTag = Op.define "structural-guid"
    let timeSpanTag = Op.define "structural-timespan"
    let dateTimeOffsetTag = Op.define "structural-datetimeoffset"
    let stringTag = Op.define "structural-string"
    let nullTag = Op.define "structural-null"
    let hashTag = Op.define "structural-hash"
    let bytesTag = Op.define "structural-bytes"
    let recordTag = Op.define "structural-record"
    let tupleTag = Op.define "structural-tuple"
    let unionTag = Op.define "structural-union"
    let sequenceTag = Op.define "structural-sequence"
    let setTag = Op.define "structural-set"
    let mapTag = Op.define "structural-map"
    let argumentTag = Op.define "structural-argument"
    let enumTag = Op.define "structural-enum"

    let nullHash = Hash.deriveArray nullTag [||]
    let unitHash = Hash.deriveArray unitTag [||]

    let inline scalar (tag: OpTag) (lo: uint64) =
        Hash.derive1 tag (Hash (lo, 0UL))

    let decimalHash (value: decimal) : Hash =
        let words = Decimal.GetBits value

        let inline pair (lo: int) (hi: int) =
            uint64 (uint32 lo) ||| (uint64 (uint32 hi) <<< 32)

        Hash.derive1 decimalTag (Hash (pair words[0] words[1], pair words[2] words[3]))

    let guidHash (value: Guid) : Hash =
        let bytes = stackBytes 16
        value.TryWriteBytes (bytes) |> ignore
        Hash.derive1 guidTag (Hash.ofBytes (Span.op_Implicit bytes))

/// <summary>
/// Low-level domain-separated primitives for generated and hand-written record, tuple, union, and span hashers.
/// </summary>
[<RequireQualifiedAccess>]
module StructuralPrimitives =
    open HasherTags

    /// <summary>The canonical digest representing a <c>null</c> reference or uninitialized <c>ImmutableArray</c>.</summary>
    let nullDigest: Hash = nullHash

    /// <summary>Combines an ordered span of field digests into a record digest.</summary>
    let recordSpan (fields: ReadOnlySpan<Hash>) : Hash =
        Hash.deriveSpan recordTag fields

    /// <summary>Combines an ordered array of field digests into a record digest.</summary>
    let recordArray (fields: Hash[]) : Hash =
        Hash.deriveArray recordTag fields

    /// <summary>Derives a 1-field record digest.</summary>
    let record1 (f0: Hash) : Hash =
        Hash.derive1 recordTag f0

    /// <summary>Derives a 2-field record digest.</summary>
    let record2 (f0: Hash) (f1: Hash) : Hash =
        Hash.derive2 recordTag f0 f1

    /// <summary>Combines an ordered span of element digests into a tuple digest.</summary>
    let tupleSpan (elements: ReadOnlySpan<Hash>) : Hash =
        Hash.deriveSpan tupleTag elements

    /// <summary>Combines an ordered array of element digests into a tuple digest.</summary>
    let tupleArray (elements: Hash[]) : Hash =
        Hash.deriveArray tupleTag elements

    /// <summary>Derives a payload-free union case digest from its 0-based case <paramref name="tag"/>.</summary>
    let unionCase0 (tag: int) : Hash =
        Hash.derive1 unionTag (Hash (uint64 tag, 0UL))

    /// <summary>Derives a 1-field union case digest from its 0-based case <paramref name="tag"/> and payload digest.</summary>
    let unionCase1 (tag: int) (f0: Hash) : Hash =
        Hash.derive2 unionTag (Hash (uint64 tag, 0UL)) f0

    /// <summary>Derives a 2-field union case digest from its 0-based case <paramref name="tag"/> and ordered payload digests.</summary>
    let unionCase2 (tag: int) (f0: Hash) (f1: Hash) : Hash =
        let buf: Hash[] = [| Hash (uint64 tag, 0UL); f0; f1 |]
        Hash.deriveArray unionTag buf

    /// <summary>Derives a multi-field union case digest from its 0-based case <paramref name="tag"/> and payload digests.</summary>
    let unionCaseSpan (tag: int) (fields: ReadOnlySpan<Hash>) : Hash =
        let arr = Array.zeroCreate<Hash>(1 + fields.Length)
        arr[0] <- Hash (uint64 tag, 0UL)

        for i = 0 to fields.Length - 1 do
            arr[i + 1] <- fields[i]

        Hash.deriveArray unionTag arr

    /// <summary>Derives a multi-field union case digest from its 0-based case <paramref name="tag"/> and payload array.</summary>
    let unionCaseArray (tag: int) (fields: Hash[]) : Hash =
        unionCaseSpan tag (ReadOnlySpan<Hash>(fields))

    /// <summary>Combines an ordered span of element digests into a sequence digest.</summary>
    let sequenceSpan (elements: ReadOnlySpan<Hash>) : Hash =
        Hash.deriveSpan sequenceTag elements

    /// <summary>Hashes a <see cref="T:System.ReadOnlySpan`1"/> directly in an indexed loop without heap allocation up to 16 elements.</summary>
    let hashSpan (elem: IHasher<'T>) (items: ReadOnlySpan<'T>) : Hash =
        if items.Length = 0 then
            Hash.deriveSpan sequenceTag ReadOnlySpan<Hash>.Empty
        elif items.Length = 1 then
            Hash.derive1 sequenceTag (elem.Hash items[0])
        elif items.Length = 2 then
            Hash.derive2 sequenceTag (elem.Hash items[0]) (elem.Hash items[1])
        else
            let out = Array.zeroCreate<Hash> items.Length

            for i = 0 to items.Length - 1 do
                out[i] <- elem.Hash items[i]

            Hash.deriveArray sequenceTag out

/// <summary>
/// Typed scalar, measure-generic, enum, option, product, union, and collection combinators producing immutable
/// <see cref="T:Ranvier.Dag.IHasher`1"/> instances.
/// </summary>
[<RequireQualifiedAccess>]
module Hasher =
    open HasherTags

    /// <summary>Adapts a function <c>'T -&gt; Hash</c> into an <see cref="T:Ranvier.Dag.IHasher`1"/>.</summary>
    let ofFn (fn: 'T -> Hash) : IHasher<'T> =
        FnHasher<'T>(fn) :> IHasher<'T>

    /// <summary>Projects <typeparamref name="B"/> to <typeparamref name="A"/> before hashing with <paramref name="hasher"/>.</summary>
    let contramap (project: 'B -> 'A) (hasher: IHasher<'A>) : IHasher<'B> =
        ofFn (fun b -> hasher.Hash (project b))

    /// <summary>
    /// Guards a reference-type hasher so <c>null</c> hashes to <see cref="P:Ranvier.Dag.StructuralPrimitives.nullDigest"/>
    /// before reading the value, keeping <c>null</c> distinct from every empty or default instance.
    /// </summary>
    let nullable (inner: IHasher<'T>) : IHasher<'T> =
        ofFn (fun v ->
            if obj.ReferenceEquals (box v, null) then
                nullHash
            else
                inner.Hash v)

    /// <summary>Constructs a recursive <see cref="T:Ranvier.Dag.IHasher`1"/> via lazy knot-tying.</summary>
    let rec' (build: IHasher<'T> -> IHasher<'T>) : IHasher<'T> =
        let mutable resolved: IHasher<'T> = Unchecked.defaultof<IHasher<'T>>
        let proxy = ofFn (fun v -> resolved.Hash v)
        resolved <- build proxy
        resolved

    /// <summary>Hashes <c>unit</c>.</summary>
    let unit: IHasher<unit> = ofFn (fun () -> unitHash)

    /// <summary>Hashes a <c>bool</c>.</summary>
    let bool: IHasher<bool> = ofFn (fun v -> scalar boolTag (if v then 1UL else 0UL))

    /// <summary>Hashes a UTF-16 <c>char</c>.</summary>
    let char: IHasher<char> = ofFn (fun v -> scalar charTag (Operators.uint64 v))

    /// <summary>Hashes an unsigned 8-bit integer.</summary>
    let byte: IHasher<byte> = ofFn (fun v -> scalar byteTag (Operators.uint64 v))

    /// <summary>Hashes a signed 8-bit integer.</summary>
    let sbyte: IHasher<sbyte> = ofFn (fun v -> scalar sbyteTag (Operators.uint64 v))

    /// <summary>Hashes a signed 16-bit integer.</summary>
    let int16: IHasher<int16> = ofFn (fun v -> scalar int16Tag (Operators.uint64 v))

    /// <summary>Hashes an unsigned 16-bit integer.</summary>
    let uint16: IHasher<uint16> = ofFn (fun v -> scalar uint16Tag (Operators.uint64 v))

    /// <summary>Hashes a signed 32-bit integer.</summary>
    let int: IHasher<int> = ofFn (fun v -> scalar int32Tag (Operators.uint64 v))

    /// <summary>Hashes a unit-of-measure 32-bit signed integer <c>int&lt;'u&gt;</c>.</summary>
    let intM<[<Measure>] 'u> : IHasher<int<'u>> =
        ofFn (fun (v: int<'u>) -> scalar int32Tag (Operators.uint64 (Operators.int v)))

    /// <summary>Hashes an unsigned 32-bit integer.</summary>
    let uint32: IHasher<uint32> = ofFn (fun v -> scalar uint32Tag (Operators.uint64 v))

    /// <summary>Hashes a signed 64-bit integer.</summary>
    let int64: IHasher<int64> = ofFn (fun v -> scalar int64Tag (Operators.uint64 v))

    /// <summary>Hashes a unit-of-measure 64-bit signed integer <c>int64&lt;'u&gt;</c>.</summary>
    let int64M<[<Measure>] 'u> : IHasher<int64<'u>> =
        ofFn (fun (v: int64<'u>) -> scalar int64Tag (Operators.uint64 (Operators.int64 v)))

    /// <summary>Hashes an unsigned 64-bit integer.</summary>
    let uint64: IHasher<uint64> = ofFn (fun v -> scalar uint64Tag v)

    /// <summary>Hashes a signed pointer-sized integer.</summary>
    let nativeint: IHasher<nativeint> =
        ofFn (fun v -> scalar nativeintTag (Operators.uint64 (Operators.int64 v)))

    /// <summary>Hashes an unsigned pointer-sized integer.</summary>
    let unativeint: IHasher<unativeint> =
        ofFn (fun v -> scalar unativeintTag (Operators.uint64 v))

    /// <summary>Hashes a 32-bit IEEE 754 float by exact bit pattern (<c>0.0f</c> and <c>-0.0f</c> differ, as do NaN payloads).</summary>
    let single: IHasher<single> =
        ofFn (fun v -> scalar singleTag (Operators.uint64 (BitConverter.SingleToUInt32Bits v)))

    /// <summary>Hashes a unit-of-measure 32-bit float <c>float32&lt;'u&gt;</c> by IEEE 754 bit pattern.</summary>
    let singleM<[<Measure>] 'u> : IHasher<float32<'u>> =
        ofFn (fun (v: float32<'u>) -> scalar singleTag (Operators.uint64 (BitConverter.SingleToUInt32Bits (Operators.float32 v))))

    /// <summary>Hashes a 64-bit IEEE 754 float by exact bit pattern (<c>0.0</c> and <c>-0.0</c> differ, as do NaN payloads).</summary>
    let double: IHasher<double> =
        ofFn (fun v -> scalar doubleTag (BitConverter.DoubleToUInt64Bits v))

    /// <summary>Alias of <see cref="P:Ranvier.Dag.Hasher.double"/>.</summary>
    let float: IHasher<float> = double

    /// <summary>Hashes a unit-of-measure 64-bit float <c>float&lt;'u&gt;</c> by IEEE 754 bit pattern.</summary>
    let floatM<[<Measure>] 'u> : IHasher<float<'u>> =
        ofFn (fun (v: float<'u>) -> scalar doubleTag (BitConverter.DoubleToUInt64Bits (Operators.float v)))

    /// <summary>Hashes a <c>decimal</c> by all four <c>Decimal.GetBits</c> words (<c>1.0m</c> and <c>1.00m</c> differ).</summary>
    let decimal: IHasher<decimal> = ofFn decimalHash

    /// <summary>Hashes a unit-of-measure <c>decimal&lt;'u&gt;</c> preserving scale.</summary>
    let decimalM<[<Measure>] 'u> : IHasher<decimal<'u>> =
        ofFn (fun (v: decimal<'u>) -> decimalHash (Operators.decimal v))

    /// <summary>Hashes an arbitrary-precision <c>bigint</c> by its minimal two's-complement byte representation.</summary>
    let bigint: IHasher<bigint> =
        ofFn (fun (v: BigInteger) -> Hash.derive1 bigintTag (Hash.ofBytes (ReadOnlySpan<byte>(v.ToByteArray ()))))

    /// <summary>Hashes a <c>Guid</c>.</summary>
    let guid: IHasher<Guid> = ofFn guidHash

    /// <summary>Hashes a <c>TimeSpan</c> by ticks.</summary>
    let timeSpan: IHasher<TimeSpan> =
        ofFn (fun (v: TimeSpan) -> scalar timeSpanTag (Operators.uint64 v.Ticks))

    /// <summary>Hashes a <c>DateTimeOffset</c> by ticks and offset.</summary>
    let dateTimeOffset: IHasher<DateTimeOffset> =
        ofFn (fun (v: DateTimeOffset) ->
            Hash.derive2 dateTimeOffsetTag (Hash (Operators.uint64 v.Ticks, 0UL)) (Hash (Operators.uint64 v.Offset.Ticks, 0UL)))

    /// <summary>Hashes a UTF-16 <c>string</c>, guarding <c>null</c> apart from <c>""</c>.</summary>
    let string: IHasher<string> =
        ofFn (fun s ->
            if isNull s then
                nullHash
            else
                Hash.derive1 stringTag (Hash.ofString s))

    /// <summary>Hashes a <c>byte[]</c>, guarding <c>null</c> apart from <c>[||]</c>.</summary>
    let bytes: IHasher<byte[]> =
        ofFn (fun b ->
            if isNull b then
                nullHash
            else
                Hash.derive1 bytesTag (Hash.ofBytes (ReadOnlySpan<byte>(b))))

    /// <summary>Hashes an existing <see cref="Hash"/> value with domain separation.</summary>
    let hash: IHasher<Hash> = ofFn (fun h -> Hash.derive1 hashTag h)

    /// <summary>
    /// Hashes an <see cref="T:Ranvier.Dag.Input`1"/> key by its typed input identity, guarding <c>null</c>.
    /// </summary>
    let input<'T> : IHasher<Input<'T>> =
        nullable (ofFn (fun (k: Input<'T>) -> Hash.derive1 argumentTag k.Key.Hash))

    /// <summary>
    /// Hashes a <see cref="T:Ranvier.Dag.SnapshotInput`1"/> by its underlying <see cref="T:Ranvier.Dag.Input`1"/> key identity.
    /// </summary>
    let snapshotInput<'T> : IHasher<SnapshotInput<'T>> =
        nullable (ofFn (fun (s: SnapshotInput<'T>) -> Hash.derive1 argumentTag s.Key.Key.Hash))

    /// <summary>
    /// Hashes a <see cref="T:Ranvier.Dag.NodeRef`1"/> by combining its demanded <see cref="T:Ranvier.Dag.NodeKey"/> and
    /// observed result digest, so equal result digests from distinct nodes hash apart while <c>null</c> is guarded.
    /// </summary>
    let nodeRef<'T> : IHasher<NodeRef<'T>> =
        nullable (ofFn (fun (r: NodeRef<'T>) -> Hash.derive1 argumentTag (DepIdentity.edgeHash r.Dep)))

    /// <summary>Derives an enum digest from an <c>int32</c> underlying value.</summary>
    let enumOfInt32 (raw: int) : Hash =
        Hash.derive1 enumTag (scalar int32Tag (Operators.uint64 raw))

    /// <summary>Derives an enum digest from an <c>int64</c> underlying value.</summary>
    let enumOfInt64 (raw: int64) : Hash =
        Hash.derive1 enumTag (scalar int64Tag (Operators.uint64 raw))

    /// <summary>Derives an enum digest from a <c>uint64</c> underlying value.</summary>
    let enumOfUInt64 (raw: uint64) : Hash =
        Hash.derive1 enumTag (scalar uint64Tag raw)

    /// <summary>Derives an enum digest from a <c>byte</c> underlying value.</summary>
    let enumOfByte (raw: byte) : Hash =
        Hash.derive1 enumTag (scalar byteTag (Operators.uint64 raw))

    /// <summary>Hashes an <c>int32</c>-backed enum by its underlying value.</summary>
    let inline enumInt32<'E when 'E: enum<int>> : IHasher<'E> =
        ofFn (fun (e: 'E) -> enumOfInt32 (LanguagePrimitives.EnumToValue e))

    /// <summary>Hashes an <c>int64</c>-backed enum by its underlying value.</summary>
    let inline enumInt64<'E when 'E: enum<int64>> : IHasher<'E> =
        ofFn (fun (e: 'E) -> enumOfInt64 (LanguagePrimitives.EnumToValue e))

    /// <summary>Hashes a <c>uint64</c>-backed enum by its underlying value.</summary>
    let inline enumUInt64<'E when 'E: enum<uint64>> : IHasher<'E> =
        ofFn (fun (e: 'E) -> enumOfUInt64 (LanguagePrimitives.EnumToValue e))

    /// <summary>Hashes a <c>byte</c>-backed enum by its underlying value.</summary>
    let inline enumByte<'E when 'E: enum<byte>> : IHasher<'E> =
        ofFn (fun (e: 'E) -> enumOfByte (LanguagePrimitives.EnumToValue e))

    /// <summary>
    /// Hashes an F# <c>option</c> by matching cases before applying <paramref name="inner"/>, preserving <c>None</c>
    /// (represented at runtime as <c>null</c>) distinct from <c>Some null</c> and <c>Some ""</c>.
    /// </summary>
    let option (inner: IHasher<'T>) : IHasher<'T option> =
        let noneHash = StructuralPrimitives.unionCase0 0

        ofFn (function
            | None -> noneHash
            | Some x -> StructuralPrimitives.unionCase1 1 (inner.Hash x))

    /// <summary>Hashes an F# <c>voption</c> by matching cases before applying <paramref name="inner"/>.</summary>
    let voption (inner: IHasher<'T>) : IHasher<'T voption> =
        let noneHash = StructuralPrimitives.unionCase0 0

        ofFn (function
            | ValueNone -> noneHash
            | ValueSome x -> StructuralPrimitives.unionCase1 1 (inner.Hash x))

    /// <summary>Hashes an F# <c>Result&lt;'T, 'E&gt;</c>.</summary>
    let result (ok: IHasher<'T>) (err: IHasher<'E>) : IHasher<Result<'T, 'E>> =
        ofFn (function
            | Ok x -> StructuralPrimitives.unionCase1 0 (ok.Hash x)
            | Error e -> StructuralPrimitives.unionCase1 1 (err.Hash e))

    /// <summary>Hashes an F# <c>Choice&lt;'A, 'B&gt;</c>.</summary>
    let choice2 (c1: IHasher<'A>) (c2: IHasher<'B>) : IHasher<Choice<'A, 'B>> =
        ofFn (function
            | Choice1Of2 a -> StructuralPrimitives.unionCase1 0 (c1.Hash a)
            | Choice2Of2 b -> StructuralPrimitives.unionCase1 1 (c2.Hash b))

    /// <summary>Hashes an F# <c>Choice&lt;'A, 'B, 'C&gt;</c>.</summary>
    let choice3 (c1: IHasher<'A>) (c2: IHasher<'B>) (c3: IHasher<'C>) : IHasher<Choice<'A, 'B, 'C>> =
        ofFn (function
            | Choice1Of3 a -> StructuralPrimitives.unionCase1 0 (c1.Hash a)
            | Choice2Of3 b -> StructuralPrimitives.unionCase1 1 (c2.Hash b)
            | Choice3Of3 c -> StructuralPrimitives.unionCase1 2 (c3.Hash c))

    /// <summary>Hashes a reference 2-tuple <c>'A * 'B</c>.</summary>
    let tuple2 (h1: IHasher<'A>) (h2: IHasher<'B>) : IHasher<'A * 'B> =
        nullable (ofFn (fun (a, b) -> Hash.derive2 tupleTag (h1.Hash a) (h2.Hash b)))

    /// <summary>Hashes a reference 3-tuple <c>'A * 'B * 'C</c>.</summary>
    let tuple3 (h1: IHasher<'A>) (h2: IHasher<'B>) (h3: IHasher<'C>) : IHasher<'A * 'B * 'C> =
        nullable (ofFn (fun (a, b, c) -> Hash.deriveArray tupleTag [| h1.Hash a; h2.Hash b; h3.Hash c |]))

    /// <summary>Hashes a reference 4-tuple <c>'A * 'B * 'C * 'D</c>.</summary>
    let tuple4 (h1: IHasher<'A>) (h2: IHasher<'B>) (h3: IHasher<'C>) (h4: IHasher<'D>) : IHasher<'A * 'B * 'C * 'D> =
        nullable (ofFn (fun (a, b, c, d) -> Hash.deriveArray tupleTag [| h1.Hash a; h2.Hash b; h3.Hash c; h4.Hash d |]))

    /// <summary>Hashes a reference 5-tuple.</summary>
    let tuple5 (h1: IHasher<'A>) (h2: IHasher<'B>) (h3: IHasher<'C>) (h4: IHasher<'D>) (h5: IHasher<'E>) : IHasher<'A * 'B * 'C * 'D * 'E> =
        nullable (ofFn (fun (a, b, c, d, e) -> Hash.deriveArray tupleTag [| h1.Hash a; h2.Hash b; h3.Hash c; h4.Hash d; h5.Hash e |]))

    /// <summary>Hashes a struct 2-tuple <c>struct ('A * 'B)</c>.</summary>
    let structTuple2 (h1: IHasher<'A>) (h2: IHasher<'B>) : IHasher<struct ('A * 'B)> =
        ofFn (fun (struct (a, b)) -> Hash.derive2 tupleTag (h1.Hash a) (h2.Hash b))

    /// <summary>Hashes a struct 3-tuple <c>struct ('A * 'B * 'C)</c>.</summary>
    let structTuple3 (h1: IHasher<'A>) (h2: IHasher<'B>) (h3: IHasher<'C>) : IHasher<struct ('A * 'B * 'C)> =
        ofFn (fun (struct (a, b, c)) -> Hash.deriveArray tupleTag [| h1.Hash a; h2.Hash b; h3.Hash c |])

    /// <summary>Hashes a struct 4-tuple <c>struct ('A * 'B * 'C * 'D)</c>.</summary>
    let structTuple4 (h1: IHasher<'A>) (h2: IHasher<'B>) (h3: IHasher<'C>) (h4: IHasher<'D>) : IHasher<struct ('A * 'B * 'C * 'D)> =
        ofFn (fun (struct (a, b, c, d)) -> Hash.deriveArray tupleTag [| h1.Hash a; h2.Hash b; h3.Hash c; h4.Hash d |])

    /// <summary>Hashes a 1-field record, guarding <c>null</c> references.</summary>
    let record1 (f1: 'R -> 'A) (h1: IHasher<'A>) : IHasher<'R> =
        nullable (ofFn (fun r -> StructuralPrimitives.record1 (h1.Hash (f1 r))))

    /// <summary>Hashes a 2-field record, guarding <c>null</c> references.</summary>
    let record2 (f1: 'R -> 'A) (h1: IHasher<'A>) (f2: 'R -> 'B) (h2: IHasher<'B>) : IHasher<'R> =
        nullable (ofFn (fun r -> StructuralPrimitives.record2 (h1.Hash (f1 r)) (h2.Hash (f2 r))))

    /// <summary>Hashes a 3-field record, guarding <c>null</c> references.</summary>
    let record3 (f1: 'R -> 'A) (h1: IHasher<'A>) (f2: 'R -> 'B) (h2: IHasher<'B>) (f3: 'R -> 'C) (h3: IHasher<'C>) : IHasher<'R> =
        nullable (ofFn (fun r -> StructuralPrimitives.recordArray [| h1.Hash (f1 r); h2.Hash (f2 r); h3.Hash (f3 r) |]))

    /// <summary>Hashes a 4-field record, guarding <c>null</c> references.</summary>
    let record4
        (f1: 'R -> 'A)
        (h1: IHasher<'A>)
        (f2: 'R -> 'B)
        (h2: IHasher<'B>)
        (f3: 'R -> 'C)
        (h3: IHasher<'C>)
        (f4: 'R -> 'D)
        (h4: IHasher<'D>)
        : IHasher<'R> =
        nullable (ofFn (fun r -> StructuralPrimitives.recordArray [| h1.Hash (f1 r); h2.Hash (f2 r); h3.Hash (f3 r); h4.Hash (f4 r) |]))

    /// <summary>Hashes a 1D array <c>'T[]</c>, guarding <c>null</c> apart from <c>[||]</c>.</summary>
    let array (elem: IHasher<'T>) : IHasher<'T[]> =
        ofFn (fun arr ->
            if isNull arr then
                nullHash
            else
                StructuralPrimitives.hashSpan elem (ReadOnlySpan<'T>(arr)))

    /// <summary>Hashes an <c>ImmutableArray&lt;'T&gt;</c>, guarding <c>IsDefault</c> as <c>null</c> apart from empty.</summary>
    let immutableArray (elem: IHasher<'T>) : IHasher<ImmutableArray<'T>> =
        ofFn (fun (arr: ImmutableArray<'T>) ->
            if arr.IsDefault then
                nullHash
            else
                StructuralPrimitives.hashSpan elem (arr.AsSpan ()))

    /// <summary>Hashes an F# <c>'T list</c>, guarding uninitialized <c>null</c> apart from <c>[]</c>.</summary>
    let list (elem: IHasher<'T>) : IHasher<'T list> =
        ofFn (fun xs ->
            if obj.ReferenceEquals (box xs, null) then
                nullHash
            else
                let acc = ResizeArray<Hash>()

                for x in xs do
                    acc.Add (elem.Hash x)

                Hash.deriveArray sequenceTag (acc.ToArray ()))

    /// <summary>Hashes a canonical ordered sequence <c>seq&lt;'T&gt;</c>, guarding <c>null</c>.</summary>
    let seq (elem: IHasher<'T>) : IHasher<seq<'T>> =
        ofFn (fun xs ->
            if isNull xs then
                nullHash
            else
                let acc = ResizeArray<Hash>()

                for x in xs do
                    acc.Add (elem.Hash x)

                Hash.deriveArray sequenceTag (acc.ToArray ()))

    /// <summary>Hashes an F# <c>Set&lt;'T&gt;</c> in ascending order, guarding uninitialized <c>null</c> apart from <c>Set.empty</c>.</summary>
    let set (elem: IHasher<'T>) : IHasher<Set<'T>> =
        ofFn (fun (s: Set<'T>) ->
            if obj.ReferenceEquals (box s, null) then
                nullHash
            else
                let out = Array.zeroCreate<Hash> s.Count
                let mutable i = 0

                for x in s do
                    out[i] <- elem.Hash x
                    i <- i + 1

                Hash.deriveArray setTag out)

    /// <summary>Hashes an F# <c>Map&lt;'K, 'V&gt;</c> in ascending key order, distinct from an array of pairs and guarding <c>null</c>.</summary>
    let map (key: IHasher<'K>) (value: IHasher<'V>) : IHasher<Map<'K, 'V>> =
        ofFn (fun (m: Map<'K, 'V>) ->
            if obj.ReferenceEquals (box m, null) then
                nullHash
            else
                let out = Array.zeroCreate<Hash> m.Count
                let mutable i = 0

                for KeyValue (k, v) in m do
                    out[i] <- Hash.derive2 tupleTag (key.Hash k) (value.Hash v)
                    i <- i + 1

                Hash.derive1 mapTag (Hash.deriveArray sequenceTag out))
