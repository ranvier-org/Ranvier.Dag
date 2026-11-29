namespace Ranvier.Dag

#nowarn "9"

open System
open System.Buffers.Binary
open System.Collections.Generic
open System.IO.Hashing
open System.Runtime.InteropServices
open System.Threading
open Microsoft.FSharp.NativeInterop

[<AutoOpen>]
module internal StackSpan =
    let inline stackBytes (length: int) : Span<byte> =
        Span<byte>(NativePtr.toVoidPtr (NativePtr.stackalloc<byte> length), length)

/// <summary>
/// A 128-bit non-cryptographic content and identity hash computed with xxHash128.
/// </summary>
/// <remarks>
/// Hashes identify rule arguments, external snapshot inputs, dependency edges, and firewall outputs within a single
/// process. Operation tags allocate monotonic per-process identifiers, so hashes are process-local memoization keys
/// rather than a persistent on-disk wire format or cryptographic digest.
/// </remarks>
[<Struct; CustomEquality; CustomComparison>]
type Hash =
    /// <summary>The low 64 bits of the 128-bit digest.</summary>
    val Lo: uint64

    /// <summary>The high 64 bits of the 128-bit digest.</summary>
    val Hi: uint64

    /// <summary>Creates a 128-bit hash from its low and high 64-bit words.</summary>
    new(lo: uint64, hi: uint64) = { Lo = lo; Hi = hi }

    /// <summary>True when both 64-bit words are zero.</summary>
    member h.IsZero = h.Lo = 0UL && h.Hi = 0UL

    /// <summary>An 8-character lowercase hexadecimal prefix suitable for compact diagnostics.</summary>
    member h.Short = h.Lo.ToString("x16").Substring(0, 8)

    /// <summary>Formats the full 128-bit hash as a 32-character lowercase hexadecimal string.</summary>
    override h.ToString() =
        h.Lo.ToString ("x16") + h.Hi.ToString ("x16")

    /// <summary>Tests exact 128-bit equality with another <see cref="Hash"/>.</summary>
    member h.Equals(o: Hash) =
        h.Lo = o.Lo && h.Hi = o.Hi

    /// <inheritdoc />
    override h.Equals(o: obj) =
        match o with
        | :? Hash as x -> h.Equals x
        | _ -> false

    /// <inheritdoc />
    override h.GetHashCode() = int h.Lo

    /// <summary>Compares two 128-bit hashes lexicographically by high word then low word.</summary>
    member h.CompareTo(o: Hash) =
        let c = compare h.Hi o.Hi
        if c <> 0 then c else compare h.Lo o.Lo

    interface IEquatable<Hash> with
        member h.Equals(o: Hash) =
            h.Equals o

    interface IComparable<Hash> with
        member h.CompareTo(o: Hash) =
            h.CompareTo o

    interface IComparable with
        member h.CompareTo(o: obj) =
            match o with
            | :? Hash as x -> h.CompareTo x
            | _ -> invalidArg "o" "Expected a Ranvier.Dag.Hash value."

/// <summary> Equality comparer for <see cref="Hash"/> avoiding interface dispatch overhead in dictionaries. </summary>
[<Sealed>]
type internal HashComparer private () =
    static let instance = HashComparer () :> IEqualityComparer<Hash>
    static member Instance = instance

    interface IEqualityComparer<Hash> with
        member _.Equals(a, b) =
            a.Lo = b.Lo && a.Hi = b.Hi

        member _.GetHashCode(a) = int a.Lo

/// <summary>
/// A unique domain-separation tag Allocated per rule definition or structural primitive.
/// </summary>
/// <remarks>
/// Every call to <see cref="M:Ranvier.Dag.Op.define"/> allocates a distinct tag so two rules with the same display name
/// never share memoized nodes.
/// </remarks>
[<Struct; CustomEquality; CustomComparison>]
type OpTag =
    internal
        {
            Id: int
            Seed: Hash
            Name: string
        }

    /// <summary>The human-readable name supplied when the operation tag was defined.</summary>
    member t.DisplayName = t.Name

    /// <inheritdoc />
    override t.ToString() = t.Name

    /// <summary>Tests whether two operation tags refer to the same definition.</summary>
    member t.Equals(o: OpTag) =
        t.Id = o.Id

    /// <inheritdoc />
    override t.Equals(o: obj) =
        match o with
        | :? OpTag as x -> t.Id = x.Id
        | _ -> false

    /// <inheritdoc />
    override t.GetHashCode() = t.Id

    /// <summary>Compares two operation tags by allocation order.</summary>
    member t.CompareTo(o: OpTag) =
        compare t.Id o.Id

    interface IEquatable<OpTag> with
        member t.Equals(o: OpTag) =
            t.Id = o.Id

    interface IComparable<OpTag> with
        member t.CompareTo(o: OpTag) =
            compare t.Id o.Id

    interface IComparable with
        member t.CompareTo(o: obj) =
            match o with
            | :? OpTag as x -> compare t.Id x.Id
            | _ -> invalidArg "o" "Expected a Ranvier.Dag.OpTag value."

/// <summary>
/// Operations for creating and deriving 128-bit <see cref="Hash"/> values with xxHash128.
/// </summary>
[<RequireQualifiedAccess>]
module Hash =
    /// <summary>The all-zero 128-bit hash.</summary>
    let zero = Hash (0UL, 0UL)

    let inline private finish (bytes: Span<byte>) : Hash =
        let lo = BinaryPrimitives.ReadUInt64LittleEndian (bytes.Slice (0, 8))
        let hi = BinaryPrimitives.ReadUInt64LittleEndian (bytes.Slice (8, 8))
        Hash (lo, hi)

    /// <summary>Computes the 128-bit xxHash128 digest of a read-only byte span.</summary>
    let ofBytes (data: ReadOnlySpan<byte>) : Hash =
        let out = stackBytes 16
        XxHash128.Hash (data, out) |> ignore
        finish out

    /// <summary>Computes the 128-bit xxHash128 digest of a byte array. A <c>null</c> array hashes as empty bytes.</summary>
    let ofByteArray (data: byte[]) : Hash =
        if isNull data then
            ofBytes ReadOnlySpan<byte>.Empty
        else
            ofBytes (ReadOnlySpan<byte>(data))

    /// <summary>Computes the 128-bit xxHash128 digest of a UTF-16 string's raw character bytes.</summary>
    let ofString (text: string) : Hash =
        if isNull text then
            ofBytes ReadOnlySpan<byte>.Empty
        else
            ofBytes (MemoryMarshal.AsBytes (text.AsSpan ()))

    /// <summary>Computes the 128-bit xxHash128 digest of a 64-bit unsigned integer.</summary>
    let ofUInt64 (value: uint64) : Hash =
        let buf = stackBytes 8
        BinaryPrimitives.WriteUInt64LittleEndian (buf, value)
        ofBytes (Span.op_Implicit buf)

    /// <summary>Computes the 128-bit xxHash128 digest of a 64-bit signed integer.</summary>
    let ofInt64 (value: int64) : Hash =
        ofUInt64 (uint64 value)

    /// <summary>Computes the 128-bit xxHash128 digest of a 32-bit signed integer.</summary>
    let ofInt (value: int) : Hash =
        let buf = stackBytes 4
        BinaryPrimitives.WriteInt32LittleEndian (buf, value)
        ofBytes (Span.op_Implicit buf)

    /// <summary>Derives a domain-separated 128-bit hash from <paramref name="tag"/> and one child hash.</summary>
    let derive1 (tag: OpTag) (h1: Hash) : Hash =
        let buf = stackBytes 32
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (0, 8), tag.Seed.Lo)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (8, 8), tag.Seed.Hi)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (16, 8), h1.Lo)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (24, 8), h1.Hi)
        ofBytes (Span.op_Implicit buf)

    /// <summary>Derives a domain-separated 128-bit hash from <paramref name="tag"/> and two ordered child hashes.</summary>
    let derive2 (tag: OpTag) (h1: Hash) (h2: Hash) : Hash =
        let buf = stackBytes 48
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (0, 8), tag.Seed.Lo)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (8, 8), tag.Seed.Hi)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (16, 8), h1.Lo)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (24, 8), h1.Hi)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (32, 8), h2.Lo)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (40, 8), h2.Hi)
        ofBytes (Span.op_Implicit buf)

    /// <summary>Derives a domain-separated 128-bit hash from <paramref name="tag"/> and an ordered span of child hashes.</summary>
    let deriveSpan (tag: OpTag) (inputs: ReadOnlySpan<Hash>) : Hash =
        if inputs.Length = 1 then
            derive1 tag inputs[0]
        elif inputs.Length = 2 then
            derive2 tag inputs[0] inputs[1]
        elif inputs.Length <= 16 then
            let totalBytes = (1 + inputs.Length) * 16
            let buf = stackBytes totalBytes
            BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (0, 8), tag.Seed.Lo)
            BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (8, 8), tag.Seed.Hi)

            for i = 0 to inputs.Length - 1 do
                let offset = (i + 1) * 16
                let h = inputs[i]
                BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (offset, 8), h.Lo)
                BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (offset + 8, 8), h.Hi)

            ofBytes (Span.op_Implicit buf)
        else
            let hasher = XxHash128 ()
            let seedBuf = stackBytes 16
            BinaryPrimitives.WriteUInt64LittleEndian (seedBuf.Slice (0, 8), tag.Seed.Lo)
            BinaryPrimitives.WriteUInt64LittleEndian (seedBuf.Slice (8, 8), tag.Seed.Hi)
            hasher.Append (Span.op_Implicit seedBuf)
            let chunk = stackBytes 256
            let mutable idx = 0

            while idx < inputs.Length do
                let take = min 16 (inputs.Length - idx)

                for j = 0 to take - 1 do
                    let h = inputs[idx + j]
                    let off = j * 16
                    BinaryPrimitives.WriteUInt64LittleEndian (chunk.Slice (off, 8), h.Lo)
                    BinaryPrimitives.WriteUInt64LittleEndian (chunk.Slice (off + 8, 8), h.Hi)

                hasher.Append (Span.op_Implicit (chunk.Slice (0, take * 16)))
                idx <- idx + take

            let out = stackBytes 16
            hasher.GetCurrentHash (out) |> ignore
            finish out

    /// <summary>Derives a domain-separated 128-bit hash from <paramref name="tag"/> and an ordered array of child hashes.</summary>
    let deriveArray (tag: OpTag) (inputs: Hash[]) : Hash =
        deriveSpan tag (ReadOnlySpan<Hash>(inputs))

/// <summary>
/// Allocates process-unique operation tags for rules and structural hash combinators.
/// </summary>
[<RequireQualifiedAccess>]
module Op =
    let private nextId = ref 0

    /// <summary>Allocates a fresh, unique <see cref="OpTag"/> named <paramref name="name"/>.</summary>
    let define (name: string) : OpTag =
        let displayName = if isNull name then "" else name
        let id = Interlocked.Increment nextId
        let nameHash = Hash.ofString displayName
        let idHash = Hash.ofInt id
        let buf = stackBytes 32
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (0, 8), idHash.Lo)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (8, 8), idHash.Hi)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (16, 8), nameHash.Lo)
        BinaryPrimitives.WriteUInt64LittleEndian (buf.Slice (24, 8), nameHash.Hi)

        {
            Id = id
            Seed = Hash.ofBytes (Span.op_Implicit buf)
            Name = displayName
        }
