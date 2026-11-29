# Integrating `Ranvier.Dag` with Vesper

`Ranvier.Dag` was designed with [Vesper](https://github.com/roboz0r/Vesper) (`net8.0`, `FSharp.Core 8.0.300`, `System.IO.Hashing 8.0.0`) as its first production consumer. This guide documents how Vesper's incremental compiler pipeline maps directly onto `Ranvier.Dag` without reflection.

---

## 1. Framework & Package Alignment

`Ranvier.Dag` multi-targets `net10.0` and `net8.0` with floor dependencies matching Vesper's `Directory.Packages.props`:

- `FSharp.Core >= 8.0.300`
- `System.IO.Hashing >= 8.0.0`
- `Ranvier >= 0.2.5`

Add `Ranvier.Dag` to `Directory.Packages.props`:

```xml
<PackageVersion Include="Ranvier.Dag" Version="0.1.0" />
```

---

## 2. CST-Generated Surface Hashers (`StructuralPrimitives`)

`Ranvier.Dag.StructuralPrimitives` provides stack-friendly, allocation-free building blocks tailored for Vesper's CST-driven `IHasher<'T>` generator (`SourceUnitSurfaceForm`, published declarations, and inlineable IR roots):

| Construct | Emitted Call |
|---|---|
| Record (`N` fields) | `StructuralPrimitives.recordSpan typeTag (ReadOnlySpan [\| h0; h1; ... \|])` (or stack buffer) |
| Nullary union case | `StructuralPrimitives.unionCase0 caseTag` |
| 1-field union case | `StructuralPrimitives.unionCase1 caseTag h0` |
| 2-field union case | `StructuralPrimitives.unionCase2 caseTag h0 h1` |
| 3-field union case | `StructuralPrimitives.unionCase3 caseTag h0 h1 h2` |
| $N$-field union case | `StructuralPrimitives.unionCaseSpan caseTag span` |
| `BlockM<'T>` / span container | `StructuralPrimitives.hashSpan blockSeqTag elemHasher (block.AsSpan())` |
| Measured scalar (`float<ms>`, `int<token>`) | `Hasher.floatWithMeasure`, `Hasher.intWithMeasure`, `Hasher.int64WithMeasure` |
| Recursive AST / surface group | `Hasher.rec' (fun self -> ...)` |

### Compile-Time Exhaustiveness Guard (`FS0764` + `FS0025`)

To guarantee that adding a field to any record in `SourceUnitSurfaceForm` or adding a case to any discriminated union fails compilation immediately until the generator runs:

1. **Records (`FS0764`)**: Emit an unused private witness function alongside the generated `IHasher<'R>` that constructs the record using its concrete return type and a fully qualified first field name from the exact ordered field list used in `Hash`:
   ```fsharp
   let private _exhaustivenessWitness_SourceUnitSurfaceForm
       (f0: FilePath)
       (f1: BlockM<ExportedDecl>)
       : Vesper.SemanticAnalysis.SourceUnitSurfaceForm =
       {
           Vesper.SemanticAnalysis.SourceUnitSurfaceForm.File = f0
           Visible = f1
       }
   ```
   If a field is added to `SourceUnitSurfaceForm` before regenerating, F# fails with **`FS0764`** (`No assignment given for field '...'`).
2. **Unions (`FS0025`)**: Match every union case explicitly without wildcard `_` arms under `<TreatWarningsAsErrors>true</TreatWarningsAsErrors>`.
3. **Options & `ImmutableArray`**: Always route `'T option` through `Hasher.option childHasher` (which checks `match value with None -> ... | Some v -> ...` before calling `childHasher`, preserving `None <> Some null`) and `ImmutableArray<'T>` through `Hasher.immutableArray childHasher` (which checks `.IsDefault` before iterating).

### Leaf Adapters for Vesper Primitives

Define module-level `IHasher<'T>` values once and compose them without per-call allocation:

```fsharp
module VesperHashers =
    open Ranvier.Dag

    let private blockTag = Op.define "Vesper.BlockM"

    let inline blockM (elem: IHasher<'T>) : IHasher<BlockM<'T>> =
        Hasher.create (fun block ->
            StructuralPrimitives.hashSpan blockTag elem (block.AsSpan()))

    let sourceUnitRequest : IHasher<SourceUnitRequest> =
        let tag = Op.define "Vesper.SourceUnitRequest"
        Hasher.create (fun req ->
            let fields =
                [|
                    Hasher.string.Hash req.ProjectPath
                    Hasher.string.Hash req.SourcePath
                    Hasher.int.Hash req.FileIndex
                |]
            StructuralPrimitives.recordSpan tag (System.ReadOnlySpan fields))
```

---

## 3. Bound `SnapshotInput<'T>` Families

Bind each input family to its content `IHasher<'T>` at definition time so initial capture, incremental editor buffers, and project reloads cannot drift in how they hash content:

```fsharp
module CompilationInputs =
    open Ranvier.Dag

    /// Frequently edited per-file text (Low durability).
    let sourceText (filePath: string) : SnapshotInput<string> =
        Input.define ("source:" + filePath) Hasher.string

    /// Rarely changed compiler defines and target configuration (High durability).
    let projectDefines (projectId: string) : SnapshotInput<string[]> =
        Input.defineWithDurability
            InputDurability.High
            ("defines:" + projectId)
            (Hasher.array Hasher.string)
```

- **Writing**: `snapshot.Set(CompilationInputs.sourceText path, text)` (or `SnapshotBuilder` for bulk initial capture).
- **Pre-hashed external blobs**: `snapshot.Set((CompilationInputs.sourceText path).Key, precomputedDigest, text)`.
- **Reading inside rules**: `let! text = inputValue (CompilationInputs.sourceText path).Key`.

> **Aliasing note**: Independently constructed `Input<'T>` values with the same `(Name, 'T, Durability)` alias the same slot in `Snapshot`. Always construct an input family through a single shared factory function so every writer binds the identical `IHasher<'T>`.

---

## 4. Mapping `Merkle.Dag` APIs to `Ranvier.Dag`

| `Merkle.Dag` (pre-migration) | `Ranvier.Dag` |
|---|---|
| `IStructuralForm<'F>` / reflection walker | Explicit `IHasher<'T>` + `Hasher.*` + `StructuralPrimitives.*` |
| `Input.define name` + `snapshot.Set(key, value)` | `let inp = Input.define name hasher` + `snapshot.Set(inp, value)` + `input inp.Key` |
| `Rule.derived name retention body` | `Rule.derived name retention argHasher body` |
| `Rule.derivedWeighted name budget weight body` | `Rule.derivedWeighted name budget argHasher weight body` |
| `Rule.derivedRec name retention body` | `Rule.derivedRec name retention argHasher body` |
| `Rule.firewall name retention body` | `Rule.firewall name retention argHasher resultHasher body` |
| `NodeRef<'T>` as rule argument | Pass `Hasher.nodeRef<'T>` (or include it in a composite `IHasher<'Req>`) |
| `Input<'T>` as rule argument | Pass `Hasher.input<'T>` (or `Hasher.snapshotInput<'T>`) |
| `computed { ... }` | `computed { ... }` or `dag { ... }` (both builders are provided; supports `let! ... and! ...`) |
| `session.Validate(rule, arg)` | `session.Validate(rule, arg)` or synchronous `session.ValidateSync(rule, arg)` |
| Single-worker cooperative session | Multi-core `EngineOptions.Workers` + `Computed.traverseParallel` / `traverseArrayParallel` |

### Surface Gate Firewall Example

```fsharp
let sourceUnitSurfaceRule : Rule<SourceUnitRequest, SourceUnitSurface option> =
    Rule.firewall
        "source-unit-surface"
        (Retention.Count 2048)
        VesperHashers.sourceUnitRequest
        (Hasher.option (Hasher.contramap SourceUnitSurface.toForm GeneratedHashers.sourceUnitSurfaceForm))
        (fun req ->
            dag {
                let! cst = demandValue parseCstRule req
                return SourceUnitSurface.extract cst
            })
```

When a developer edits only method bodies inside `FileA.fs`:

1. `parseCstRule` re-parses `FileA.fs` (retained via `Retention.WhileReferenced` only while needed).
2. `sourceUnitSurfaceRule` extracts `SourceUnitSurface` and hashes `SourceUnitSurface.toForm` with `GeneratedHashers.sourceUnitSurfaceForm`.
3. Because the 128-bit digest equals the prior trace's `Result.Hash`, downstream type-checking and codegen rules for dependent files validate their `Dep` edge in microseconds and **skip recomputation completely**.
