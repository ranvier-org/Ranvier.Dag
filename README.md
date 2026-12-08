# Ranvier.Dag

Bounded incremental Merkle computation graphs on [`Ranvier`](https://github.com/ranvier-org/Ranvier.NET)'s `MemoTable` for .NET and NativeAOT.

| Package | What it holds |
|---|---|
| [`Ranvier.Dag`](src/Ranvier.Dag/README.md) | Explicit 128-bit `IHasher<'T>` combinators, durability-tiered immutable `Snapshot`s, `Rule<'A, 'B>` (`derived`, `firewall`, weighted, recursive), `dag { }` / `computed { }` CEs, bounded `Retention` (`Count`, `Weight`, `WhileReferenced`), non-computing `Session.Validate`, and multi-core single-flight execution |
| [`Ranvier.Dag.Traced`](src/Ranvier.Dag/README.md) | The traced twin of `Ranvier.Dag`: identical assembly name, namespaces, and version compiled against `Ranvier.Traced` |

Targets: **`net10.0`** and **`net8.0`** (`FSharp.Core >= 8.0.300`, `System.IO.Hashing >= 8.0.0`, `Ranvier >= 0.2.5`). Both targets compile with `--reflectionfree` and `<IsAotCompatible>true</IsAotCompatible>`, verified in CI by publishing and running `tests/Ranvier.Dag.AotSmoke` under NativeAOT with `Ranvier.Dag` rooted.

## Installation

```bash
dotnet add package Ranvier.Dag
```

For per-graph reactive trace diagnostics alongside `Ranvier.Traced`:

```bash
dotnet add package Ranvier.Dag.Traced
```

## Architecture Overview

```mermaid
flowchart LR
    Snap["Snapshot (Low / High Durability Tiers)"] --> Sess["Session (Single-Flight Claims + Priority)"]
    Hasher["Explicit IHasher<'T> (128-bit xxHash128)"] --> Snap
    Hasher --> Rules["Rule<'A, 'B> (derived / firewall)"]
    Sess --> Fibers["Heap-Stack Fibers (Multi-Core Workers)"]
    Fibers --> Rules
    Rules --> Memo["Ranvier.MemoTable (Count / Weight / WhileReferenced + GC)"]
```

### Why Explicit 128-Bit `IHasher<'T>` Everywhere?

Incremental DAG engines cannot rely on retaining previous intermediate values in memory to detect changes (`(=)`):

1. **Garbage-collected intermediates**: When `Retention.WhileReferenced` evicts a multi-megabyte syntax tree or typed declaration table once budgeted roots have validated, downstream traces still need a compact 16-byte witness (`Dep.Observed: Hash`) to verify upstream stability on future edits.
2. **Early-cutoff firewalls**: `Rule.firewall` compares the 128-bit summary digest of a projected surface (`resultHasher.Hash result`) so body-only edits stop propagating immediately without retaining duplicate payloads.
3. **`NodeRef<'T>` value-addressed rules**: Rules parameterized by `NodeRef<'T>` key their memo slots by `(demandedNodeKey, observedResultDigest)` via `Hasher.nodeRef<'T>`.
4. **Reflection-free NativeAOT & zero hidden drift**: Requiring `IHasher<'T>` at rule and `SnapshotInput<'T>` definition sites eliminates `System.Reflection` overhead, prevents silent reference-identity cache misses, and pairs cleanly with CST/schema-generated structural hashers.

## Quick Example

```fsharp
open Ranvier.Dag

let fileInput = Input.define "ModuleA.fs" Hasher.string
let sdkInput = Input.defineWithDurability InputDurability.High "target-sdk" Hasher.string

let surfaceRule =
    Rule.firewall
        "module-surface"
        (Retention.Count 128)
        Hasher.unit
        (Hasher.array Hasher.string)
        (fun () ->
            dag {
                let! source = inputValue fileInput.Key
                return
                    source.Split('\n')
                    |> Array.filter (fun line -> line.StartsWith("pub "))
            })

let codegenRule =
    Rule.derived "module-codegen" (Retention.Count 64) Hasher.unit (fun () ->
        dag {
            let! exports = demandValue surfaceRule ()
            and! sdk = inputValue sdkInput.Key
            return sprintf "// sdk=%s\n%s" sdk (String.concat "\n" exports)
        })

use engine = new Engine({ EngineOptions.Default with Workers = 4 })
let snap1 = Snapshot.Empty.Set(fileInput, "pub val x = 1\nlet priv = 2").Set(sdkInput, "net8.0")
let code1 = engine.NewSession(snap1).DemandValueSync(codegenRule, ())

// Editing private implementation lines re-evaluates surfaceRule, produces the identical
// 128-bit surface digest, and cuts off codegenRule without re-running it:
let snap2 = snap1.Set(fileInput, "pub val x = 1\nlet priv = 999")
let code2 = engine.NewSession(snap2).DemandValueSync(codegenRule, ())
```

## Documentation

- [**Package Reference & Technical Specification (`src/Ranvier.Dag/README.md`)**](src/Ranvier.Dag/README.md) — Complete guide to `IHasher<'T>`, `StructuralPrimitives`, `SnapshotInput<'T>`, durability-tier constant-time validation, `Rule` constructors, `Retention` budgets, `WhileReferenced` mark-and-sweep GC, `Session.Validate`, and `DeterminismCheck`.
- [**Vesper Integration & CST Hasher Guide (`docs/vesper-integration.md`)**](docs/vesper-integration.md) — Patterns for integrating `Ranvier.Dag` into [Vesper](https://github.com/roboz0r/Vesper): CST-generated `IHasher<SourceUnitSurfaceForm>` with `FS0764`/`FS0025` compile-time exhaustiveness guards, zero-copy `BlockM.AsSpan()` hashing via `StructuralPrimitives.hashSpan`, bound `SnapshotInput<'T>` families, and firewall cutoffs.
- [**Contributing & Release Guide (`CONTRIBUTOR.md`)**](CONTRIBUTOR.md) — Build CLI commands, Conventional Commits rules, and the EasyBuild.ShipIt release workflow.

## Development

Use `./build.sh` from Bash and `.\build.cmd` from Windows command prompt or PowerShell.
The first invocation needs Python, the .NET SDK, and the platform's NativeAOT toolchain.
Subsequent invocations reuse the native command until its inputs change.
Run `./build.sh --schema` to list commands or `./build.sh tui` for the interactive interface.

```bash
./build.sh dev setup
./build.sh ci
```

- `./build.sh dev local [--ranvier-root <path>]` switches to a sibling `../Ranvier` project checkout
  via gitignored `Local.Build.props`; `dev packages` switches back to NuGet packages.
- `./build.sh test --group dotnet` runs the 56-test Expecto + randomized differential-oracle suite
  on both untraced and `-p:RanvierTrace=true` builds.
- `./build.sh test --group aot` publishes and executes `tests/Ranvier.Dag.AotSmoke` under NativeAOT
  with `TreatWarningsAsErrors=true` and `Ranvier.Dag` rooted.
- `./build.sh format` applies Fantomas formatting (`format --dry-format` checks without rewriting).

## License

MIT License — see [`LICENSE`](LICENSE).
