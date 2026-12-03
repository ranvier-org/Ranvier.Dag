# Contributing to Ranvier.Dag

## Commit messages

Use [Conventional Commits](https://www.conventionalcommits.org/en/v1.0.0/) for commit messages and pull request titles:

```text
type(scope): summary
```

The scope is optional and must use lowercase letters, digits, `.`, `_`, `/` or `-` (never commas).
Supported contribution types are `build`, `bench`, `chore`, `ci`, `docs`, `feat`,
`fix`, `perf`, `refactor`, `revert`, `style` and `test`.

```text
feat(hashing): add measured decimal combinator
fix(engine): preserve per-rule run counts across Clear
feat!: require explicit IHasher<'T> on rules and inputs
```

Mark breaking changes with `!` before the colon, or a `BREAKING CHANGE:` footer.
Explain the migration in the commit body or pull request description.

The **Contribution / Conventional commits** check validates human pull request
titles; bot pull requests are exempt, matching the Ranvier workflow. Use squash
merging and preserve the conventional PR title as the squash commit subject.

## Before opening a pull request

Use `./build.sh` from Bash and `.\build.cmd` from Windows command prompt or PowerShell.
The first invocation needs Python, the .NET SDK, and the platform's NativeAOT toolchain.
Subsequent invocations reuse the native command until its inputs change.
Run `./build.sh --schema` to list commands or `./build.sh tui` for the interactive interface.

Use `./build.sh dev setup` to restore the pinned tools and projects.
Run `./build.sh ci` for the local equivalent of all CI gates. Individual checks
use `test --group dotnet` or `test --group aot`; bare `test` runs both.

For changes spanning this repository and `Ranvier`, use
`./build.sh dev local [--ranvier-root <path>]`. This clones a missing
sibling checkout and enables project references using gitignored `Local.Build.props`.
`dev packages` returns to pinned package references. CI always builds against published NuGet packages.

Install the .NET SDK selected by `global.json` and Node.js 22 or later. The `aot` group
needs the NativeAOT prerequisites of your platform (`clang` on Linux, the MSVC build tools
with `vswhere.exe` on `PATH` on Windows). Restore the pinned local tools with
`./build.sh tools`.

Use `./build.sh format` to apply Fantomas formatting, and
`./build.sh format --dry-format` to verify formatting without rewriting files.

### Reflection-free & XML documentation invariants

`src/Ranvier.Dag/Ranvier.Dag.fsproj` sets `<RanvierAotClean>true</RanvierAotClean>` and `<WarnOn>$(WarnOn);3390</WarnOn>`:

- Every public type, module, and member must carry well-formed XML documentation comments (`FS3390`).
- `fsc --reflectionfree` is active on both `net10.0` and `net8.0`: never introduce `typeof<'T>`, `FSharpType`, `FSharpValue`, or reflection-based hashing/equality.
- Every new public surface feature should be exercised in `tests/Ranvier.Dag.Tests` (untraced and `-p:RanvierTrace=true`) and in `tests/Ranvier.Dag.AotSmoke`.

## EasyBuild release requirements

[EasyBuild.ShipIt](https://github.com/easybuild-org/EasyBuild.ShipIt) calculates
release versions from conventional commits. Use `feat` for features and `fix`
for fixes; non-releasing maintenance changes should use `chore`, `docs`, `ci`, or `test`.

`src/Ranvier.Dag/CHANGELOG.md` sits beside `src/Ranvier.Dag/Ranvier.Dag.fsproj`. Its YAML
`updaters` entry points to the single unconditional literal `<Version>` in that
project. ShipIt owns release version changes; do not hand-edit `<Version>` or generated release entries,
and always keep `git config core.autocrlf false` on local checkouts.

After CI succeeds on a push to `main`, the ShipIt workflow opens or updates the `release/main`
pull request titled `chore: release ...`. Merge it keeping its exact `chore: release ...` title.
CI validates and packs both `Ranvier.Dag` and `Ranvier.Dag.Traced`, and `publish.yml` uploads
those exact CI artifacts to `nuget.org` via Trusted Publishing (`shayan.habibi`).
