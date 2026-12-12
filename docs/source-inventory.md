# Source inventory

## Release 8a412acf

The [11 December release](migration.md#release-8a412acf) has **19,202 lines of Haskell** across 152 production modules and entry points. See the [function map](../architecture/README.md) for their roles.

| Production source | Files | Lines |
|---|---:|---:|
| [Core](../src/Baerbel/Core/) | 73 | 9,708 |
| [Runtime](../src/Baerbel/Runtime/) | 76 | 9,357 |
| [Executable entry points](../app/) | 3 | 137 |
| [Makefile](../Makefile) and [shell scripts](../scripts/) | 6 | 417 |
| [PostgreSQL schema](../config/schema.sql) | 1 | 343 |
| Packaged HTML, CSS and JavaScript | 35 | 6,587 |
| **Total excluding tests** | **194** | **26,549** |

Counts include blank lines and comments. The frontend scope follows
[`package-release.sh`](../scripts/package-release.sh) and excludes the development
design desk. Tests, fixtures, YAML, phone metadata, media, generated files,
documentation and diagram rendering are excluded.

## Historical comparison with `50ad8a9`

This earlier snapshot used a narrower scope. It counted `src/**/*.hs`, `app/**/*.hs`, `Setup.hs`, `Makefile`, shell and Python helpers in `scripts/` and first-party C/C++ files in `cbits/`. Both sides included blank lines and comments. New untracked sources counted toward the snapshot and deleted files toward the baseline.

| Scope | Baseline files | Baseline lines | Snapshot files | Snapshot lines |
|---|---:|---:|---:|---:|
| Pure Haskell core (`src/Baerbel/Core`) | 59 | 7,862 | 60 | 7,987 |
| Haskell imperative shell (`src/Baerbel/Runtime`) | 52 | 6,846 | 51 | 6,873 |
| Haskell application entry points (`app`) | 2 | 89 | 2 | 89 |
| Build hook, Makefile and shell/Python helpers | 8 | 274 | 10 | 619 |
| First-party native bridge (`cbits`) | 1 | 17 | 0 | 0 |
| **Production source total, excluding tests** | **122** | **15,088** | **123** | **15,568** |

The change affected **22 production/build files** with **623 added, 143 removed and 84 changed lines**, a net increase of **480 lines**. The raw diff had **707 insertions and 227 deletions**. Each changed line pairs one old and one new line within a replacement hunk. Only excess lines count as added or removed. Rename detection was disabled.

Pure phone validation replaces the FFI module and C++ bridge. Its reference patterns are shared configuration data and do not inflate source counts. The typed metadata refresh utility is included as a build/maintenance helper; the live-check executable is a test harness and is excluded. Other production changes cover bounded Live shutdown, the verified-PIN handoff, provider transport fixes, private configuration conversion, and release/install verification.

The Python runtime (`src/phone_assistant`) was **50 files and 10,809 lines**, separate from the Haskell total. Older inventory totals included the five-line documentation renderer `architecture/render.sh`; the explicit scope above excludes it from both sides of this comparison.

The comparison used `git ls-tree -r --name-only 50ad8a9` for the baseline and `git ls-files --cached --others --exclude-standard` for the working tree. It counted lines with `splitlines()` and compared the snapshots with `git diff --no-index --no-renames --unified=0`.

The private configuration/install update since `9475338` affects four production/build files: **116 added, 23 removed and 26 changed lines** (raw **142 insertions and 49 deletions**), a net **+93 lines**. Haskell runtime/core source is unchanged in that update; configuration aliases remain shared data.

## Earlier refactors

The module separation from `500bcfc` accounts for 4,970 added lines, 3,784 removed lines and 724 replaced lines, with Git rename detection enabled. Split portions still appear as additions/removals when Git can match only one destination to an original file. These counts pair old/new lines within replacement blocks and count only the excess as additions/removals; tests and documentation are excluded. The net source increase is 1,186 lines, primarily module headers, imports and explicit exports for the separated files.

At `500bcfc`, the previous purity audit changed nine production files: 78 added, 29 removed and 81 replaced lines. The preceding plumbing consolidation at `abf5ec9` changed 46 production files: 159 added, 170 removed and 412 replaced lines.

The original Python runtime had zero changed lines. Its repository guideline update added four lines. The port is larger by physical line count; shared transport, codecs, typed preparation and pure state functions are described in [the module overview](architecture.md).

## Pure-result refactor at `028cf7e`

That refactor converted 44 existing functions to pure result types. Thirteen effect wrappers were removed; one shared context-update function centralizes the remaining writes. Existing coordinators retain the actual HTTP, socket, clock, storage and state operations.

| Signature measure | Before (`165b069`) | After (`028cf7e`) |
|---|---:|---:|
| Top-level effect-returning declarations, including capability aliases and `ExceptT … IO` | 553 | 497 |
| Lines matching `::.*\bIO\b` in `src` and `app` | 709 | 647 |

The first count excludes foreign imports, record fields and local helpers. The second includes local signatures, capability fields and functions that only accept an effect as an argument; it is a reproducible text count, not a count of runtime operations. Neither measure hides effects behind new type aliases or polymorphic monad constraints.

The main conversions cover shared request builders/decoders, provider normalization and pagination, token responses, audio packet decisions, transcript/history transformations, note replies, SMS reservation decisions and profile projections. Native codec allocation, synchronization, clocks and network/file operations remain effectful.

## Shared plumbing

The subsequent consolidation reuses the same small functions throughout startup, providers, telephony, streaming, storage and native boundaries:

- `HTTP.requestJSON`: execute a JSON request and apply a pure payload parser; transport errors pass through unchanged.
- `Effects.continue`, `mapResult`, `foldResults` and `runAll`: failure dispatch and short-circuit execution without copying error branches into each operation.
- `Effects.attempt`, `within` and `withResult`: operational exception handling, timeout outcomes and scoped resource cleanup. Cancellation remains asynchronous; the complete timeout failure retains its uncertainty flag.
- `Concurrent.stateMVar` and `updateMVar`: commit pure state transformations under the original locking semantics.
- `Effects.monotonicSeconds` and `Concurrent.paceFrame`: shared clock conversion and frame pacing; elapsed-time arithmetic is pure.
- `JSON.field`, `textField`, `numberField` and `eventDelta`: shared pure extraction from external events.
- `Cache.onceSuccess`: shared initialization caching, now also used for Contacts warm-up.

Provider-specific response interpretation, receipt uncertainty and timeout recovery remain explicit. The obsolete `Provider.fetch` adapter and duplicate warm-up, clock, getter and sequencing implementations were removed. Pure functions still receive ordinary values; effect runners retain explicit `IO` types.

## Follow-up effect audit at `500bcfc`

The audit inspected all production modules for pure work behind effectful interfaces. It did not introduce new effect aliases or generalize signatures to conceal `IO`.

| Signature measure | Before (`abf5ec9`) | After (`500bcfc`) |
|---|---:|---:|
| Top-level effect-returning declarations, including existing capability aliases and `ExceptT … IO` | 502 | 496 |
| Lines matching `::.*\bIO\b` in `src` and `app` | 654 | 651 |

`markDialing`, `observeStarted` and `renderPiece` now have pure signatures. Effectful dial-variable construction, profile-save preparation and mail decoder selection were replaced by pure functions, and the extra announcement-wait wrapper was removed. Gmail's local validation/forwarding adapter was removed too. New explicit local signatures describe the actual effects retained by their coordinators, which is why the textual count falls by less than the top-level count.

Pure interfaces now cover profile write/no-write decisions and byte limits, SMS request/receipt construction, Maps reference resolution, Gmail search preparation/results, shared announcement readiness and mail decoder selection. In this snapshot, valid UTF-8 decoded purely. Malformed UTF-8 used an ICU converter to preserve the earlier replacement grouping.

The remaining effectful functions read or write sockets, HTTP responses, files, databases, clocks or synchronized state; allocate native codecs and call-local caches; or sequence and scope those operations. Scope constructors that allocate mutable state and resource/cancellation coordinators remain effectful. Pure capability assemblers can mention `IO` in their argument or record-field types without executing it, so a textual occurrence count also includes those interfaces.

## Module boundary

At `50ad8a9`, the original 68 production modules had been split into 59 Core and 52 Runtime modules. Moving phone validation into Core brought that snapshot to 60 Core and 51 Runtime modules. See [the architecture overview](architecture.md#functional-core-and-imperative-shell) for the current division of responsibilities.

Core imports only other Core modules and reviewed external modules from `architecture/core-imports.txt`. The architecture regressions recursively check the source layout and reject runtime imports, effect/native-handle types, unsafe execution, effect-generating extensions and clock reads in Core. Compilation rejects missing top-level signatures. Pure higher-order functions and pure function-valued records remain permitted.

Both `make test` and `make check` run the [boundary tests](../test/ArchitectureSpec.hs).
