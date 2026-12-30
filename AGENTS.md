# AI Agent Guidelines for Hearth

This document provides guidelines for AI agents (like Claude Code, GitHub Copilot, Cursor, etc.) working with the Hearth codebase.

## Project Overview

**Hearth** is the first Scala macros' standard library, designed to make macro development easier and more maintainable across Scala 2.13 and Scala 3.

- **Language**: Scala (pure Scala library)
- **Scala Versions**: 2.13.16, 3.3.9 (primary/LTS); 2.13.18, 3.9.0 (Next-LTS regression); 3.10.2-RC2 (Next regression)
- **Platforms**: JVM, Scala.js, Scala Native
- **Build Tool**: SBT (but see restrictions below)
- **License**: Apache 2.0

### Repository Structure

```
hearth/
├── hearth-compiletime/              # Main library module: everything that runs only during macro expansion
│   └── src/main/
│       ├── scala/                   # Shared code (all versions/platforms)
│       ├── scala-2/                 # Scala 2.13-specific implementations
│       ├── scala-3/                 # Scala 3-specific implementations
│       ├── scalajs/                 # Scala.js platform code
│       ├── scalajvm/                # JVM platform code
│       └── scalanative/             # Scala Native platform code
├── hearth-runtime/                  # What generated code and applications use at runtime (TypeName, Line, Data, ...)
├── hearth/                          # No sources: the `hearth` artifact depends on hearth-runtime and hearth-compiletime
│
├── hearth-better-printers/          # Better alternatives to showCode/showRaw
├── hearth-cross-quotes/             # Cross-platform quoting utilities
├── hearth-micro-fp/                 # Lightweight FP utilities
├── hearth-munit/                    # MUnit-based testing utilities
│
├── hearth-tests/                    # Test suite for main library
├── hearth-tests-without-scala-reflect/ # Scala 2: macros of hearth-tests expanded without scala-reflect
├── hearth-sandwich-tests/           # Cross-compilation tests (Scala 2 ↔ 3)
├── hearth-sandwich-examples-213/    # Scala 2.13 test cases
├── hearth-sandwich-examples-3/      # Scala 3 test cases
├── hearth-runtime-only-tests/       # An application shipping only hearth-runtime (fat JAR / Scala.js / Scala Native)
│
├── docs/                            # MkDocs documentation
├── project/                         # SBT build configuration
├── scripts/                         # Utility scripts
│
├── build.sbt                        # Main build configuration
├── dev.properties                   # Local IDE settings (DO NOT COMMIT)
├── CONTRIBUTING.md                  # Contribution guidelines
└── README.md                        # Project introduction
```

### Module dependencies

**Published modules:**
1. `hearth-better-printers` - Base printer utilities
2. `hearth-cross-quotes` - Core cross-platform quoting (depends on `hearth-better-printers`)
3. `hearth-micro-fp` - FP utilities (no dependencies)
4. `hearth-runtime` - What generated code and applications use at runtime (no Hearth dependencies; `scala-reflect` only
   as `Provided` on Scala 2.13). Its macros (`TypeName.derived`, `Line`, ...) are implemented in `hearth-compiletime`
   and loaded with `ServiceLoader` - see "Macros of `hearth-runtime`" in
   [Architecture overview](docs/contributing/architecture-overview.md)
5. `hearth-compiletime` - Main library (depends on `hearth-runtime`, `hearth-micro-fp` and `hearth-better-printers`)
6. `hearth` - No code, depends on `hearth-runtime` and `hearth-compiletime` (what existing builds depend on)
7. `hearth-munit` - MUnit integration (optional)

**Test modules:**
- `hearth-tests` - Main test suite (depends on `hearth`)
- `hearth-sandwich-tests` - Cross-compilation validation (depends on `hearth-tests`, both `compile` and `test` config)
- `hearth-runtime-only-tests` - An application depending on `hearth-runtime` and on `hearth-compiletime` only as
  `Provided`; its `test` checks the fat JAR (JVM) or links and runs it with only the runtime classpath (JS, Native)
- `hearth-tests-without-scala-reflect` - Scala 2 only: expands macros of `hearth-tests` in a module without scala-reflect
  on its classpath (as in a project using a macro library), with unused parameters reported as errors

### Development Configuration

The `dev.properties` file controls IDE settings:

```properties
# Choose IDE Scala version: 2.13 or 3
ide.scala = 3

# Choose IDE platform: jvm, js, or native
ide.platform = jvm

# Enable cross-quotes logging: true, false, or file names
log.cross-quotes = false
```

**Important:**
- DO NOT commit changes to `dev.properties`
- Consider running: `git update-index --assume-unchanged dev.properties`
- After changing settings, reload build in IDE

## Global rules

 - **workflow**: work on a branch, commit, push and open a pull request (`gh pr create`); the maintainer reviews and
   merges it. Never merge a pull request yourself, and never commit to `master` directly.

 - ✅ **allowed operations**:

    ```bash
    git status
    git diff
    git log
    git branch
    git show
    git checkout -b <branch>
    git add
    git commit -m "message"   # commits are signed by the git config
    git push -u origin <branch>
    gh pr create
    sbt --client "..."
    ```

 - ❌ **forbidden operations**:

    ```bash
    git commit --amend        # on pushed commits: add a new commit instead
    git push --force
    git rebase
    git merge
    gh pr merge
    git reset --hard
    sbt          # bare sbt without --client is forbidden
    ```

 - **prefer working with MCP server** when available (the `metals` server from the `metals@kubuszok` plugin, see
   [Metals MCP server](#metals-mcp-server)), it allows for:

    - **Compilation**: Request compilation through MCP tools
    - **Testing**: Run tests through MCP tools
    - **Diagnostics**: Get compiler errors, warnings, and type information
    - **Code navigation**: Find definitions, references, implementations
    - **Type information**: Query types at specific positions

 - **use `sbt --client` when MCP is insufficient** — e.g. when the task requires both Scala 2 and Scala 3
   (MCP exposes only 1 version at a time), or when MCP is down. How to drive the sbt server (one quoted
   `;`-joined argument, shutting down servers of worktrees, what not to run) is covered by the
   `sbt@kubuszok` plugin's skills and enforced by its hooks
 - **redirect sbt output to a temporary file** when running long compilation/test cycles — this avoids
   re-running the same expensive command just to inspect a different part of the output:
   ```bash
   sbt --client "quick-clean ; quick-test" 2>&1 | tee /tmp/sbt-output.txt
   ```
   Then use `grep`, `tail`, `head`, etc. on `/tmp/sbt-output.txt` to inspect results. Only re-run
   sbt if code was actually modified.
 - **do not modify `dev.properties`** - it's primarily used by the developer to focus on working on one platform in their IDE without the issues related to shared sources
   (IDE not being able to identify whether source file should be treated as a part of Scala 2 project or Scala 3 project, JVM or JS or Native)

### Metals MCP server

The MCP server is `metals`, registered by the `metals@kubuszok` plugin (enabled in `.claude/settings.json`). It runs
a headless Metals for the session's directory, so every worktree and subagent gets its own. Its tools and setup are
described by the plugin's `metals-mcp` and `metals-headless` skills.

### MCP Server Project Configuration

**IMPORTANT:** The MCP server is configured to use **only ONE Scala version** (either 2.13 OR 3) and **only ONE platform** (JVM, JS, or Native) at a time.

**Why this limitation?**
- IDEs (VS Code, Cursor, IntelliJ) get confused when a single file belongs to multiple projects
- This prevents duplicate errors, inconsistent type information, and navigation issues
- The configuration is controlled by `dev.properties`

**Before starting work, ALWAYS:**

1. **Check which projects are currently enabled:**
   ```bash
   cat dev.properties
   ```
   Look at the `ide.scala` and `ide.platform` settings.

2. **Verify you're working on the correct version/platform:**
   - If working on Scala 3-specific features, ensure `ide.scala = 3`
   - If working on Scala 2.13-specific features, ensure `ide.scala = 2.13`
   - If working on platform-specific code, ensure `ide.platform` matches

3. **If the configuration doesn't match your work:**
   - **SUGGEST** to the user: "I notice `dev.properties` is set to Scala X.X and platform Y, but we're working on Scala A.B / platform Z code. Should I update `dev.properties` to match?"
   - **Wait for confirmation** before proceeding
   - **After changing `dev.properties`:** call the `import-build` MCP tool, so Metals re-imports the build
   - **DO NOT commit** the `dev.properties` changes

**Example workflow:**
```
Agent: I see we're working on Scala 3-specific code in `src/main/scala-3/`, but dev.properties
       is configured for Scala 2.13. Should I update dev.properties to use Scala 3?

User: Yes, go ahead

Agent: [Updates dev.properties to set ide.scala = 3, then calls the `import-build` MCP tool]
```

## Quality Assurance

### Binary Compatibility

The project uses **MiMa** (Migration Manager) for binary compatibility checking, enabled against the last released
version (`mimaPreviousVersion` in `build.sbt`).

When making changes:
- Be aware of binary compatibility constraints
- Breaking changes require major version bumps
- MiMa checks run automatically via CI (`mimaReportBinaryIssues` is part of the `ci-*` aliases)
- **Before suppressing any MiMa error**, read [Binary compatibility and mix-ins](docs/contributing/binary-compatibility-and-mixins.md):
  because Hearth's public API is traits that users mix in, a **top-level** trait member added between releases is
  breaking (forwarder obligation during linearization), while a member added in a **nested** scope is not
  user-observable (the implementation is evicted together with the interface) and may be suppressed in
  `mimaBinaryIssueFilters` with a comment citing why
- Bump `mimaPreviousVersion` on every release

### CI/CD Pipeline

The GitHub Actions CI pipeline includes:
- **Formatting checks** - Scalafmt compliance
- **Snippet validation** - Scala CLI snippets in docs
- **Matrix testing** - 2 Scala LTS versions × 3 platforms × JDK versions, plus regression tiers (JVM-only)
- **Code coverage** - JVM only
- **Binary compatibility** - MiMa checks

Agents should:
- make sure that the code was actually compiled by sbt and that `quick-test` succeeded
- make sure that new snippets are runnable Scala CLI examples that pass tests
- coverage and MiMa can be skipped
- **before reporting that a task is done**, run `sbt --client "quick-clean ; quick-test"` as the final
  verification step — while MCP speeds up the development loop, `sbt --client` compiles and tests across
  both Scala versions and is the more reliable way to confirm a fix
- **when adding or moving a package in a published module**, classify it in the runtime / test-only / compile-time-only
  tables of the FAQ (`docs/user-guide/faq.md`, "Which parts of Hearth end up in my application at runtime?") and run
  `scala-cli run scripts/check-runtime-packages.scala`. Runtime packages live in `hearth-runtime`, compile-time ones in
  `hearth-compiletime`. If a macro starts generating code that refers to a package
  listed as compile-time only, move that package to the runtime table - CI checks this on the compiled `hearth-tests`
  test classes (pass `--test-classes`/`--own-classes` to run it locally). Runtime packages contain only runtime code:
  macro implementations (also of runtime utilities like `TypeName.derived`) live in compile-time packages such as
  `hearth.internal`, and the script checks that classes needed at runtime refer only to runtime classes and the
  standard library (pass `--published-target jvm-3`/`jvm-2` to run it locally). See "Runtime and compile-time
  packages" in [Architecture overview](docs/contributing/architecture-overview.md)
- **when the change is visible to users**, update the user guide and the `hearth` agent skills - see
  [User documentation and agent skills](#user-documentation-and-agent-skills)
- **also run regression tiers**: `sbt --client "quick-clean-next-lts ; quick-test-next-lts"` to verify
  against Scala 3.9 and 2.13.18, and `sbt --client "quick-clean-next ; quick-test-next"` to verify against Scala 3.10
  (CI runs both)

If an agent was used to generate the code (e.g. following GitHub issue instructions),
but an agent was not able to run the compilation and tests (e.g. because GitHub sandboxing
prevents downloading artifacts), it should inform user that any PR they would attempt to make
will be closed immediately.

### User documentation and agent skills

Users learn Hearth from three sources, and all three must say the same thing:

1. the user guide (`docs/user-guide/*.md`, published at <https://scala-hearth.readthedocs.io/>), including its
   condensed overview for LLMs, `docs/user-guide/llms.txt`;
2. Scaladoc on the public API;
3. the agent skills of the `hearth` plugin in [kubuszok/agent-skills](https://github.com/kubuszok/agent-skills)
   (`plugins/hearth/skills/hearth-*/`). The plugin's `README.md` maps each skill to the topics it covers. These skills
   are for people who **use** Hearth (write macros with it, or use its runtime utilities). Skills for contributing to
   Hearth stay in this repository (see [Skills](#skills)).

Any change that affects how users use Hearth - a new or changed public API, a changed default, behaviour or error
message, a new runtime utility, a new gotcha, a new workaround or a fixed bug that skills tell users to work around,
a changed build setup - must:

- update the user guide in the same change (and `llms.txt` when the change touches an API or a misconception it
  lists);
- update the affected skills in `kubuszok/agent-skills`. The skills describe the **released** version
  (`metadata.library-version`), so do it in a separate branch/PR of that repository, merged when the Hearth version
  ships, following that repository's `AGENTS.md` ("Updating after a library release"). A local checkout usually sits
  next to this one (`../agent-skills`). If you cannot update the skills yourself, list in your final report (and the
  PR description) which skills need which change, so nothing is lost;
- remove or rewrite skill advice that the change makes obsolete. A skill that keeps recommending a workaround for a
  fixed bug, or an API that was replaced, is worse than a missing skill.

When a skill contradicts the user guide or the sources, the sources win: fix the skill, and fix the guide if it is
wrong too.

This repository enables the `hearth` plugin for Claude Code (`.claude/settings.json`), so its skills load while you
work here. They describe the last **released** version: on `master` an API, a default or a workaround they mention may
already have changed, so check the sources before relying on them - and update the skills when they are out of date.

### Code comments

We aim for code that explains itself through its names: type names (including the packages and objects they live in),
method names, parameter names and variable names. Rename before you reach for a comment.

Scaladoc on the public API is the exception: it is published, and it is how users learn to use our APIs, so write
it for them.

Any other comment admits that the code alone could not express why we did what we did - that a reader who knows the
domain would not get it at a glance. So a comment should answer the question the reader will have: why the obvious,
simplest solution - the one they probably have in mind - is not enough here, and why we need something less obvious.
It should not describe what the code does.

A comment has to make sense on its own:

 - don't send the reader elsewhere - to internal documents, sections of our Markdown files, etc.
 - don't refer to our own tickets (Hearth, Kindlings) or bug reports ("kindlings feedback (2)", "see #123") - state
   the problem in a short, easy-to-grasp sentence instead, so the reader understands the reason without leaving the
   code
 - the only allowed exception: a workaround for a bug outside our control and outside our domain (e.g. in the Scala
   compiler or in a downstream library) may link that project's ticket, next to the short explanation

```scala
// WRONG - restates the code
// unwrap the PolyType
case PolyType(_, ci: ClassInfoTypeApi) => ...

// WRONG - points elsewhere instead of explaining
// kindlings feedback (2), see docs/research/....md

// CORRECT - says why the obvious match is not enough
// A generic class's signature is a `PolyType` wrapping its `ClassInfoType`, so matching only the latter misses it.
case PolyType(_, ci: ClassInfoTypeApi) => ...

// CORRECT - a workaround for something outside our control may link to it
// On Scala.js `1.0f.toString` is "1" (https://www.scala-js.org/doc/semantics.html#tostring-of-float-double-and-unit)
val workaround = if (result.contains(".")) result else result + ".0"
```

The same applies to test names: describe the behavior being tested, not the report it came from.

### Test Conventions

Tests follow a macro fixture pattern with cross-platform assertions:

1. **Shared fixture** (`hearth-tests/src/main/scala/hearth/typed/XxxFixturesImpl.scala`) — macro implementations returning `Expr[Data]` or `Expr[String]`
2. **Scala 2 bridge** (`hearth-tests/src/main/scala-2/hearth/typed/XxxFixtures.scala`) — `macro` definitions delegating to the shared fixture
3. **Scala 3 bridge** (`hearth-tests/src/main/scala-3/hearth/typed/XxxFixtures.scala`) — `inline def` + `${ impl }` delegating to the shared fixture
4. **Test spec** (`hearth-tests/src/test/scala/hearth/typed/XxxSpec.scala`) — assertions using `<==>` operator

**Assertion style — always use `<==>` with full `Data` structures:**
```scala
// CORRECT — full Data structure comparison with <==>
testMyMacro[MyType] <==> Data.map(
  "field1" -> Data("value1"),
  "field2" -> Data(true),
  "nested" -> Data.map("inner" -> Data(42))
)

// CORRECT — string comparison with <==>
testMyStringMacro[MyType] <==> "expected string"

// WRONG — never manually unwrap Data with .asMap.get.apply(...)
result.asMap.get.apply("field").asString.get ==> "value"  // DO NOT DO THIS
```

The `<==>` operator provides structured diffs on failure, showing exactly which fields differ between expected and actual. Manual unwrapping loses this diagnostic benefit and doesn't match the codebase convention.

## Bug Fix Workflow

For the complete bug-fix workflow (reproduce → fix → verify), see [Instruction for fixing a bug](docs/contributing/instruction-for-fixing-a-bug.md).

**Quick reference — clean commands by changed module** (all using `sbt --client`):

| What changed             | Clean commands                                                                                                                                               |
|--------------------------|--------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `hearth-better-printers` | `hearthBetterPrinters/clean ; hearthBetterPrinters2/clean ; hearthCrossQuotes/clean ; hearthCrossQuotes2/clean ; hearthCompiletime/clean ; hearthCompiletime2/clean ; quick-clean` |
| `hearth-cross-quotes`    | `hearthCrossQuotes/clean ; hearthCrossQuotes2/clean ; hearthCompiletime/clean ; hearthCompiletime2/clean ; quick-clean`                                                            |
| `hearth-runtime`         | `hearthRuntime/clean ; hearthRuntime2/clean ; hearthCompiletime/clean ; hearthCompiletime2/clean ; quick-clean`                                              |
| `hearth-compiletime`     | `hearthCompiletime/clean ; hearthCompiletime2/clean ; quick-clean`                                                                                           |
| `hearth-tests` only      | `quick-clean`                                                                                                                                                |

**Key reminders:**
- Always clean after macro changes — incremental compilation does NOT re-expand macros
- `quick-clean` then `quick-test` is the standard LTS verify cycle
- `quick-clean-next-lts` then `quick-test-next-lts` runs Next-LTS regression (3.9, 2.13.18)
- `quick-clean-next` then `quick-test-next` runs Next regression (3.10)
- `quick-clean-untyped-cq` then `quick-test-untyped-cq` (and `...-untyped-cq-next-lts`) run the Scala 3 tests with the
  old, pre-typer cross-quotes phase (`-P:hearth.cross-quotes:typed=false`) - run them after changing `hearth-cross-quotes`
- MCP supports only 1 Scala version at a time — use `sbt --client` for the other version

### Test tier structure

Regression testing uses always-visible sbt subprojects (NOT env vars). Published modules compile
only at LTS versions (2.13.16 / 3.3.9). Test modules have tier rows that compile at regression
versions but link against LTS-compiled library artifacts (binary compatible).

| Tier     | Scala versions  | Project suffix         | Purpose                                   |
|----------|-----------------|------------------------|-------------------------------------------|
| LTS      | 2.13.16 + 3.3.9 | (none) / `2`           | Published versions, all platforms         |
| Next-LTS | 2.13.18 + 3.9.0 | `NextLts` / `2NextLts` | Last cross-compiling generation, JVM-only |
| Next     | 3.10.2-RC2  | `Next`                 | Forward-looking, no 2.13, JVM-only        |

**Project naming convention:** Scala 3 is the default (no suffix). Scala 2.13 gets the `2` suffix.
Examples: `hearth` = Scala 3, `hearth2` = Scala 2.13, `hearthTestsNextLts` = tests at 3.9.

**Scala 3 cross-quotes mode:** since 0.4.8 the Scala 3 plugin rewrites cross-quotes after the typer, by symbol
(`CrossQuotesTypedPhase`, see [Typed Cross-Quotes on Scala 3](docs/contributing/typed-cross-quotes-on-scala-3.md)), and
every Scala 3 row (library, tests, sandwich tests) uses it by default. The old pre-typer phase is the users' opt-out
(`-P:hearth.cross-quotes:typed=false`) and is tested by two extra JVM rows of `hearth-tests`: `hearthTestsUntypedCq`
(3.3.9, part of `ci-jvm-3`) and `hearthTestsUntypedCqNextLts` (3.9.0). There is no untyped Next (3.10) row.

### Test source directory convention (hearth-tests)

| Directory         | LTS | Next-LTS | Next | Untyped CQ (LTS / Next-LTS) | Description                                           |
|-------------------|:---:|:--------:|:----:|:---------------------------:|-------------------------------------------------------|
| `scala/`          | ✓   | ✓        | ✓    | ✓                           | Universal (all versions)                              |
| `scala-2/`        | ✓   | ✓        | —    | —                           | Scala 2 only                                          |
| `scala-3/`        | ✓   | ✓        | ✓    | ✓                           | Universal Scala 3 (must compile on ALL 3.x)           |
| `scala-lts*`      | ✓   | ✓        | —    | ✓                           | Cross-compatible range only (not 3.10+)               |
| `scala-next-lts*` | —   | ✓        | —    | Next-LTS only               | Post-LTS features (2.13.17+ / 3.4–3.9)                |
| `scala-next*`     | —   | —        | ✓    | —                           | 3.10+ only                                            |
| `scala-typed-cq-3/` | ✓ | ✓        | ✓    | —                           | Scala 3 code only the default, typed cross-quotes compile |
| `scala-typed-cq/` | ✓   | ✓        | ✓    | —                           | Shared code (Scala 2 + typed Scala 3) the untyped cross-quotes do not support (empty at the moment) |

The untyped rows are JVM-only and also compile `src/test/scalajvm/`. A tier directory is added to a row by
`tierSourceDirs` in `build.sbt` (`ltsSourceDirs`, `untypedCqSourceDirs`, ...), which first drops the directories the
row inherited from the LTS row.

When 3.10 deprecation forces splitting code out of `scala-3/`, move the old-syntax version
to `scala-lts-3/` and put the new-syntax version in `scala-next-3/`.

## Key API patterns

### Method API architecture

The `Method` API has a layered architecture with platform-specific untyped code and shared typed code:

**Untyped layer** (platform-specific):
- `hearth-compiletime/src/main/scala/hearth/untyped/UntypedMethods.scala` — shared abstract types and `UntypedMethodMethods` trait
- `hearth-compiletime/src/main/scala-2/hearth/untyped/UntypedMethodsScala2.scala` — Scala 2 implementation
- `hearth-compiletime/src/main/scala-3/hearth/untyped/UntypedMethodsScala3.scala` — Scala 3 implementation (includes `SyntheticNamedTupleConstructor`)

**Typed layer** (shared):
- `hearth-compiletime/src/main/scala/hearth/typed/Methods.scala` — `Method` sealed trait with 4 variants (`OnInstance`, `ApplyTypes`, `ApplyValues`, `Result`), `buildChain`, `fold`/`foldF`, `AppliedState`

**Rendering:**
- `plainPrint`/`prettyPrint` share code via `renderSignature(instanceTpe, SyntaxHighlight)` — the `SyntaxHighlight` parameter controls ANSI coloring
- Platform-specific `paramTypePrints(hl)` and `signatureSegments(hl)` accept the same parameter
- `toString` includes applied-state info when the builder chain is partially consumed

**Test infrastructure:**
- `hearth-tests/src/main/scala/hearth/typed/MethodsFixturesImpl.scala` — shared fixture implementations
- `hearth-tests/src/main/scala-2/hearth/typed/MethodsFixtures.scala` — Scala 2 macro bridges
- `hearth-tests/src/main/scala-3/hearth/typed/MethodsFixtures.scala` — Scala 3 macro bridges
- `hearth-tests/src/test/scala/hearth/typed/MethodsSpec.scala` — cross-platform tests
- `hearth-tests/src/main/scala/hearth/examples/methods_overhaul.scala` — test data classes

**Method-level modifier flags:**
- `isFinal`, `isAbstract`, `isOverride` exposed on both `UntypedMethod` and `Method`
- Scala 2: `symbol.isFinal`, `(symbol: Symbol).isAbstract`, `symbol.asMethod.overrides.nonEmpty`
- Scala 3: `Flags.Final`, `Flags.Deferred`, `Flags.Override`
- `renderSignature` displays `final`, `abstract override`, `override` keywords

**Type hierarchy APIs:**
- `isTrait`, `parents`, `baseClasses` on both `UntypedType` and `Type`
- Scala 3: `parents`/`baseClasses` use Java reflection to call `TypeRepr` methods, bypassing `UntypedTypeMethods` extension shadowing
- Existing `isEnumeration` code in Scala 3 calls `typeReprBaseClasses` helper to avoid the same shadowing issue

**Cross-platform considerations:**
- `isPrivate`/`isProtected` are normalized: `private[pkg]` → `isPrivate=false`, `privateWithin=Some("pkg")`
- Type rendering must produce identical output on Scala 2 and 3 (no `LanguageVersion` conditionals in tests)
- Scala 3 has clause interleaving; Scala 2 does not — this is tested in `scala-next-lts-3` only
- `isOverride` differs for `java.lang.Object` methods: `true` on Scala 2 (overrides from `Any`), `false` on Scala 3 (root class)

### AnonymousInstance architecture

`AnonymousInstance` lives inside the `Classes` trait, alongside `CaseClass`, `SingletonValue`, etc. It provides compile-time anonymous subtype instantiation — `new Foo with Bar { override def ... }` — for use cases like mocking and proxy generation.

**Shared code** (`Classes.scala`):
- `AnonymousInstanceError` sealed trait with 9 error variants (rendered to strings at API boundary)
- `MethodClassification` with 4 variants: `MustOverride`, `MayOverride`, `CannotOverride`, `DiamondConflict`
- `ClassifiedMethod` pairs a `Method` with its classification and declaring type
- `OverrideContext` provides `self: Expr_??` (this reference + novel type), `method: UntypedMethod`, `parameters: List[Expr_??]`, `returnType: ??`, `typeParameters: List[??]`, `returnsThisType: Boolean`
- `returnType`/`typeParameters`/`returnsThisType` are supplied by the platform `unsafeNewSubtype` (via the `UntypedOverride.body` callback `(self, params, returnType, typeParams, returnsThisType)`), resolved against the freshly synthesized member — so a generic override `def f[T](t: T): String` sees `returnType = String` (not `Any`), and `def emptyList[T]: List[T]` can name `T` via `typeParameters` (Issue A)
- `returnsThisType` is the gate for fluent (`def chain: this.type`) methods: `returnType` is the widened parent (indistinguishable from `def f: Parent` by `=:=`/`<:<`), so a body returns `self` iff `returnsThisType` is true
- `OverrideBody` functional interface for override body callbacks
- `AnonymousInstance[A]` class view with `parse`, `parseWithMixins`, `construct`
- Validation: rejects final/sealed types, checks constructor accessibility, at most one class parent
- Scala 2 override parameters (untyped refs) are typed through the `Method` chain with the override's own type parameters applied (`OnInstance` → `ApplyTypes` → the resolved `NeedsValues`), so they conform to what a body forwarding to the same method gets as `p.tpe` - no cast needed. A parameter typed with the instance's abstract type member (`ev: this.TC[T]`) is a projection there (`Alg[F]#TC[T]`): `UntypedParameters.withoutExistentials` replaces the existential's quantified instance (`_1`) with its type
- Refined/intersection targets: `parseWithMixins` splits `A` (and mixins) into class parts via the `private[hearth]` hook `UntypedType.refinementParents` (Scala 2 `RefinedType` parents; Scala 3 peels `Refinement`/`AndType`), so `classParent`/`traitParents` never hold a refinement
- Type members: `abstractTypeMembers: List[AnonymousInstance.TypeMember]` (`name`, `declaredIn`, `isFixed`, `isTypeConstructor`) from the `private[hearth]` hook `UntypedType.abstractTypeMembers(target, parents)`; members fixed by a refinement alias are emitted by the platform automatically, the rest need `AnonymousInstance.TypeMemberDefinition` (`Alias(??)` / `SameAsIn(Expr_??)`) in the 4-argument `construct` (validated: missing → `AnonymousInstanceError.MissingTypeMemberDefinition`, fixed/unknown names, `Alias` of a type constructor). The new types live in `object AnonymousInstance` (nested scope, binary compatible); the 3-argument `construct` delegates with `Map.empty`

**Platform-specific tree generation** (in `UntypedTypesScala2.scala` / `UntypedTypesScala3.scala`):
- `unsafeNewSubtype` generates anonymous class trees
- Scala 2: quasiquotes `q"new $parent(..$args) with ..$traits { ..$overrides }"`
- Scala 3: `Symbol.newClass` + `ClassDef.apply` via Java reflection (avoiding `@experimental`)
- Scala 3: prepends `AnyRef` when first parent is a trait (required by `Symbol.newClass`)
- Type members: `unsafeNewSubtype` has a 6-argument overload taking `List[UntypedTypeMemberDefinition]` (`AliasTo` / `SameAsIn`); the old 5-argument one delegates with `Nil`. Refined parents are stripped and refinement aliases emitted as `type` members. Scala 2: `TypeDef`s in the quasiquote body (type-constructor aliases get fresh by-name type params; `SameAsIn` is `Select(source, TypeName)`). Scala 3: `Symbol.newTypeAlias` via reflection when the compiler has it (not on 3.3 LTS, where `experimentalReflect.compilerNewTypeAlias` calls the compiler's `Symbols.newSymbol` with a `TypeAlias` info, as later compilers implement it) + `TypeDef(sym)`; a type-constructor `SameAsIn` alias is eta-expanded to a `TypeLambda` (a bare `src.F` is not seen as implementing `F[T]`)
- Scala 2: a member type that mentions the parent's inner types (`F[this.T]`) is read relative to the owner's `this` with the owner's type parameters substituted from the parents' base type; its type constructor is emitted as an attributed reference (`gen.mkAttributedRef`) to the `TypeRef`'s own symbol (`typeSymbol` would dealias `type W[A] = Any` to `Any`; a non-static alias is dealiased with its arguments instead), because a `TypeTree` of an unapplied type constructor inside `AppliedTypeTree` is retyped as `Any` ("Any does not take type parameters"). One helper (`typeConstructorTree`) serves both this and the types mentioning the override's own earlier parameters (`f.Out`, emitted by name)
- Member-shape handling (Issue B): symbolic names use the symbol's encoded name (`$plus`, not a fresh `TermName("+")`); `implicit`/`using` clauses keep their modifier; abstract `val` targets emit a `val` (Scala 3: `Symbol.newVal` + `declaredFields`); `this.type` returns are retargeted to the synthesized subtype's `this.type` (Scala 2: `tq"this.type"`; Scala 3: `replaceResult` onto `This(cls).tpe`, detected via `Symbol.tree` returnTpt being a `ThisType`) and signalled to the body via `OverrideContext.returnsThisType`; context-function returns (`B ?=> C`) are detected via `Symbol.tree` returnTpt (`scala.ContextFunctionN`) and `truncateToResult` strips the desugared trailing `using` clause that Scala 3.8.4 introduces (no-op on 3.3 LTS, which does not desugar)

**Test infrastructure:**
- `hearth-tests/src/main/scala/hearth/typed/AnonymousInstanceFixturesImpl.scala` — shared fixtures
- `hearth-tests/src/main/scala-2/hearth/typed/AnonymousInstanceFixtures.scala` — Scala 2 macro bridges
- `hearth-tests/src/main/scala-3/hearth/typed/AnonymousInstanceFixtures.scala` — Scala 3 macro bridges
- `hearth-tests/src/test/scala/hearth/typed/AnonymousInstanceSpec.scala` — cross-platform tests (incl. refined types and type members)
- `hearth-tests/src/main/scala/hearth/examples/anonymous_instances.scala` — test data classes

### DestructuredExpr architecture

`DestructuredExpr` is inlined into the `Exprs` / `ExprsScala2` / `ExprsScala3` traits (not a separate trait). It provides semantic expression decomposition where method calls are resolved against Hearth's `Method` API.

**Shared code** (end of `Exprs.scala`):
- `DestructuredExpr` sealed trait with node types: `MethodCall`, `Lambda`, `Lambda.ParamRef`, `Literal`, `Singleton`, `Block`, `Varargs`, `ValDefinition`, `LocalReference`, `Import`, `LocalDefinition`, `NonDestructurable`
- `MethodCall.Applied` sealed trait: `AppliedInstance`, `AppliedTypes`, `AppliedValues`; `MethodCall.receiver` sees through implicit-class/implicit-conversion wrappers (Scala 2 `Ops(x).m` and Scala 3 extension `m(x)` both give `x`)
- Bindings with identity: `Binding` (deliberately NOT sealed - a sealed parent of the nested `Lambda.Param` breaks downstream Scaladoc with a CyclicReference) = `Lambda.Param` | `LocalBinding`; a definition and all its references share the same instance (compare with `eq`). `LocalBinding.isExternal` = defined outside the parsed tree (pre-registered by `dstrExternalBindings`); `LocalBinding.rhs` (lazy, set through `private[hearth] var parseRhs`) = the `ValDefinition`'s rhs, or for an external binding the definition's rhs (Scala 3 `Symbol.tree`, incl. inline proxies `X_this`, flagged by `LocalBinding.isInlineProxy` read from the compiler's `InlineProxy` flag via reflection; Scala 2 the `ValDef` in `c.enclosingMethod`, re-typed with `c.typecheck` as that tree is pre-typer)
- `findReferences(bindings)` / `references(binding)` / `Lambda.unusedParams` walk the COMPLETE raw tree (also inside `NonDestructurable`) by symbol identity, via the `private[hearth]` hook `Expr.destructuredReferences` (on the nested `ExprModule`, NOT a top-level `Exprs` member - binary compat)
- `skipContextualWrappers` peels Scala 3 contextual lambdas (`Lambda.isContextual`) and blocks binding only implicit/synthetic vals
- `position: Option[Position]` on every node; `MethodCall.plainPrint` is `instance.method[T](args)` (constructors `new T(args)`)
- `FieldPath`, `FieldPathSegment`, `LambdaInfo` convenience types
- `DestructuredExpr.parse`, `parseUntyped`, `extractFieldPath`, `extractLambda`
- `protected def destructureExpr` — abstract platform hook

**Platform-specific parsing** (end of `ExprsScala3.scala` / `ExprsScala2.scala`):
- `dstrImpl` — recursive tree walker that resolves `Method` by symbol equality (`method.symbol == tree.symbol`); its `Map[Symbol, Binding]` environment holds lambda params, block vals (`dstrWithBlockBindings`) and external locals
- `dstrStatements` — block statements: `ValDef` → `ValDefinition`, `Import` → `Import` (selectors normalized: `*`, `a => b`, `a => _`, `given`), `DefDef`/`ClassDef`/`TypeDef`/module → `LocalDefinition`
- Scala 3: `Inlined` with non-empty bindings is kept as a `Block`; `Typed` ascriptions are stripped (as on Scala 2)
- `dstrFlattenCall` — peels `Apply`/`TypeApply` chains to extract core term + call steps
- `dstrTryConstructor` (Scala 2) / inline case in `dstrTryMethodCall` (Scala 3) — handles `Select(New(tpt), <init>)` constructor calls, resolving via `UntypedMethod.constructors`. On Scala 2, runs before the `coreSym` guard since `c.untypecheck` may strip symbols
- `dstrTryMethodCall` — resolves the method from `UntypedMethod.methods(qualifierType)`
- Lambda parameters tracked via `Map[Symbol, Lambda.Param]` so `Ident` references become `ParamRef`
- Scala 3: handles `Flags.ExtensionMethod` where receiver is first value argument (context functions)
- Types are widened on both platforms to avoid singleton types (`p.type`)
- Scala 3 polymorphic lambdas are a `Lambda` with `typeParams` (set after construction, like `contextual`, to stay binary compatible - no new node): before 3.10 they are an anonymous `PolyFunction` class (`dstrPolyLambdaApply`), since 3.10 a type-param-only closure returning a closure (merged in `dstrLambda`). Calls `f[A](a)` resolve to the synthesized `PolyFunctionApply` (`UntypedMethodsScala3`, listed by `unsortedMethods` for poly function types, always with a `[A](x$1: A): R` signature); 3.10's `f.apply[A].apply(a)` is flattened in `dstrFlattenCall`. `UntypedType.polyFunctionSignature` normalizes both refinement shapes (also used by `Type.plainPrint`)

**Test infrastructure:**
- `hearth-tests/src/main/scala/hearth/typed/DestructuredExprsFixturesImpl.scala` — shared fixtures
- `hearth-tests/src/main/scala-2/hearth/typed/DestructuredExprsFixtures.scala` — Scala 2 macro bridges
- `hearth-tests/src/main/scala-3/hearth/typed/DestructuredExprsFixtures.scala` — Scala 3 macro bridges
- `hearth-tests/src/test/scala/hearth/typed/DestructuredExprsSpec.scala` — cross-platform tests (incl. bindings, references, receivers)
- `hearth-tests/src/test/scala-3/hearth/typed/DestructuredExprsScala3Spec.scala` — Scala 3-only context function / extension tests
- `hearth-tests/src/main/scala/hearth/examples/parsed_exprs.scala` — test data + DSL extensions (implicit class) + `grammar_dsl` (block-shaped DSL)
- `hearth-tests/src/main/scala-3/hearth/examples/parsed_exprs-s3.scala` — Scala 3-only context function DSL extensions

### semiEval / semiQuote / EvalOverride / QuoteOverride

**`semiEval`** evaluates expression trees at macro time via reflection. Returns `Either[NonEmptyVector[String], A]` (aggregated errors).

- `Expr.semiEval[A](expr)` — no overrides, evaluates using built-in reflection
- `Expr.semiEval[A](expr, overrides)` — custom evaluation dispatch by `UntypedType`
- `EvalOverride[A] = Option[Expr[A] => Either[String, A]]` — per-type evaluation override
- Overrides are checked at the top of `evalWithLocals` before default pattern matching
- Internal `SemiEval` keeps `Either[NonEmptyVector[String], Any]` for error aggregation; joined to `String` at the public API boundary

**`semiQuote`** converts runtime values to expression trees at macro time (inverse of `semiEval`). Returns `Either[String, Expr[A]]`.

- `Expr.semiQuote[A: Type](value)` — no overrides
- `Expr.semiQuote[A: Type](value, overrides)` — custom quoting dispatch by `UntypedType`
- `QuoteOverride[A] = Option[A => Either[String, Expr[A]]]` — per-type quoting override
- Shared implementation in `ExprCodecDerivation.semiQuoteInternal`: override → built-in ExprCodec → singleton → case class → enum
- `semiQuoteCaseClass`: decomposes via `Product.productElement`, recursively quotes fields, constructs via `CaseClass.construct[Id]`
- `semiQuoteEnum`: dispatches by `value.getClass.getSimpleName`, recursively quotes child, `.upcast[A]`

**Types/companions** (`EvalOverride`, `QuoteOverride`) defined in `Exprs.scala` after `ExprCodecImplicits1`.

### ExprCodec derivation

`ExprCodec.derived[A]` provides semi-automatic derivation of `ExprCodec` instances for case classes, sealed traits, and singletons. The user calls it explicitly inside their macro; it is NOT an implicit.

**Shared derivation logic** (`hearth-compiletime/src/main/scala/hearth/typed/ExprCodecDerivation.scala`):
- `deriveExprCodecInternal[A: Type]: ExprCodec[A]` — builds override maps via `buildOverrideMaps`, then returns codec using `semiQuoteInternal` for `toExpr` and `Expr.semiEval` with overrides for `fromExpr`
- `buildOverrideMaps` — recursively traverses the type, tries `trySummonExprCodec[F]()` for each nested type, creates `EvalOverride`/`QuoteOverride` from found implicits, caches by `UntypedType` with `=:=` lookup
- `trySummonExprCodec` — abstract, implemented per-platform. Uses native implicit search APIs to bypass cross-quotes staging level constraints
- `lookupBuiltInExprCodec` — hardcoded type equality checks for primitives, `String`, `BigInt`, `BigDecimal`, `Data`

**Platform-specific implicit summoning:**
- Scala 2 (`ExprsScala2.scala`): constructs `ExprCodec[F]` type via `appliedType(exprCodecTypeConstructor, Type[F].tpe)`, searches with `c.inferImplicitValue`, evaluates found expression with `Expr.semiEval`
- Scala 3 (`ExprsScala3.scala`): finds `ExprCodec` symbol via `Symbol.requiredClass`, constructs applied type via `typeRef.appliedTo`, searches with `Implicits.search`, evaluates with `Expr.semiEval`

**Entry points:**
- Scala 2 (`hearth-compiletime/src/main/scala-2/hearth/typed/ExprsCompat.scala`): `ExprCodec.derived[A]` is a `macro def` backed by `ExprCodecDerivationMacros`, which generates a tree calling `deriveExprCodecInternal[A]`
- Scala 3 (`hearth-compiletime/src/main/scala-3/hearth/typed/ExprsCompat.scala`): `ExprCodec.derived[A]` is an `inline def` that calls `deriveExprCodecInternal[A]` directly

**Mixed into MacroCommons** via `ExprCodecDerivation` trait in `MacroTypedCommons`.

**Test infrastructure:**
- `hearth-tests/src/main/scala/hearth/examples/expr_codecs.scala` — test data (case classes, sealed traits, singletons, `DataHolder` with `Data` field)
- `hearth-tests/src/main/scala/hearth/typed/ExprCodecFixturesImpl.scala` — shared round-trip fixtures
- `hearth-tests/src/main/scala-2/hearth/typed/ExprCodecFixtures.scala` — Scala 2 macro bridges
- `hearth-tests/src/main/scala-3/hearth/typed/ExprCodecFixtures.scala` — Scala 3 macro bridges
- `hearth-tests/src/test/scala/hearth/typed/ExprCodecSpec.scala` — cross-platform tests (7 tests)

### Annotation type preservation

Annotations on Scala 2 require `c.untypecheck(ann.tree)` before splicing (mixing typed and untyped trees crashes the compiler). This strips type information from the tree.

**Fix:** `annotationTypes: List[UntypedType]` on `UntypedParameter`, `UntypedMethod`, and `UntypedType` captures `ann.tree.tpe` before `c.untypecheck`. The typed layer uses `UntypedExpr.as_??(expr, knownType)` to wrap with the correct type. As a result, `ann.Underlying =:= Type[MyAnnotation]` works cross-platform without platform-specific code.

Annotation values (e.g., `@MyAnnotation(42)`) can be structurally extracted via `DestructuredExpr.parseUntyped(ann.value.asUntyped)` — constructor calls are destructured as `MethodCall` with constructor args as `AppliedValues`.

## Skills

Skills for contributing to Hearth are available in [contributing documentation](docs/contributing/_index.md).
Skills for using Hearth live in [kubuszok/agent-skills](https://github.com/kubuszok/agent-skills) - see
[User documentation and agent skills](#user-documentation-and-agent-skills).

The bug fix workflow is documented in [instruction for fixing a bug](docs/contributing/instruction-for-fixing-a-bug.md).
