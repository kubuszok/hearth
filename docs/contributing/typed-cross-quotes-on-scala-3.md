# Typed (symbol-aware) Cross-Quotes on Scala 3

The **default** mode of the Scala 3 Cross-Quotes compiler plugin since 0.4.8 (it was introduced as an opt-in with
`typed=true`). The old pre-typer phase (`CrossQuotesPhase`) stays as a fallback, selected with
`-P:hearth.cross-quotes:typed=false`, for users whose macros the typed mode cannot compile yet.

It is implemented in `hearth-cross-quotes/src/main/scala-3/hearth/cq/CrossQuotesTypedPhase.scala`; the option is parsed
by `CrossQuotesSettings.parseTypedSettingForScala3` (`true` unless `typed=false` is passed; `typed`/`typed=true` are
accepted), and `CrossQuotesPlugin.init` registers either the typed phase or the old one, never both.

## Why

The old Scala 3 plugin phase (`CrossQuotesPhase`, now the `typed=false` fallback) runs between the parser and the typer, so it can only look at
syntax:

- it rewrites everything that *looks like* `Expr.quote`, `Expr.splice`, `Type.of`, `Type.CtorN.of`, e.g. a local
  `object Expr { def quote ... }` in a macro bundle, or an `Expr.quote(4)` that has nothing to do with macros;
- it has to guess where the `Type[A]` values that quotes need come from: context bounds, `implicit` parameters,
  implicit vals in enclosing blocks and templates, imports of names listed in `ImportedCrossTypeImplicit`
  (`Underlying`, `Returned`, ...). Anything it does not recognize fails later with a missing `scala.quoted.Type`.

The typed mode decides **after the typer, by symbol**.

## How it works

The phase `hearth:cross-quotes-typed` runs after `typer` and before `posttyper`, so Pickler (TASTy) and Staging see
real quotes. It is a `PluginPhase` that rewrites the whole unit in `transformUnit` with a `TreeMapWithImplicits`
(the tree map Staging uses, which keeps the implicits of enclosing blocks, parameters and imports in the context).

1. **Matching.** `CrossQuotesStubs.resolve` looks up the `@compileTimeOnly` stubs: `ExprCrossQuotes.quote`/`splice`,
   `TypeCrossQuotes.of`, and `of` of `Type.CtorN`, `Type.CtorN.Bounded`, `Type.CtorN.UpperBounded` (N = 1..22) and
   `Type.CtorK1`. Only calls whose `fn.symbol` is one of them are rewritten. Units compiled without Hearth on the
   classpath are left alone.
2. **The `MacroCommons` instance.** It is the prefix of the `Expr`/`Type` value the stub was selected from
   (`this.Expr.quote` gives `this`), also when a Scala 3 bundle overrides that value with an `object`. `CrossQuotes`
   is selected from it.
3. **Trees.** The same shapes `QuotesAndSplices` produces for native quotes (identical on 3.3, 3.9 and 3.10):

    ```scala
    // Expr.quote[A](body)
    { given casted$T$N: scala.quoted.Type[T] = <Type[T] found by implicit search>.asInstanceOf[...]
      hearth.fp.ignore(<local implicit Type values in scope>)
      val quotes$macro$N: scala.quoted.Quotes = this.CrossQuotes.ctx[scala.quoted.Quotes]
      '{ body }.apply(quotes$macro$N).asInstanceOf[this.Expr[A]] }
    // Expr.splice[A](expr)
    ${ (quotes: Quotes) ?=> this.CrossQuotes.nestedCtx(using quotes)(expr.asInstanceOf[scala.quoted.Expr[A]]) }
    // Type.of[A]
    scala.quoted.Type.of[A](using quotes).asInstanceOf[this.Type[A]]
    // Type.CtorN.of[F] (Bounded.of/UpperBounded.of pass their bounds instead of Nothing/Any)
    new this.Type.CtorN.Bounded.Impl[Nothing, Any, ..., F]()(using scala.quoted.Type.of[Nothing], ..., scala.quoted.Type.of[F])
    // Type.CtorK1.of[F]
    new this.Type.CtorK1.Impl[F]()(using scala.quoted.Type.of[F])
    ```

    A quote, `Type.of` or `Ctor.of` inside a splice uses the `Quotes` of that splice's closure (as the typer would
    pick for native quotes); outside of splices it uses `CrossQuotes.ctx`. The quote's body type is the widened
    type of the body (what the typer infers for `'{ body }`), not the stub's `A`, and it is set with `withBodyType`
    rather than an ascription (a `TypeTree` healed by Staging into an applied type cannot be unpickled as a path).
    `ctx.compilationUnit.needsStaging` is set, otherwise Staging and PickleQuotes skip the unit.
4. **`scala.quoted.Type` tags.** Level checks and type healing are left to the compiler's Staging. For each abstract
   type or type parameter defined outside the quote and used at its level (aliases are dealiased; types of
   `MacroCommons` itself, definitions inside enclosing quotes and the contents of splices are skipped) the phase
   searches for Hearth's evidence with a real implicit search and emits a `given scala.quoted.Type[T]` before the
   quote:
    - `Type[T]` for proper types, `Type.CtorN[F]` for `F` with N proper parameters, `Type.CtorK1[F]` for
      `F[_[_]]` (HK evidences are converted with `CrossQuotes.untypedToQuotedType(found.asUntyped)`),
    - no tag when the evidence is already a `scala.quoted.Type` (Scala 3-only bundles, where `Type` is an alias),
    - the search runs under `atPhase(thisPhase)` (MiniPhase transforms run with `ctx.phase` set to the next phase,
      where implicit search asserts) and `allowsImplicitSearch = true`.

    This covers context bounds, implicit/`using` parameters of methods and classes, block-local implicits and
    imported ones (`import e.Underlying as U`) without any list of names.
5. **Exclusions** (what the old plugin did by hand):
    - an implicit val/def is not used in its own definition (`implicit val A: Type[A] = Type.of[A]` cannot summon
      itself) - passed as `ignored` to the search on Scala 3.9+, filtered out of the result on 3.3;
    - a block-local val defined after the call is not used (it would be a forward reference);
    - a quote nested in a splice of another quote does not get its own tag for a type the enclosing call already
      tagged: Staging then heals it with the enclosing tag. A tag defined inside the splice would be out of scope when
      the enclosing quote is pickled (`unresolved symbols: given instance casted...`).
6. **Inline methods.** Calls of an inline method are expanded from the body the typer stored in its `BodyAnnot`, not
   from the `rhs`, so that body is rewritten too.
7. **Unused warnings.** The old plugin gives every quote a `given` for each implicit `Type` in scope, so values like
   `implicit val IntType: Type[Int] = Type.of[Int]` (often written for Scala 2) count as used. The typed mode does
   not need them for concrete types, so it references the local implicit `Type`/`Type.CtorN`/`Type.CtorK1` values
   visible at a rewritten call once with `hearth.fp.ignore(...)`, as the old plugin did; otherwise such code would
   start failing on `-Wunused:locals`.

## One plugin jar for all compiler versions

Hearth publishes one `hearth-cross-quotes_3` jar built with the LTS compiler, and it has to run on every later Scala 3
compiler: 3.3, 3.9, 3.10, and the ones that are not released yet. Compiler internals are not binary compatible across
these versions, so **the plugin may only call compiler methods that every supported compiler has with the same JVM
signature**. Where there is no such method, the plugin finds out at runtime which shape the running compiler has and
calls that one - never a method that only some compilers have. Everything that needed care is in `CompilerApi`
(`hearth-cross-quotes/src/main/scala-3/hearth/cq/CompilerApi.scala`):

- the helpers of the implicit class `tpd.TreeOps` (`appliedTo`, `appliedToType(s)`, `appliedToArgs`, `select`, `cast`,
  `existsSubTree`, `filterSubTrees`) are not called: Scala 3.11 turned `tpd.TreeOps` into extension methods
  ([scala/scala3#27692](https://github.com/scala/scala3/pull/27692)), and the 0.4.8 snapshots crashed on 3.11 nightlies
  with `NoSuchMethodError: tpd$.TreeOps`. `CompilerApi` rebuilds them (`applyTo`, `applyToTypes`, `selectName`,
  `selectType`, `castTo`, `hasSubTree`, `subTreesWhere`) from `tpd.Apply`, `tpd.TypeApply`, `tpd.Select`,
  `tpd.TypeTree` and tree traversers, with the same results for the trees the phase builds. The typed phase imports
  `tpd.{TreeOps as _, *}`, so calling a `TreeOps` helper there does not compile;
- the helpers of `TypeApplications` on types (`appliedTo`, `typeParams`, `argInfos`) are called by reflection, as
  `TypeApplications$.<name>$extension` (up to 3.10) or `Types$.<name>` (3.11+), looked up once per compiler run.
  They are not rebuilt, because what they do differs between compilers (e.g. how `appliedTo` reduces type lambdas) and
  the plugin has to do what the running compiler does. `CompilerApi` calls them `typeApplied`, `typeParameters`,
  `typeArguments`; a compiler that has neither shape stops with an error that names the missing method;
- `Typer.inferImplicitArg` is called by reflection (3.9 added an `ignored: Set[Symbol]` parameter);
- `Type#derivesFrom(cls)` is not called (3.9 added a defaulted parameter; the jar failed with `NoSuchMethodError`) -
  `classSymbols.exists(_.derivesFrom(cls))` on the symbol denotation is used instead;
- `TypeRef(prefix, sym)`/`TermRef(prefix, sym)` are not called (they fail with `Names$Designator` on later
  compilers) - `prefix.select(sym)` or `TermRef(prefix, name, denotation)` is used instead.

`scripts/check-cross-quotes-plugin-linkage.scala` lists every class, field and method outside of the plugin that the
compiled plugin refers to, and looks each of them up in a given compiler's JARs, the way the JVM resolves them:

```bash
sbt --client "hearthCrossQuotes/compile"
scala-cli run scripts/check-cross-quotes-plugin-linkage.scala -- \
  --plugin hearth-cross-quotes/target/jvm-3/classes --scala 3.9.0 --scala 3.10.1 --scala <newest nightly>
```

References that even the baseline compiler (3.3.9, `--baseline`) does not resolve are ignored, so only what a compiler
lacks compared to the LTS one is reported. `scripts/cross-quotes-smoke-test/run.sh <scala version> <hearth version>
[plugin jar]` compiles a small `@CrossMacroBundle`/`@CrossMacro` macro with a raw `dotc` of any version (nightlies
included, which build tools refuse), then code expanding it, and runs it. The scheduled workflow
`.github/workflows/scala-3-forward-compatibility.yml` runs both against the newest Scala 3 nightly and release every
week (and on demand), so a compiler change that breaks the plugin shows up before a release with it.

Any new compiler API used by the plugin has to pass the linkage check against the Next-LTS and Next compilers and the
newest nightly, and be tested on the Next-LTS and Next tiers (`quick-test-next-lts`, `quick-test-next`), which run the
jar built at the LTS version.

## Tests

Every Scala 3 row of the build (the library itself, `hearth-tests` on all platforms and tiers, the sandwich tests)
uses the typed mode, because it is the default. Two more rows keep the old phase tested, compiling and running the
whole `hearth-tests` suite with `typed=false`:

| Row                           | Scala  | Aliases                                                            |
|-------------------------------|--------|--------------------------------------------------------------------|
| `hearthTestsUntypedCq`        | 3.3.9  | `quick-clean-untyped-cq ; quick-test-untyped-cq` (also run by `ci-jvm-3`) |
| `hearthTestsUntypedCqNextLts` | 3.9.0  | `quick-clean-untyped-cq-next-lts ; quick-test-untyped-cq-next-lts` |

They compile `src/test/scalajvm/` too, so they run every test of the LTS JVM row, but not `src/*/scala-typed-cq-3/`:
tests that only the typed mode can pass (lookalike `Expr.quote`, `Expr.splice` and `Type.of` in a macro bundle and
outside of macro code), which every other Scala 3 row compiles.

With `typed=false` the plugin still runs a small post-typer phase, `hearth:cross-quotes-evidences`
(`CrossQuotesTypedPhase(evidencesOnly = true)`): it materializes `Type.Ctor.Of`, and gives the native quotes the
`scala.quoted.Type` of the type constructors that only a type constructor evidence the pre-typer phase did not recognise
by name (e.g. a user-defined one) stands for. That works because the compiler heals quotes in Staging, after this phase,
not in the typer (see [User-defined type constructors](user-defined-type-constructors.md)).

There is no untyped row for the Next tier (3.10): the old phase works before the typer and so depends on fewer
compiler internals than the typed one, and the Next-LTS untyped row already runs the LTS-built jar on a later compiler.

Results of the opt-in phase, before it became the default (the rows were then called `hearthTestsTypedCq*`), on
2026-12-23:

- `hearthTestsTypedCq` (3.3.9): 2198 tests passed - the 2196 tests of `hearthTests` plus the 2 typed-only ones.
  The default-mode `hearthTests` still passes (2196);
- `hearthTestsTypedCqNextLts` (3.9.0, same plugin jar): 2294 tests passed;
- `hearthTestsTypedCqNext` (3.10.2-RC2, same plugin jar): the main sources compile; the test sources fail with
  "Recursion limit exceeded" in `ExprsSpec` (`testLazyValHolders300`) - **the same failure as the default mode**
  on that tier. It was the 3.10 fuel limit on deeply nested expressions (see "Running the regression tiers" in
  [Guidelines for tests](guidelines-for-tests.md)), hit by the fixture's 300-element `+` chain, unrelated to
  Cross-Quotes; the fixture now builds a balanced sum. With `ExprsSpec.scala` excluded from both rows, the typed row passes 1517 tests and the default row
  1515 (the difference is the 2 typed-only tests);
- the typed-only tests do not compile in the default mode (`Found: (20 : Int) Required: Expr[A]` for the lookalike
  `Expr.quote(Expr.splice(20))`, `Found: Type[Int] Required: String` for the lookalike `Type.of[Int]`).

### Hearth itself and downstream projects in typed mode

To check that the typed mode can replace the default one everywhere, on 2026-12-23:

- Hearth's own library (`hearth`, Scala 3 JVM) was compiled with `typed=true`: `hearth/mimaReportBinaryIssues` passes,
  `hearthTests` (default mode) passes 2196 tests and `hearthTestsTypedCq` 2198 against it (`MioSpec`'s 50 ms timeout
  test failed once under a load average of ~40 and passed on rerun, also in the default mode);
- that build was published locally (`publish-local-for-tests`, `0.4.7-9-ge8a2e230-SNAPSHOT`) and Kindlings, Chimney
  and pipez (their `master`) were built against it with `-P:hearth.cross-quotes:typed=true` added next to every
  `hearth-cross-quotes` plugin, and their Scala 3 JVM tests run:

| Project   | Scala 3 | Command                                                   | Result                           |
|-----------|---------|-----------------------------------------------------------|----------------------------------|
| Kindlings | 3.8.4   | `test-jvm-3`                                              | 9733 tests, 0 failed             |
| Chimney   | 3.9.0   | `test` of all JVM modules (as `ci-jvm-3`, no coverage)    | 1688 tests, 0 failed             |
| pipez     | 3.8.4   | `test-jvm-3`                                              | 64 tests, 0 failed               |

  The only change any of them needed: Chimney's `-Wnonunit-statement` flags one `Expr.splice(expr)` statement
  (see the caveat below); the run turned that one warning into an info with `-Wconf:msg=unused value of type:i`.
  These runs also show the one plugin jar (built with 3.3.9) working on Scala 3.8.4.

## Caveats

- **Transparent inline calls inside `Expr.quote`.** The stub's argument is typed as ordinary code at staging level 0,
  and the typer expands `transparent inline` calls only at level 0, so such a call is expanded while compiling the
  macro, not when the quote is spliced. Non-transparent inline calls are fine (the Inlining phase runs later and
  respects levels). Shared code cannot use `transparent inline` anyway (Scala 2).
- **`-Wnonunit-statement`.** `Expr.splice(expr)` used as a statement inside `Expr.quote` (with a non-`Unit` type) is
  reported as "unused value of type A": the typer sees a call of the stub returning `A`, and the lint runs in the
  typer, before this phase. The default mode does not warn, because the typer sees a native splice, which the lint
  skips. Writing `val _ = Expr.splice(expr)` avoids it. (Chimney has one such statement.)
- **Errors.** A missing tag is reported by Staging as "Reference to A within quotes requires a given
  scala.quoted.Type[A]", at the exact position. It could be pre-empted with a message naming Hearth's `Type[A]`.
- **Mutually recursive template-level implicit `Type`s of abstract types** are not guarded against the lazy-init
  deadlock the old plugin guards against (concrete types never need a tag, so this needs implicit `Type`s of abstract
  types that summon each other).
- `Type.CtorN[F]` evidence is searched with `Nothing`/`Any` bounds; an `UpperBounded`/`Bounded` evidence of `F` is
  not found (the old plugin did not recognize it either).

### Results with the typed mode as the default

On 2026-12-23, with the library itself (`hearth` on JVM, JS and Native) compiled in the typed mode:

| Row                           | Scala   | Mode      | Result                                                        |
|-------------------------------|---------|-----------|---------------------------------------------------------------|
| `hearthTests`                 | 3.3.9   | typed     | 2214 passed (incl. the 2 typed-only tests)                    |
| `hearthTestsUntypedCq`        | 3.3.9   | untyped   | 2212 passed (the same tests without the 2 typed-only ones)    |
| `hearthTests2`                | 2.13.16 | -         | 1969 passed                                                   |
| `hearthSandwichTests` / `2`   | 3.3.9 / 2.13.16 | typed / - | 9 / 10 passed                                                 |
| `hearthTestsNextLts`          | 3.9.0   | typed     | 1766 passed (this row does not compile `src/test/scalajvm/`)  |
| `hearthTestsUntypedCqNextLts` | 3.9.0   | untyped   | 2308 passed                                                   |
| `hearthTests2NextLts`         | 2.13.18 | -         | 1492 passed                                                   |
| `hearthSandwichTestsNextLts`  | 3.9.0   | typed     | 9 passed                                                      |

`hearth/mimaReportBinaryIssues` (and `hearth2`, `hearthMicroFp`, `hearthBetterPrinters`) passes, and the JS and
Native test sources of `hearth-tests` compile. The timing tests `MioSpec` (50 ms timeout) and
`DirectStyleExecutorSpec` (thread reuse) failed once each under a load average of ~24, unrelated to Cross-Quotes; the
final `quick-clean ; quick-test ; quick-test-untyped-cq` passed without failures.

## Binary compatibility

Nothing in the published library changes: no file of `hearth`, `hearth-micro-fp`, `hearth-better-printers` or
`hearth-munit` is touched. The stubs that the typed mode matches are the existing `@compileTimeOnly` methods, the trees
it emits call existing public members (`CrossQuotes.ctx`, `CrossQuotes.nestedCtx`,
`CrossQuotes.untypedToQuotedType`, `Type.CtorN.Bounded.Impl`, `Type.CtorK1.Impl`, `hearth.fp.ignore`), and the code it
generates is the same kind of code the default mode generates. `hearth-cross-quotes` itself is not checked by MiMa
(it is a compiler plugin). So the typed mode could ship in 0.4.x, first as an opt-in and then as the default.

## What remains

- Remove the pre-typer phase and its syntactic guessing (`typed=false`, the untyped test rows) once users have had a
  release or two to report problems with the typed mode.
- User-defined type constructors (`Type.CtorK2`, ...): with matching by symbol, a constructor could be recognized
  by subtype (a stub annotated or inherited from a Hearth trait) instead of by name, and its `Impl` built the same way
  as `Type.CtorN.Bounded.Impl` here; the evidence search would need a generic "HK evidence to
  `scala.quoted.Type`" conversion, which `asUntyped` already provides.
- Quotes inside inline methods may need `PrepareInlineable` (the typer calls it for native quotes there).
