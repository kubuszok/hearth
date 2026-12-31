# Generated macro entry points (`@CrossMacroBundle`, `@CrossMacro`)

User documentation: [Generated entry points](../user-guide/cross-quotes.md#generated-entry-points). This page is for
changing the generators.

## Where the code is

| Part | Scala 2 | Scala 3 |
|------|---------|---------|
| Annotations and `CrossMacroBundle[B]` builder (user-facing) | `hearth/src/main/scala-2/hearth/CrossMacroBundle.scala`, `CrossMacro.scala` | `hearth/src/main/scala-3/hearth/CrossMacroBundle.scala`, `CrossMacro.scala` |
| Generator | `hearth-cross-quotes/src/main/scala-2/hearth/cq/CrossMacroMacros.scala` (macro annotations + the check macro) | `hearth-cross-quotes/src/main/scala-3/hearth/cq/CrossMacroPhase.scala` (plugin phase between the parser and the typer) |
| Rules shared by both (entry point arguments, options, generated names) | `hearth-cross-quotes/src/main/scala/hearth/cq/CrossMacroRules.scala` | same |
| Called by generated code only | `hearth/src/main/scala-2/hearth/internal/CrossMacroCheck.scala` (`CrossMacroCheck`, `CrossMacroNotForwarded`) | - |

The implementations live in `hearth-cross-quotes`, next to `CrossQuotesMacros`, and are `private[hearth]`; only what
the generated code calls is public, in `hearth.internal`.

## Scala 2

`@CrossMacroBundle` (a class annotation, so it can add the companion object) generates
`class Bundle(val c: blackbox.Context) extends MacroCommonsScala2 with T` and
`final class WhiteboxBundle(override val c: whitebox.Context) extends Bundle(c)` in the companion object of the trait,
with forwarders: for each public method of the trait returning `Expr[R]`, `m$crossMacro` (and `m$crossMacroReceiver`
when the first parameter is an `Expr`, for entry points in implicit classes, which read the receiver with
`Expr.macroReceiver`).

`@CrossMacro` (a member annotation) turns the def into `def m(...): R = macro T.Bundle.m$crossMacro[targs]` and adds a
private `m$crossMacroCheck` with the original selection as the argument of `hearth.internal.CrossMacroCheck`.

Facts of scalac that shape it (each was checked in a prototype before the implementation):

 - Hearth's `Type[A]` alias is not accepted as a macro implementation's `WeakTypeTag` evidence, so the shared method
   cannot be the implementation itself: a forwarder takes `c.WeakTypeTag`s and passes them as `Type`s.
 - A macro implementation must be static, so it cannot be generated next to an entry point in a trait or a class; the
   forwarders are generated once, with the bundle, and every entry point (in any holder, file or module) is bound to
   them.
 - The implementation's parameter names must be the def's unless the def's parameters are synthetic, so `@CrossMacro`
   makes them synthetic (macros cannot be called with named arguments anyway).
 - Scala 2 binds a macro to a method without comparing types if the implementation takes `c.Tree`s and returns
   `c.Tree`. The forwarders do, so a wrong type is reported once, by the check member (typed through
   `CrossMacroBundle.Selection`), instead of also by the binding.
 - Scala 2 reports only the first error at a given point. The macro def's implementation reference is placed at the
   point of the selected method's name, and the check member is typed before the macro def, so when the forwarder is
   missing (a typo, an overload) only the check member's error is shown. A method that cannot have a forwarder
   (unrecognized parameter, evidence) gets a stub forwarder with the right shape (only `c.Tree`s, so it can always be
   generated) and a `@CrossMacroNotForwarded(forwarder, reason)` on the bundle class, from which the check macro
   reports the reason.
 - The tag of a macro implementation's type argument is the type of its type symbol unless it is a type parameter, so
   `m$crossMacro[List[A]]` would get a tag of `List[List.A]`; the check macro rejects such type arguments.
 - A member annotation cannot add an import, so the `macro` feature is enabled with a private member named `macros`
   (shadowing the feature's implicit value if it is imported), added once per holder, only when neither an import before
   the holder nor `-language:` enables it.
 - The check member passes the builder (`CrossMacroBundle[B].whitebox`) to the check macro, so that the user's import
   of `CrossMacroBundle` is used and the options are type-checked.
 - Every position of a macro expansion is narrowed to its point (`Macros.scala`, so that expansions pass the range
   position checks), macro annotations' included. The typer registers an `@nowarn` for the range of the annotated
   definition, which is then just its name, so with `-Wmacros:after` (which checks the inside of macro-annotated
   classes) nothing in the body was suppressed - with any macro annotation, not only Hearth's. Both annotations call
   `SyntheticSuppression.registerNowarns` on their annottees while the ranges are still known, with the annotation's
   own position: the typer then finds the suppression and registers none, and `-Wunused:nowarn` still reports unused
   ones (they are not synthetic).
 - Methods inherited from the trait's parents get forwarders too: the annotation cannot type the trait itself, but it
   can type its parents (`c.typecheck` in `TYPEmode`), read their public members' signatures and turn them into defs
   that `readMethod` reads like declared ones. Their `Expr[A]` arguments are passed as `c.Expr[Nothing]` (covariance),
   so the parent's types never have to be written in the bundle class. A signature seen from the parent type is an
   existential over the parent's `this`, and `Type.Ctor1[F]` arrives dealiased to `Type.Ctor1.Bounded[Nothing, Any, F]`.
   Self-types are not read: their members are not members of the trait, so the selection cannot reach them anyway.
 - Forwarders take a tag for every type parameter and stubs take every parameter whether they use them or not, so
   these parameters are `@unused` (macro libraries compile with `-Wunused:params` too).
 - Scaladoc runs the same annotations, but its parser wraps every documented definition in a `DocDef` (normal
   compilation does not), so the trait's body is read through `withoutDocComment`; otherwise a documented method got
   no forwarder only in `doc`.
 - A bundle trait self-typed with `MacroCommonsScala2` declares its methods with `c.Expr`/`c.WeakTypeTag` (also when
   written as Hearth's `Expr`/`Type`, which are final aliases of them there), which `CrossMacroBundle.Selection` cannot
   show as the entry point's values. `@CrossMacro` types the bundle (`isPlatformBundle`) and then checks the selection
   on the cake itself: `CrossMacroCheck.platform[B, R](builder)((b: B with MacroCommonsScala2) => result(b)(b.m(expr(b)(a),
   ...)))`, with `CrossMacroCheck.Evidences._` imported for the evidences (`result` requires its marker, so that the
   import is never unused). The check macro strips those wrappers and checks the selection as written. `@CrossMacroBundle`
   also recognizes `c.Expr[...]` and `c.WeakTypeTag[...]` written in the trait.
 - `CrossMacroBundle.Selection.anyEvidence` is bounded by `Null`: inferred as `Nothing`, it made Scala 2 report the rest
   of the body as dead code.

## Scala 3

`CrossMacroPhase` runs before the typer and rewrites untyped trees:

 - a `@CrossMacroBundle` trait gets `final class Bundle(quotes$crossMacro: Quotes) extends MacroCommonsScala3(using
   quotes$crossMacro), T` in its companion,
 - a `@CrossMacro` def becomes an `inline def` (`transparent` with `.whitebox`) whose parameters are all `inline`
   (`implicit` becomes `using`), splicing `name$crossMacro`, which contains the user's selection with the bundle in
   place of the lambda's parameter (so it is type-checked like hand-written code, with the user's positions, and
   SemanticDB records the bundle methods there),
 - a `@CrossMacro` def in an implicit class becomes an extension method next to the class (the receiver's parameter
   gets `@unused`, since the methods that used it moved out).

The annotations are removed once the trees are rewritten: resolving them in the typer is a cyclic reference when the
holder is mixed into its own package's package object (tested by `hearth.examples.adapterspkg`).

## `this` of the holder

An entry point may pass `this` as the first argument, where an implicit class passes its receiver. Scala 2 binds it to
the same `m$crossMacroReceiver` forwarder, which reads the macro application's symbol: in an implicit class it unwraps
the receiver from the prefix (`Expr.macroReceiver`), elsewhere it passes the prefix as it is. Scala 3 adds a
`this$crossMacro: Expr[Holder[T...]]` parameter to the implementation and splices `'this`.

On Scala 3 the implementation of an entry point in a class or a trait is in its companion object, where the holder's
type aliases are not in scope, so the plugin expands them in the implementation's types (`dealiased`). Abstract type
members cannot be expanded.

## The plugin and suspended compilation units

A Scala 3 unit calling a macro defined in the same compilation is suspended and compiled again in a later run, from
the parser on, with the same `CompilationUnit`, which still holds its typed tree from the earlier run. Phases before the
typer must not call `super.run` (a `MiniPhase` transforms `tpdTree` there): walking that tree brings the old run's
symbols into the new one, and the typer then reports the unit's own definitions as "already defined". None of the
plugin's pre-typer phases (`CrossQuotesPhase`, `GenerateCtorPhase`, `CrossMacroPhase`) calls it; the case is tested in
`CrossMacroCompileErrorsSpec`.

## Tests

| What | Where |
|------|-------|
| Every supported shape, both versions | `hearth-tests/src/main/scala/hearth/CrossMacroFixtures.scala` (the bundle trait and entry points in one shared file), `hearth-tests/src/test/scala/hearth/CrossMacroSpec.scala` |
| `this` of class (22 type parameters of distinct types, chained builders, implicit-only parameter list, bundle methods declaring supertypes), trait and object holders; holder type aliases; `&` self-types (`with` in `scala-lts-3`, as 3.10 cannot parse it) | `hearth-tests/src/main/scala/hearth/CrossMacroThisFixtures.scala`, `hearth-tests/src/test/scala/hearth/CrossMacroThisSpec.scala` |
| Scala 3-only: extension blocks (top-level, in an object), `given` | `hearth-tests/src/main/scala-3/hearth/CrossMacroScala3Fixtures.scala`, `hearth-tests/src/test/scala-3/hearth/CrossMacroScala3Spec.scala` |
| Inherited methods, 22 type/value parameters of distinct types, receivers left out | `hearth-tests/src/main/scala/hearth/CrossMacroFixturesParent.scala`, `hearth-tests/src/test/scala/hearth/CrossMacroInheritedSpec.scala` |
| Entry points in another compilation than the bundle | `hearth-tests/src/test/scala/hearth/CrossMacroOtherModule.scala`, `CrossMacroOtherModuleSpec.scala` - left out of the Scala 3.9.0 rows (`withoutBundlesFromEarlierCompilations` in `build.sbt`): 3.9.0 crashes in the backend ("Cyclic reference involving trait CrossQuotesModule") on any code, hand-written too, that creates a Hearth bundle compiled in an earlier compilation - another module, or an incremental build of the same module (e.g. from the sbt 2 disk cache) (fixed for 3.9.1) |
| The `macro` feature with and without an import (Scala 2) | `hearth-tests/src/main/scala/hearth/examples/adaptersnoimport/`, `hearth-tests/src/main/scala-2/hearth/examples/adaptersimport/` |
| `Expr.macroReceiver` (Scala 2) | `hearth-tests/src/test/scala-2/hearth/CrossMacroScala2Spec.scala` |
| Every reported mistake, both versions (in a separate compiler, because `compileErrors` runs neither macro annotations nor the plugin) | `hearth-tests/src/test/scalajvm/hearth/CrossMacroCompileErrorsSpec.scala` |
| Scaladoc of documented bundles and entry points (Scala 2; Scala 3 Scaladoc reads TASTy, so neither the annotations nor the plugin run in it) | `hearth-tests/src/test/scalajvm/hearth/CrossMacroCompileErrorsSpec.scala` (`NegCompiler.scaladoc`) |
| Shared rules | `hearth-tests/src/test/scala-2/hearth/cq/CrossMacroRulesSpec.scala` |

### Every supported way of wiring an entry point

The macro wiring suite (`hearth-tests/src/{main,test}/scala*/hearth/macrowiring/`) wires one shared trait,
`MacroWiringFixturesImpl`, in every way users can, and `MacroWiringSpec` (Scala 3-only ways: `MacroWiringScala3Spec`)
checks that each gives the same result. It runs on every row of `hearth-tests`: Scala 2.13 and 3 on JVM, Scala.js and
Scala Native, plus the Next-LTS, Next and untyped cross-quotes JVM rows.

| Way | Scala 2 | Scala 3 | Fixture |
|-----|---------|---------|---------|
| Shared trait with thin hand-written adapters (as in the user guide): blackbox | bundle class `(val c: blackbox.Context) extends MacroCommonsScala2 with Impl`, `def f = macro Bundle.fImpl[A]` | class `(q: Quotes) extends MacroCommonsScala3(using q), Impl` and a static method creating it, `inline def f = ${ ... }` | `MacroWiringHandWritten` |
| ... whitebox | bundle class with a `whitebox.Context` | `transparent inline def` | `MacroWiringHandWritten.describeNarrowed` |
| ... on a receiver | implicit class, `Expr.macroReceiver` | `extension` method | `MacroWiringHandWritten.describeReceiver` |
| ... implicit macro in a companion object | `implicit def derived[A] = macro ...` in a trait the companion extends | `implicit inline def`, the cake created anonymously (`new MacroCommonsScala3(using q) with Impl {}`) | `HandWrittenShowDerivation` |
| ... `inline given` | - | `inline given` | `MacroWiringHandWrittenScala3` |
| Platform-only macro, without a shared trait | `MacroCommonsScala2` with `c.WeakTypeTag`/`c.Expr` | `MacroCommonsScala3` with `quoted.Type`/`quoted.Expr` | `MacroWiringPlatformOnly` |
| `@CrossMacroBundle` + `@CrossMacro`: blackbox, `.whitebox`, implicit class receiver, `this`, implicit in a companion | generated | generated | `MacroWiringGenerated`, `WiringBuilder`, `GeneratedShowDerivation` |
| ... in an `extension` block, `given` | - | generated | `MacroWiringGeneratedScala3` |
| Version-specific `@CrossMacroBundle` (self-type `MacroCommonsScala2`/`3`), methods written with the platform's types or Hearth's | generated | generated | `MacroWiringPlatformOnlyGenerated` |
| Shared trait with abstract members, overridden by a version-specific `@CrossMacroBundle` extending it | generated and hand-written | generated and hand-written | `MacroWiringOverriddenBundle`, `MacroWiringPlatformParts(HandWritten).describeOnPlatform` |
| Custom helper trait with per-version implementations, extended by a version-specific bundle | generated and hand-written | generated and hand-written | `MacroWiringHelpedBundle` |
| ... listed in the self-type of a shared bundle trait | generated | generated | `MacroWiringSelfTypeHelpersFixturesImpl` |
| A method only the version-specific bundle declares, next to shared ones | generated and hand-written | generated and hand-written | `MacroWiringPlatformParts(HandWritten).symbolFullName` |
| Hand-written and generated entry points in one object, calling the same bundle trait | per-version trait the object extends | per-version trait the object extends | `MacroWiringMixed` |
| A whole derivation with per-version companion adapters, as in the user guide's index | hand-written | hand-written | `hearth-tests/src/main/scala*/hearth/demo/` |

The generator is tested in depth (every parameter shape, holder, error) by the `CrossMacro*Spec`s in the table above.
Every other fixture of `hearth-tests` uses `@CrossMacro` entry points (see "Test Conventions" in `AGENTS.md`), so
hand-written adapters appear only here and in the fixtures whose subject is a hand-written entry point.

After changing the generators, clean `hearthCrossQuotes`, `hearth` and the test modules (see the table in `AGENTS.md`).
