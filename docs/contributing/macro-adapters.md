# Generated macro adapters (`@MacroAdapters`)

`@MacroAdapters` + `MacroAdapters.forward[Bundle]("method")` generate the per-version glue between user-written
macro entry points and a macro bundle. This document records the design, the supported and rejected shapes, the exact
error messages and where each case is tested.

## Optional, never an obligation

Generating adapters is a convenience. Hand-written adapters (`def x = macro Bundle.xImpl` + bundle forwarders on
Scala 2, `inline def x = ${ Obj.xImpl('a) }` + `object Obj { def xImpl(using Quotes) }` on Scala 3) stay documented
first in the user guide, fully supported, and the only way for the shapes listed below as unsupported. The two styles
can be mixed in one holder. Rules that keep it that way:

- Everything the generator emits is expressible by hand (the user guide shows the hand-written equivalent of a
  generated entry point); no Hearth API exists only for the generated code.
- Nothing in Hearth requires the annotation or its compiler flag. Hearth's own Scala 2 build uses
  `-Ymacro-annotations` (defining a macro annotation needs it), but its users do not: a downstream macro module without
  the flag and without `@MacroAdapters` compiles and works against the published jars. This was checked with
  scala-cli against a locally published snapshot, and the docs snippets with hand-written adapters, which run in CI
  without the flag, check it continuously.
- On Scala 3 `MacroAdaptersPhase` returns immediately for files whose text does not contain `MacroAdapters`, and
  leaves files that mention it without an annotated holder unchanged (it only reports stray `forward` markers).

## Why only the glue

A survey of Kindlings (~160 Scala 2 / ~140 Scala 3 entry points) and pipez showed that neither the public signatures
nor the bundle classes can be inferred from the shared macro logic: entry-point names differ from shared-method names,
results are often supertypes of what the shared method returns, bundles mix in different traits per platform and hold
platform-only overrides. What is pure boilerplate is the forwarding:

- Scala 2: `def xImpl[A: c.WeakTypeTag](p: c.Expr[P])(cfg: c.Expr[C]): c.Expr[R] = shared[A](p, cfg)` in the bundle,
- Scala 3: `object X { def xImpl[A: Type](p: Expr[P], cfg: Expr[C])(using q: Quotes): Expr[R] = new Bundle(q).shared[A](p, cfg) }`.

About half of the Kindlings entry points are such pure forwarders (78/160 on Scala 2, 84/141 on Scala 3), plus 9/25
that only add a `Type.CtorN` built from the type parameter, which the generator also covers.

## Design

The user keeps writing the bundle and the entry points; the body of an entry point becomes
`MacroAdapters.forward[Bundle]("method")`, and the holder (object, class or trait) is annotated with `@MacroAdapters`.

A string literal names the shared method. A typed reference (`_.method`) was considered: it cannot type-check before
the glue exists (the method needs the bundle's `Expr`/`Type` and implicit evidences), so it would only be syntactic
anyway. Since the generated glue is type-checked when the macro library compiles, a typo in the string is still a
compile error there.

### Scala 2: macro annotation (`hearth/src/main/scala-2/hearth/MacroAdapters.scala`)

`MacroAdaptersMacros.transform` (private to `hearth`) rewrites each entry point into
`def ... = macro Holder.MacroAdapters$Glue.name[A, ...]` and adds
`private class MacroAdapters$Glue(val c: blackbox.Context)` with one implementation per entry point:

```scala
def name[A, F[_]](a: MacroAdapters$Glue.this.c.Tree)(b: MacroAdapters$Glue.this.c.Tree)(implicit
    A$macroAdapterTag: c.WeakTypeTag[A], F$macroAdapterTag: c.WeakTypeTag[F[Any]]
): c.Expr[R] = {
  val bundle$macroAdapter = new Bundle(MacroAdapters$Glue.this.c)
  @unused implicit val A$macroAdapterType: bundle$macroAdapter.Type[A] = A$macroAdapterTag.asInstanceOf[...]
  @unused implicit val F$macroAdapterType: bundle$macroAdapter.Type.Ctor1[F] = {
    import bundle$macroAdapter.*
    Type.Ctor1.fromUntyped[F](F$macroAdapterTag.tpe.typeConstructor.asInstanceOf[UntypedType])
  }
  val result$macroAdapter: bundle$macroAdapter.Expr[R] =
    bundle$macroAdapter.method[A, F](bundle$macroAdapter.c.Expr[X](a.asInstanceOf[...]), ...)
  result$macroAdapter.asInstanceOf[MacroAdapters$Glue.this.c.Expr[R]]
}
```

Constraints found while implementing it:

- An implementation must mirror the entry point's parameter lists and parameter names, and may take no implicit
  parameters other than `WeakTypeTag`s. A `WeakTypeTag` of an unapplied type constructor is not allowed, so a
  higher-kinded parameter gets `WeakTypeTag[F[Any]]` (`Alg[({ type L[x] = Any })#L]` for `Alg[_[_]]`), as hand-written
  Hearth macros take it.
- The glue creates the bundle instead of extending it, so final bundles (all of Kindlings') work and the bundle's
  members cannot shadow names used in the entry point's signature. The price is the casts between the glue's `c` and
  the bundle's `c`: Scala 2 does not see `bundle.c.universe.Expr` and `glue.c.universe.Expr` as the same type even
  with a `{ val c: glue.c.type }` refinement. The call itself is still type-checked against the bundle's own `Expr`
  and `Type`, and so is the result (`val result: bundle.Expr[R]`).
- The glue refers to its context as `MacroAdapters$Glue.this.c`, because an entry-point parameter may be called `c`.
- `Type.CtorN.fromUntyped` is a Cross-Quotes macro on Scala 2 that refers to `Type`, `CrossQuotes` etc. by their
  simple names, hence `import bundle$macroAdapter.*` around it.
- Implementations have to be static, so a class/trait holder keeps the glue in its companion object (created if
  missing).
- **`-Ymacro-annotations` is needed both to define a macro annotation and to expand it**: without the flag in the
  defining module (Hearth itself) `macroTransform` is silently not treated as a macro annotation. Users need it only
  in the module that defines their macros (verified: the module using the macros compiles without it).

### Scala 3: pre-typer phase of the cross-quotes plugin (`hearth-cross-quotes/src/main/scala-3/hearth/cq/MacroAdaptersPhase.scala`)

Scala 3 has no non-experimental macro annotations that add definitions, so `MacroAdaptersPhase` (between the parser
and the typer, registered in `CrossQuotesPlugin.init` before the typed/untyped Cross-Quotes phase) rewrites the untyped
trees of annotated holders:

```scala
inline def name[A, F[_]](a: X)(using b: Y): R = ${ name$macroAdapter[A, F]('a, 'b) }
private def name$macroAdapter[A, F[_]](a: scala.quoted.Expr[X], b: scala.quoted.Expr[Y])(using
    A$macroAdapterType: scala.quoted.Type[A], F$macroAdapterType: scala.quoted.Type[F], quotes$macroAdapter: scala.quoted.Quotes
): scala.quoted.Expr[R] = {
  val bundle$macroAdapter = new Bundle(quotes$macroAdapter)
  implicit val F$macroAdapterCtor: bundle$macroAdapter.Type.Ctor1[F] =
    bundle$macroAdapter.Type.Ctor1.fromUntyped[F](quotes$macroAdapter.reflect.TypeRepr.of[F].asInstanceOf[bundle$macroAdapter.UntypedType])
  bundle$macroAdapter.method[A, F](a, b)
}
```

- The generated code is ordinary (untyped) source, typed by the typer, so mistakes are errors in the macro library with
  positions of `MacroAdapters.forward`. It uses native quotes only, so it works with both `typed=true` (default) and
  `typed=false`.
- It was compared with the reflective forwarder prototype (`Forward.to1[Bundle, A]("method", 'p)`), which needs no
  plugin but reports a wrong name/arity/type only when the macro expands at a user's call site.
- The bundle's `Type`/`Expr` are aliases of `scala.quoted.Type`/`Expr`, so no casts are needed.
- Untyped trees cannot be shared between two definitions (the typer attaches symbols to them), so the parameter and
  result types are deep-copied (`cloneIn`).
- Objects keep the implementations as `private` methods. A class/trait holder (e.g. a `CompanionCompat` trait with
  `inline given derived`) puts them in its companion object, where they have to be public: calling a private member of
  the companion from an inline method goes through an inline accessor, which a macro call rejects with "Macro
  implementation is not statically accessible".
- Only files whose text contains `MacroAdapters` are traversed. After the rewrite, any `MacroAdapters.forward` left
  in such a file (no annotation, extension method, not `inline`, ...) is reported, because a `@compileTimeOnly` stub
  inside an inline method would otherwise only be reported at the user's call site.
- Compiler APIs used: `untpd.{Quote, Splice, ModuleDef, Template, DefDef, ValDef, TypeDef, New}`, `untpd.cpy`,
  `Positioned.{span_=, cloneIn}`, `Span.toSynthetic`; their signatures are identical in 3.3.9, 3.9.0 and 3.10.1
  (checked with `javap`), and the Next-LTS/Next test rows run the 3.3-built plugin on 3.9/3.10.

## Supported shapes

| Shape | Scala 2 | Scala 3 | Test |
|---|---|---|---|
| no parameters | `def x: R` | `inline def x: R` | `forwards an entry point without parameters` |
| type parameters (in order, distinct types) | ✓ | ✓ | `forwards type parameters in order, with a Type for each` |
| value parameters (incl. `inline` on Scala 3) | ✓ | ✓ | `forwards value parameters as Exprs` |
| implicit / `using` parameters | separate list, passed flattened | ✓ | `forwards implicit/using parameters as ordinary Exprs` |
| multiple parameter lists, a parameter called `c` | ✓ | ✓ | `flattens multiple parameter lists (also when a parameter is called c)` |
| by-name parameter | ✓ | ✓ | `forwards a by-name parameter as an Expr of its type` |
| `F[_]`, `F[_, _]`, `Alg[_[_]]`, mixed kinds | ✓ | ✓ | `gives a Type.Ctor1/Ctor2/CtorK1 ...`, `mixes type parameters of different kinds` |
| shared method returns a subtype of `R` | ✓ | ✓ | `accepts a shared method returning a subtype of the entry point's result` |
| overloads | `name$1`, `name$2` | `name$macroAdapter$1`, ... | `generates a separate implementation for each overload` |
| type parameter not used by the shared method | ✓ (`@unused`) | ✓ | `does not need the type parameters to be used by the shared method` |
| non-forward members of the holder | left alone | left alone | `leaves methods without MacroAdapters.forward alone` |
| trait mixed into companions (`implicit def` / `inline given derived`) | glue in companion | impls in companion | `generates an implicit derivation in the companion's implicit scope` |
| final bundle | ✓ | ✓ | the fixture bundle is final |
| whitebox for one entry point | `forward[B]("m", whitebox = true)` | `transparent inline def` (flag accepted, no effect) | `makes a single entry point whitebox with forward(..., whitebox = true)` |
| whitebox for the whole holder, with a `whitebox.Context` bundle | `@MacroAdapters(whitebox = true)` | `transparent inline def`s | `makes every entry point whitebox with @MacroAdapters(whitebox = true)` |
| blackbox entry point in a whitebox holder | `forward[B]("m", whitebox = false)` | non-transparent `inline def` | `lets forward(..., whitebox = false) keep an entry point of a whitebox holder blackbox` (`compileErrors`) |

Tests: `hearth-tests/src/test/scala/hearth/MacroAdaptersSpec.scala` (shared, every row: LTS on JVM/JS/Native, Next-LTS,
Next, untyped Cross-Quotes); fixtures in
`hearth-tests/src/main/scala{,-2,-3}/hearth/MacroAdaptersFixtures*.scala`. Sandwich tests are not needed: the
generated code is ordinary Scala 2 macros / Scala 3 inline methods, which the existing sandwich tests already cover.

## Rejected shapes and errors

The glue errors cannot be tested with `compileErrors`: on Scala 3 it only runs the typer (not the plugin), on Scala 2 it
does not expand macro annotations on local definitions. They were checked by compiling temporary fixtures (the messages
below are copied from that output). Errors reported by the generator itself are prefixed with `@MacroAdapters:`.

| Case | Scala 2 | Scala 3 |
|---|---|---|
| wrong method name | `value noParametrs is not a member of hearth.MacroAdaptersFixtures` / `did you mean noParameters?` | `value noParametrs is not a member of hearth.MacroAdaptersFixtures - did you mean bundle$macroAdapter.noParameters?` |
| too many arguments | `too many arguments (found 2, expected 1) for method byNameParameter: (value: bundle$macroAdapter.Expr[Int]): bundle$macroAdapter.Expr[String]` | `Found: (scala.quoted.Expr[Int], scala.quoted.Expr[Int]) Required: scala.quoted.Expr[Int]` |
| too few arguments | `not enough arguments for method multipleParameterLists: (...). Unspecified value parameters b, c.` | `missing argument for parameter b of method multipleParameterLists in trait MacroAdaptersFixturesImpl: (...)` |
| argument type mismatch | `type mismatch; found: bundle$macroAdapter.c.Expr[String] required: bundle$macroAdapter.Expr[Int]` | `Found: (value : scala.quoted.Expr[String]) Required: scala.quoted.Expr[Int]` |
| incompatible result | `type mismatch; found: bundle$macroAdapter.Expr[hearth.data.Data] required: bundle$macroAdapter.Expr[String]` | `Found: scala.quoted.Expr[hearth.data.Data] Required: scala.quoted.Expr[String]` |
| `Bundle` is not a bundle | `multiple constructors for String ... cannot be invoked with (scala.reflect.macros.blackbox.Context)` | `None of the overloaded alternatives of constructor String ... match arguments ((quotes$macroAdapter : scala.quoted.Quotes))` |
| whitebox bundle without `whitebox = true` | `type mismatch; found: Context (in scala.reflect.macros.blackbox) required: Context (in scala.reflect.macros.whitebox)` | n/a (use `transparent inline def`) |
| non-literal `whitebox` in `forward` | `@MacroAdapters: whitebox passed to MacroAdapters.forward in x has to be a Boolean literal` | same |
| non-literal `whitebox` in the annotation | `@MacroAdapters: whitebox passed to @MacroAdapters has to be a Boolean literal` | ignored (no effect on Scala 3) |
| missing `import scala.language.experimental.macros` | `macro definition needs to be enabled by making the implicit value scala.language.experimental.macros visible.` (as for hand-written macro defs) | n/a |
| varargs | `@MacroAdapters: varargs parameter values of varargs is not supported, write this adapter by hand` | same |
| context bound on the entry point | `@MacroAdapters: context bounds of contextBound are not supported, use an explicit implicit parameter list instead` | `... use an explicit using parameter list instead` |
| non-literal method name | `@MacroAdapters: the method name passed to MacroAdapters.forward in nonLiteral has to be a string literal` | same |
| no result type | `@MacroAdapters: noResultType needs an explicit result type` | same |
| bounded holes `F[_ <: AnyVal]` | `@MacroAdapters: type parameter F of boundedHole has bounded holes, which are not supported` | same |
| unsupported kind (`F[_[_], _]`, ...) | `@MacroAdapters: the kind of type parameter F of x is not supported (only A, F[_], F[_, _], ... and Alg[_[_]])` | same |
| annotated holder without `forward` | `@MacroAdapters: MacroAdaptersErrors5 has no method with MacroAdapters.forward[Bundle]("method") as its body` | (nothing to do, no error) |
| not `inline` | n/a | `@MacroAdapters: notInline has to be an inline def (or inline given) on Scala 3` |
| `forward` outside an annotated holder / in an extension method | `MacroAdapters.forward[Bundle]("method") can only be the body of a method in an object annotated with @MacroAdapters` (`@compileTimeOnly`, reported after typing) | `@MacroAdapters: MacroAdapters.forward[Bundle]("method") can only be the body of an inline def in an object, a class or a trait annotated with @MacroAdapters (extension methods are not supported)` |
| missing `-Ymacro-annotations` | `@MacroAdapters needs the -Ymacro-annotations compiler option on Scala 2 (in the module that defines the macros)` plus the `forward` error for each entry point | n/a |
| missing plugin | n/a | `@compileTimeOnly` message of `forward`, at the call site of the entry point (not tested: Hearth always compiles with the plugin) |
| name clash with `name$macroAdapter` / `MacroAdapters$Glue` | compiler's double definition error (not tested) | same |

Not supported, and left to hand-written adapters: `c.prefix` receivers (implicit classes on Scala 2; extension methods
on Scala 3, whose receiver would be a parameter but whose Scala 2 counterpart cannot be generated), varargs splitting,
alias-aware type constructors (`c.macroApplication`), guards or config wrapping before the call, entry points whose
type parameters differ from the shared method's (e.g. Kindlings' `wireWith`), generic bundles or bundles with extra
constructor parameters (pipez).

Whitebox: Scala 2 whitebox implementations need a `whitebox.Context`, so whitebox entry points get a separate
`MacroAdapters$WhiteboxGlue(val c: whitebox.Context)` next to `MacroAdapters$Glue`. The holder-level setting is the
default; `forward`'s `whitebox` argument, when given, overrides it, so one holder can mix both kinds (and bundles
taking either context). Scala 3 has no such distinction - `transparent inline def` makes a macro whitebox - so the
phase accepts and ignores the flag (validating only that it is a literal), and the same markers compile on both.

## Platforms

The Scala 2 macro annotation is in the `hearth` artifact for JVM, JS and Native; the Scala 3 phase is in the plugin,
which runs in the compiler regardless of the target platform. The shared spec runs on all of them.
