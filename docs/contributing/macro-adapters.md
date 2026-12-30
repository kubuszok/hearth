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

### Scala 2: macro annotation (`hearth-cross-quotes/src/main/scala-2/hearth/cq/MacroAdaptersMacros.scala`)

The annotation class and `object MacroAdapters` (options, `forward`) are the user-facing API in `hearth`
(`hearth/src/main/scala-{2,3}/hearth/MacroAdapters.scala`); the implementation lives with the other generators of the
cross-quotes module, which `hearth` depends on on Scala 2. `hearth.cq.MacroAdaptersMacros.transform` (private to
`hearth`) rewrites each entry point into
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
- The annotation is removed from a holder once it is rewritten: the typer would otherwise resolve it, and when the
  holder is a trait mixed into its own package's package object (Kindlings' `package object di extends
  DICompanionCompat`), looking up `hearth` in `@hearth.MacroAdapters` goes through that package object's members - a
  cyclic reference (`works for a trait mixed into the package object of its own package`). It only shows up when the
  trait's file is typed before the package object's and has no import above the trait (with one, the cycle does
  not occur), so the fixture keeps both files in one directory and uses fully qualified names.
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
| whitebox for the whole holder, with a `whitebox.Context` bundle | `@MacroAdapters(MacroAdapters.Whitebox)` | `transparent inline def`s | `makes every entry point whitebox with @MacroAdapters(MacroAdapters.Whitebox)` |
| blackbox entry points of a whitebox object | `@MacroAdapters` trait mixed into the `@MacroAdapters(MacroAdapters.Whitebox)` object | non-transparent `inline def` in the trait | `keeps the entry points of a blackbox holder mixed into a whitebox one blackbox` (`compileErrors`) |
| varargs, written out or passed as a sequence | `VarArgs[A]` (`Seq[Expr[A]]`) | `VarArgs[A]` (`Expr[Seq[A]]`) | `forwards varargs as VarArgs, written out or passed as a sequence` |
| explicit call `"m[B, A](b, a)"` | ✓ | ✓ | `forwards exactly the type parameters and parameters listed in an explicit call` |
| explicit call with several parameter lists | ✓ | ✓ | `passes each parenthesized group of an explicit call as a separate parameter list` |
| overloads with different type parameters, one shared method | ✓ | ✓ | `lets overloads with different type parameters forward to one shared method` |
| type parameters of an annotated (variant) class | first | first | `passes the type parameters of an annotated class before the method's own` |
| receiver | implicit class, `Expr.macroReceiver` | extension parameter | `passes the receiver as the first parameter, and its type parameters first` |
| receiver evaluated once | ✓ | ✓ | `evaluates the receiver once, where the user wrote it` |
| receiver type built from type parameters (`List[A]`) | ✓ | ✓ | `passes a receiver whose type is built from the type parameters` |
| receiver referred to by an explicit call | ✓ | ✓ | `lets an explicit call refer to the receiver by its name` |
| string interpolator with varargs | ✓ | ✓ | `supports string interpolators with varargs` |
| implicit class created with `new` | ✓ | n/a | `unwraps an implicit class created explicitly with new` (`MacroAdaptersScala2Spec`) |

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
| whitebox bundle without `MacroAdapters.Whitebox` | `type mismatch; found: Context (in scala.reflect.macros.blackbox) required: Context (in scala.reflect.macros.whitebox)` | n/a (use `transparent inline def`) |
| option that is not written out (`val`, varargs, named argument, computed) | `@MacroAdapters: cannot read the option TmpOptionVals.wb passed to @MacroAdapters: options have to be written out in the annotation as references to them (MacroAdapters.Whitebox), not computed, stored in vals or passed as named arguments or varargs` (the compiler adds its own error for a named argument) | same |
| bare `Whitebox` | `@MacroAdapters: write the option Whitebox as MacroAdapters.Whitebox, the annotation cannot rely on imports` | same |
| unknown option | `@MacroAdapters: MacroAdapters.Blackbox is not an option of @MacroAdapters (options: MacroAdapters.Whitebox)` (plus the compiler's `value Blackbox is not a member of object hearth.MacroAdapters`) | same |
| option passed twice | `@MacroAdapters: MacroAdapters.Whitebox is passed more than once` | same |
| missing `import scala.language.experimental.macros` | `macro definition needs to be enabled by making the implicit value scala.language.experimental.macros visible.` (as for hand-written macro defs) | n/a |
| unreadable explicit call | `@MacroAdapters: cannot read "curried(a + b)" passed to MacroAdapters.forward: expected "method" or "method[TypeParameter, ...](parameter, ...)"` | same |
| explicit call with names that are not the entry point's | `@MacroAdapters: B in "swapped[A, B](a, x)" is not a type parameter of unknown (type parameters: A)` and `x in "swapped[A, B](a, x)" is not a parameter of unknown (parameters: a)`, one error | same |
| receiver with more than one parameter | `@MacroAdapters: implicit class TwoParams has to take exactly one parameter (and no implicit parameters) to have MacroAdapters.forward entry points` (also for an implicit parameter list) | n/a (the parser rejects it) |
| receiver with implicit/using parameters | same as above | `@MacroAdapters: the extension of m has to take exactly one parameter (and no using parameters) to have MacroAdapters.forward entry points` |
| receiver that is not an implicit class application (`val ops = new Ops(x); ops.m`) | `Expected the macro to be called on a value of type X, but it was called on ops` (from `Expr.macroReceiver`, at the call site; tested with `compileErrors`) | n/a |
| context bound on the entry point | `@MacroAdapters: context bounds of contextBound are not supported, use an explicit implicit parameter list instead` | `... use an explicit using parameter list instead` |
| non-literal method name | `@MacroAdapters: the method name passed to MacroAdapters.forward in nonLiteral has to be a string literal` | same |
| no result type | `@MacroAdapters: noResultType needs an explicit result type` | same |
| bounded holes `F[_ <: AnyVal]` | `@MacroAdapters: type parameter F of boundedHole has bounded holes, which are not supported` | same |
| unsupported kind (`F[_[_], _]`, ...) | `@MacroAdapters: the kind of type parameter F of x is not supported (only A, F[_], F[_, _], ... and Alg[_[_]])` | same |
| annotated holder without `forward` | `@MacroAdapters: MacroAdaptersErrors5 has no method with MacroAdapters.forward[Bundle]("method") as its body` | (nothing to do, no error) |
| not `inline` | n/a | `@MacroAdapters: notInline has to be an inline def (or inline given) on Scala 3` |
| `forward` outside an annotated holder / in a nested non-implicit class | `MacroAdapters.forward[Bundle]("method") can only be the body of a method in an object, a class or a trait annotated with @MacroAdapters, or in an implicit class in one` (`@compileTimeOnly`, reported after typing) | `@MacroAdapters: MacroAdapters.forward[Bundle]("method") can only be the body of an inline def in an object, a class or a trait annotated with @MacroAdapters, or in an extension in one` |
| missing `-Ymacro-annotations` | `@MacroAdapters needs the -Ymacro-annotations compiler option on Scala 2 (in the module that defines the macros)` plus the `forward` error for each entry point | n/a |
| missing plugin | n/a | `@compileTimeOnly` message of `forward`, at the call site of the entry point (not tested: Hearth always compiles with the plugin) |
| name clash with `name$macroAdapter` / `MacroAdapters$Glue` | compiler's double definition error (not tested) | same |

Not supported, and left to hand-written adapters: alias-aware type constructors (`c.macroApplication`), generic
bundles or bundles with extra constructor parameters (pipez's `PipezMacrosImpl2[P, In, Out](c)(...)`), and explicit
calls passing anything but the entry point's own type parameters and parameters. Guards or config wrapping before the
call are expressed as a bundle method that one platform overrides (see the user guide).

Whitebox: Scala 2 whitebox implementations need a `whitebox.Context`, so with `@MacroAdapters(MacroAdapters.Whitebox)`
the glue is `MacroAdapters$Glue(val c: whitebox.Context)`. The setting belongs to the holder only: `forward` has no
whitebox parameter, because "omitted" (inherit the holder's) and "explicitly blackbox" would have to mean different
things, which a parameter with a default cannot express. An object needing both kinds extends another annotated
holder (each holder generates its own glue). Scala 3 has no such distinction - `transparent inline def` makes a macro
whitebox - so the phase only validates the options, and the same markers compile on both.

Options are values (`final class MacroAdapters(val options: MacroAdapters.Option*)`), not constructor parameters:
an annotation's constructor is a binary contract with users' compiled code (Scala 3 pickles `@MacroAdapters(true)` as
a call of a `(Boolean)` constructor, and reading it fails once that constructor is gone), and Scala 2 warns about a
named argument skipping a defaulted annotation parameter. A new option is a new value of the sealed
`MacroAdapters.Option`, whose hidden `Reserved` case keeps users' matches on it non-exhaustive. Both the macro
annotation and the phase read the options from the untyped annotation tree, so only references written out in the
annotation (`MacroAdapters.X`, optionally prefixed with `hearth.`/`_root_.hearth.`) can be read; the shared
`hearth.cq.MacroAdaptersOptions` turns them into settings and reports everything else (unit-tested in
`hearth-tests/src/test/scala-2/hearth/cq/MacroAdaptersOptionsSpec.scala`, the platform messages were checked with
temporary fixtures, as the other glue errors). The phase reports them because it removes the annotation before the
typer, which would otherwise never look at the arguments.

## Platforms

The Scala 2 macro annotation is in the `hearth` artifact for JVM, JS and Native; the Scala 3 phase is in the plugin,
which runs in the compiler regardless of the target platform. The shared spec runs on all of them.

## Receivers, varargs, explicit calls (0.4.8)

A second survey of the downstream entry points that the first version could not generate (Kindlings: 125 hand-written
Scala 2 entry points left; pipez: 6 DSL methods; refined-compat: `refineMV`, `RefinedTypeOpsM.apply`; arch4s: 4
string interpolators) found four shapes: receivers (implicit classes / extensions), varargs, type parameters that come
from the enclosing class or differ from the shared method's, and logic around the shared method.

### Receivers

Scala 3 has no prefix: an extension method's receiver is a parameter, so the phase finds `ExtMethods` in the holder's
body and treats the extension's type parameters and its single parameter as leading type parameters and parameters
(`untpd.cpy.ExtMethods` keeps the rest of the extension unchanged; the desugarer later adds the extension's clauses to
each method). On Scala 2 the receiver is `c.prefix`, the implicit class application `Ops[A](value)`; the macro
annotation finds implicit classes with `forward` methods in the holder's body, and the generated code passes
`bundle.Expr.macroReceiver[R]` (where `R` is the implicit class's parameter type). `Expr.macroReceiver` is public
(Scala 2 only), because hand-written adapters need exactly the same thing (Kindlings' jsoniter/xml/yaml `Ops`, di
`buildPlanImpl`, mock `dslOperands` and optics `objFromPrefix` all matched `c.prefix` themselves).

A cross-version "prefix" API was considered and rejected: on Scala 3, `Quotes` gives no access to the macro
application, and reading the receiver from the inlined call (`enclosingInlineds`) would splice the receiver a second
time, after the inliner already bound it to a proxy - evaluating it twice. The cross-version contract is therefore
"the shared method takes the receiver as an `Expr[A]`".

The receiver's `Type` (needed by `Expr.macroReceiver[R]`) is materialized from the type parameters' evidences already
in scope in the glue (checked with `List[A]` and `DIPlan[A]` receivers).

### Varargs

Scala 2: the glue's parameter becomes `c.Tree*` (the macro implementation signature allows it) and is mapped to
`bundle.c.Expr[A]`s, i.e. `bundle.VarArgs[A]`. Scala 3: the implementation takes `scala.quoted.Expr[Seq[A]]`, which is
`VarArgs[A]`. `VarArgs.asSeqExpr` was added so that a shared method can pass the arguments on as one `Seq` in both the
written-out and the splatted case (Scala 2 gives a single `xs: _*` argument for the latter, Scala 3 nothing).

### Explicit calls

The string may describe the call: `"method[B, A](b, a)(c)"`. It is parsed by `hearth.cq.MacroAdaptersCall`, which
lives in the shared sources of `hearth-cross-quotes` because both the Scala 2 macro annotation (`hearth` depends on
`hearth-cross-quotes` on Scala 2) and the Scala 3 phase use it - so both accept the same strings and report the same
errors (tested by `MacroAdaptersCallSpec`, on Scala 2 where the module is on the test classpath). Only names are
allowed: parsing arbitrary Scala types or expressions would need the compiler's parser, whose constructor changed
between 3.3 and 3.10, and a typed lambda (`forward[Bundle](_.method[T](t))`) would not type-check outside the
generator (in the IDE, or when the annotation is missing) because `t` is a `T`, not an `Expr[T]`. On Scala 3 an
explicit call passes only the referenced parameters to the implementation.

### Type parameters of a class holder

They are prepended to the method's own on both versions (without variance, which a method's type parameter cannot
have). No existing generated holder had type parameters, so this changed nothing that compiled before.

### Logic around the shared method

The generated code may call any method of the bundle, so a platform that needs to wrap the shared method (Kindlings'
jsoniter binds a config that defines code on Scala 2) overrides an entry-point method of the shared trait in its
bundle. This needs no generator support.

### Measured downstream

On a copy of Kindlings (against a local build of this branch), 78 of the 125 hand-written Hearth-based Scala 2 entry
points use a newly supported shape: 35 cats `X.derived` extensions, 25 di entry points (`build`, `autowire`, the 23
`wireWith` overloads), 5 optics methods, 3 scalacheck extensions, 3 mock DSL methods, 6 jsoniter/xml/yaml `syntax`
methods and di-cats `wireResource`. 45 more were already generatable (plain forwarders, or forwarders to a bundle
method for the ones with Scala 2-only logic), and 2 (the parser's `grammar`/`interpreted`, which return untyped trees)
are not. A sample of each shape was converted - yaml and jsoniter `syntax` (receivers; jsoniter through an overridden
entry-point method), scalacheck extensions (receiver dropped by an explicit call), mock DSL (receiver + varargs),
optics `modify`/`modifyAll`/lens factories (receiver, varargs, class type parameters, whitebox bundle), di
`build`/`autowire`/`wireWith` (receiver, varargs, explicit call over 23 overloads) - and these modules compile and pass
their tests on both Scala versions. In refined-compat, `refineMV` (class type parameters, reordered by an explicit
call) and `RefinedTypeOpsM.apply` (trait type parameters, `ev` dropped) were converted the same way. pipez's 6 DSL
methods have a supported shape but their bundle is not Hearth-based, and its derivation bundles take extra constructor
parameters; arch4s's 4 interpolators (Scala 3 only) are extensions with varargs.
