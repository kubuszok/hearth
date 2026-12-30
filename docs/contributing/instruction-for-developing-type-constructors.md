# Instruction for developing Type Constructors

This instruction covers adding new features, fixing bugs, or extending `Type.CtorN` (type constructors) in the hearth library.

## Architecture overview

Every type constructor - `Type.Ctor1` through `Type.Ctor22`, their `Bounded`/`UpperBounded` variants, `Type.CtorK1` -
is a thin, generated wrapper over one engine: `CrossQuotes.CtorEngine` (`private[hearth]`, in
`hearth-compiletime/src/main/scala-2/hearth/EnvironmentCrossQuotes.scala` and
`hearth-compiletime/src/main/scala-3/hearth/EnvironmentCrossQuotesSupport.scala`). The engine works on the untyped representation
and on lists of arguments, so it does not depend on the arity or on the kinds of the parameters:

- `applyUntyped(args)` / `applyTypes(args)` - the constructor applied to the arguments (`appliedType(...).dealias` on
  Scala 2, `TypeRepr.appliedTo` on Scala 3, which keeps an alias' name and beta-reduces a lambda);
- `unapplyUntyped(tpe)` / `unapplyTypes(tpe)` - the arguments that applied to the constructor give a supertype of `tpe`,
  filtered by the bounds of the parameters:
    1. an alias or lambda that does not apply its parameters in order goes to the unifier (`needsUnification` /
       `unifyTypeArguments`, see [below](#aliases-and-type-lambdas-as-hkt)),
    2. otherwise the fast paths read the arguments off the dealiased (and widened, for singletons) type or off its base
       type (comparing the prefix of a constructor that is a member of a class, rejecting `Nothing`/`Null`, skipping
       wildcard arguments on Scala 3),
    3. otherwise a fallback: on Scala 3 the quote pattern `'[HKT[a, b]]` given by `Type.CtorN.Bounded.Impl` (the source
       of truth for abstract and opaque heads), or, without one (`fromUntyped`, `CtorK1`), a structural match of the
       applied type or of its base type. On Scala 2 the fallback is `typeConstructor == HKT`.

The generated code only declares the typed signatures, converts the `List` of arguments to tuples of `L <:??<: U`, and
creates the engine:

- Scala 3: `Bounded.Impl` (which the plugin instantiates with the `scala.quoted.Type`s of the constructor and the
  bounds, so its constructor must stay binary compatible) and `Bounded.FromUntypedImpl`;
- Scala 2: `Bounded.Impl(hkt, bounds)`, which `Type.CtorN.of` (a macro) and `Type.CtorN.fromUntyped` (a plain method)
  instantiate. The macro body is one hand-written method, `CrossQuotesMacros.typeCtorBody`, the generated
  `typeCtorNBody` methods only forward to it;
- `setA`, `setB`, ... keep `apply`/`unapply` of the constructor they fix, and build their `asUntyped` with
  `CrossQuotes.typeConstructorWithFixedArgument`.

All of them extend `Type.Ctor` (the common supertype that Cross-Quotes recognise evidences by, with the constructor as
the last type argument), and users define constructors of other kinds on the same engine through `Type.Ctor`'s
companion - see [User-defined type constructors](user-defined-type-constructors.md).

Code generators in `project/`:

| Generator                            | Output                                   | Purpose                                                                             |
|--------------------------------------|------------------------------------------|-------------------------------------------------------------------------------------|
| `project/TypeConstructorsGen.scala`  | `hearth/.../TypeConstructors.scala`      | Public API: `CtorN` types, `of`, `fromUntyped`, `Bounded`, `Impl`, `setX`, `CtorK1` |
| `project/CrossCtorTestGen.scala`     | 4 files in `hearth-tests/`               | Test impl trait, Scala 2/3 bridges, spec file                                       |
| `project/CrossQuotesMacrosGen.scala` | `CrossQuotesMacrosCtorMethods` (Scala 2) | `typeCtorNBody` forwarders to `CrossQuotesMacros.typeCtorBody`                      |
| `project/ArityGen.scala`             | (shared helpers, not a generator)        | Naming conventions: `paramName`, `params`, `lower`, `upper`, `writeIfChanged`       |

### File relationships

```
project/ArityGen.scala (shared naming: A,B,C...; L1,U1; Ctor1,Ctor2...)
       │
       ├── project/TypeConstructorsGen.scala ──► hearth/TypeConstructors.scala (API)
       │
       ├── project/CrossCtorTestGen.scala
       │       ├── generate()            ──► CrossCtorInjectionFixturesImplGen.scala (trait)
       │       ├── generateScala2Bridge()──► CrossCtorInjectionFixtures.scala (Scala 2)
       │       ├── generateScala3Bridge()──► CrossCtorInjectionFixtures.scala (Scala 3)
       │       └── generateSpec()        ──► CrossCtorInjectionSpec.scala (test)
       │
       └── project/CrossQuotesMacrosGen.scala ──► Cross-quotes macro/plugin code
```

The hand-written file `hearth-tests/src/main/scala/hearth/crossquotes/CrossCtorInjectionFixturesImpl.scala` extends the generated `CrossCtorInjectionFixturesImplGen` trait and adds tests that don't fit the mechanical arity pattern.


## Naming conventions

`ArityGen` defines the naming:

- `paramName(i)` is **0-based**: `A`=0, `B`=1, ..., `V`=21
- `params(n)` returns the first N param names: `params(3)` = `Seq("A", "B", "C")`
- `lower(i)` / `upper(i)` are **1-based**: `L1`, `U1`, `L2`, `U2`, ...
- `ctorName(n)` = `"Ctor1"`, `"Ctor2"`, etc.
- `writeIfChanged(file, content)` writes only if content differs (avoids recompilation)

Test-specific naming in `CrossCtorTestGen`:

- `typeName(1)` = `"Option"`, `typeName(2)` = `"Either"`, `typeName(n≥3)` = `"ArityN"`
- `ctorVarName(1)` = `"OptionCtor"`, `ctorVarName(2)` = `"EitherCtor"`, `ctorVarName(n≥3)` = `"ArityNCtor"`
- `containerName(1)` = `"Container"`, `containerName(n≥2)` = `"ContainerN"`


## How build.sbt wires generation

### Public API (hearth module)

`TypeConstructorsGen` generates one file with Scala-version-specific content:

```scala
// build.sbt (hearth module)
val content = if (isScala3) TypeConstructorsGen.scala3() else TypeConstructorsGen.scala2()
ArityGen.writeIfChanged(file, content)
```

### Test files (hearth-tests module)

`CrossCtorTestGen` generates 3 files. The impl trait goes to `Compile / sourceManaged`, the bridge file also goes there (with content selected by `scalaVersion.value`), and the spec file goes to `Test / sourceManaged`:

```scala
// build.sbt (hearthTests module)
SourceGenPlugin.autoImport.generateHearthSources := {
  val outDir = (Compile / sourceManaged).value
  val isScala3 = scalaVersion.value.startsWith("3.")
  val implGen = outDir / "hearth" / "crossquotes" / "CrossCtorInjectionFixturesImplGen.scala"
  ArityGen.writeIfChanged(implGen, CrossCtorTestGen.generate())
  val bridge = outDir / "hearth" / "crossquotes" / "CrossCtorInjectionFixtures.scala"
  val bridgeContent = if (isScala3) CrossCtorTestGen.generateScala3Bridge()
                      else CrossCtorTestGen.generateScala2Bridge()
  ArityGen.writeIfChanged(bridge, bridgeContent)
  Seq(implGen, bridge)
},
Test / sourceGenerators += Def.task {
  val outDir = (Test / sourceManaged).value
  val spec = outDir / "hearth" / "crossquotes" / "CrossCtorInjectionSpec.scala"
  ArityGen.writeIfChanged(spec, CrossCtorTestGen.generateSpec())
  Seq(spec)
}.taskValue,
```


## Common development tasks

### Adding a new method to Type.CtorN

1. Add the method signature to the `Bounded` trait in `TypeConstructorsGen.scala` (both `scala2()` and `scala3()` codepaths)
2. Add the implementation in the `Impl` classes (and `FromUntypedImpl` on Scala 3) - if it is not specific to the
   arity, implement it in `CtorEngine` and only forward to it
3. Add tests: either extend `CrossCtorTestGen` with a new `genTestXxx` method, or add hand-written tests to `CrossCtorInjectionFixturesImpl.scala`
4. If the method involves Cross-Quotes rewriting, update `CrossQuotesMacros.typeCtorBody` (Scala 2) or
   `CrossQuotesTypedPhase.rewriteCtorOf` (Scala 3) as well

### Adding a test for existing Ctor functionality

If the test follows the arity pattern (same test for Ctor1 through Ctor22):

1. Add a new `genTestXxx` method in `CrossCtorTestGen.generate()`
2. Add a corresponding `genScala2Xxx`/`genScala3Xxx` in the bridge generators
3. Add a `genSpecXxx` method in the spec generator
4. Wire these into `generate()`, `generateScala2Bridge()`, `generateScala3Bridge()`, and `generateSpec()`

If the test is special-cased (e.g. identity ctor, imported ctor):

1. Add it to the hand-written `CrossCtorInjectionFixturesImpl.scala`
2. Add bridge methods manually to the Scala 2/3 bridge generators (or keep them hand-written if they don't follow a pattern)

### Extending max arity beyond 22

1. Change `maxArity` in `ArityGen.scala` (currently 22)
2. Add more letters to `typeParamNames` (currently A through V = 22 letters)
3. Add corresponding `ArityN` example types in `hearth-tests/src/main/scala/hearth/examples/kinds.scala`
4. All generators will automatically pick up the new arity


## Pitfalls and edge cases

### Aliases and type lambdas as `HKT`

`HKT` may be an alias or a type lambda (`type Swap[A, B] = Either[B, A]`, `Either[String, *]`, `[a] =>> (a, a)`,
`type Const[A] = Int`). Its head symbol is then its body's class, so every `unapply` path that reads the arguments off
`baseType(HKT.typeSymbol)` or matches the head symbol (the Scala 3 fast path) reads them in the body's order. A Scala 3
quote pattern also solves an ignored parameter to `Nothing`.

So the engine first asks `needsUnification(hkt)`. It is `true` when the constructor's body does not apply its
parameters in order, but uses them only as type arguments of applied types. Then `unifyTypeArguments(hkt, tpe)` matches
the body against the type: through `baseType` at class heads (so subtypes match), with `=:=` for repeated parameters,
`None` for ignored ones, and a final `tpe <:< hkt[found]` check. All other constructors keep the fast paths and edge
cases (variance, singletons, prefixes, `IArray`). The unifier does not care about the kinds of the holes, so it serves
`CtorK1` (and constructors of any other kind) as well.

A type lambda applied inside `Expr.quote` on Scala 2 is emitted by `CrossQuotes.typeConstructorTree` as
`({ type L[a] = ... })#L`: `AppliedTypeTree(TypeTree(polyType), args)` is typed as `Any[args]`.

### `AnyK1`/`AnyK2` inside quotes

The labels that `Type.decompose1`/`decompose2` use for a constructor found while the macro runs are classes of
`MacroCommons`, not abstract types. Both cross-quotes implementations treat them like abstract constructors when a
`Type.Ctor1[AnyK1]`/`Type.Ctor2[AnyK2]` is in implicit scope (`isConstructorLabel`): the Scala 3 typed phase collects
them as free types (so Staging heals them with the evidence), the Scala 2 macros substitute them in `Type.of` (by
symbol, with `Type.map`: `substituteTypes` only replaces references without a prefix) and in `Expr.quote` (the
`Select(This(...), AnyK1)` of the typed tree is replaced by the stub).

### Use a different type in every position in tests

Tests of type arguments must use pairwise-distinct types (`CrossCtorTestGen.distinctTypes`: `Int`, `String`, ...,
`Unit`, `Distinct11`..`Distinct22`, and `Fixed` for the position set by `setX`), and assert the extracted arguments,
not only `unapply(...).isDefined`. With the same type everywhere, arguments read in the wrong order pass unnoticed.
Include aliases and lambdas that reorder, repeat, fix and ignore their parameters (`Alias.Swapped2`, `Alias.Rotated3`,
`Alias.Duplicated1`, `Alias.FixedFront1`, `Alias.Extra1`, `Alias.Reversed22`).

### Dollar sign escaping in string interpolation

When generating code that contains literal `$` characters (e.g. Scala 3 synthetic type parameter names like `_$1`, `_$2`), be careful with Scala string interpolation:

```scala
// WRONG: s"_$$i" with 4 dollar signs produces literal "_$i" for every iteration
// because $$ = literal $, then i is treated as literal text

// CORRECT: s"_$$${i}" or s"_$$$i" produces "_$1", "_$2", etc.
// because $$ = literal $, then ${i} or $i interpolates the variable
```

This is a common source of bugs in the test generators. If generated expected values contain `$` followed by a number, double-check the escaping.

### Scala 3 synthetic type lambda parameter naming

When `setA` is called on a type constructor, Scala 3 produces a type lambda with synthetic parameter names that differ from the original:

| Source                                            | Example                      | Synthetic params                |
|---------------------------------------------------|------------------------------|---------------------------------|
| `Type.Ctor1.of[Either].setA[String]` → `Ctor1`    | `Either[String, _]`          | `X`                             |
| `Type.Ctor2.of[Arity3].setA[String]` → `Ctor2`    | `Arity3[String, _, _]`       | `X, Y`                          |
| `Type.Ctor3.of[Arity4].setA[String]` → `Ctor3`    | `Arity4[String, _, _, _]`    | `B, C, D` (original names)      |
| `Type.Ctor21.of[Arity22].setA[String]` → `Ctor21` | `Arity22[String, _, ..., _]` | `B, C, ..., V` (original names) |
| `Type.Ctor22.of[Arity22]` (no setA) → `Ctor22`    | `Arity22[_, ..., _]`         | `A, B, ..., V` (original names) |

The pattern: **Ctor1 and Ctor2 (after setA) use synthetic names `X` and `X, Y`**. All higher arities preserve the original parameter names starting from `B`. This matters for `asUntyped` and `typeOf` expected values in tests.

### Version-specific bridge patterns

The Scala 2 bridge is a **macro bundle class** (`final private class ... (val c: blackbox.Context)`). Methods are "Impl" suffixed and typically forward to the shared trait.

The Scala 3 bridge uses **inline def + private splice method** pairs in the companion object:
```scala
inline def testXxx: Data = ${ testXxxImpl }
private def testXxxImpl(using q: Quotes): Expr[Data] =
  new CrossCtorInjectionFixtures(q).testXxx
```

The `testCtorExtractN` methods are the exception — they contain substantive logic (not just forwarding) because they need to use platform-specific APIs (`c.weakTypeOf` on Scala 2, `TypeRepr.of` + `AppliedType` match on Scala 3).

### sbt shutdown after project/ changes

Since all generators live in `project/`, modifying them changes the build definition. After any change to files in `project/`, run:
```bash
sbt --client "shutdown"
```
before the next `sbt --client` command, to force sbt to reload the build definition.


## Testing workflow

After modifying any generator:

```bash
# 1. Shutdown sbt (required after project/ changes)
sbt --client "shutdown"

# 2. Clean and test
sbt --client "quick-clean ; quick-test" 2>&1 | tee /tmp/sbt-output.txt
```

If tests fail, inspect the generated files in `target/jvm-2.13/src_managed/` and `target/jvm-3/src_managed/` to understand what was actually produced. Compare against the expected values in the spec to identify mismatches.
