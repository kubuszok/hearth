# User-defined type constructors: design and edge cases

Hearth ships `Type.Ctor1`..`Type.Ctor22` (constructors taking proper types) and `Type.CtorK1` (`F[_[_]]`). Macros
deriving e.g. tagless-final algebras with extra parameters need other kinds: `Alg[_[_], _]`, `Res[_, _[_]]`,
`BiAlg[_[_], _[_]]`, `HK[_[_, _]]`. This document is the plan that the implementation follows: the design, the
alternatives that were rejected, and the matrix of edge cases with the expected behaviour of each one (a test or an
error message). Keep it in sync with the tests in `hearth-tests` (`UserCtorFixturesImpl`, `UserCtorSpec`) when either
changes.

## Building blocks

1. **One engine** (`CrossQuotes.CtorEngine`, see [Instruction for developing type
   constructors](instruction-for-developing-type-constructors.md)). It applies a constructor of any kind to its
   arguments and reads the arguments back (fast paths, then the unifier, which treats the holes of any kind alike).
   The built-in constructors are generated wrappers over it.
2. **A marker supertype, `Type.Ctor`** (`def asUntyped: UntypedType`). Every constructor evidence extends it, and by
   convention **the constructor is the last type argument** of the evidence's type: `Type.Ctor2[F]` is
   `Type.Ctor2.Bounded[Nothing, Any, Nothing, Any, F]`, `Type.CtorK1[F]` is itself. Cross-quotes recognise evidences by
   this type instead of by name:
    - Scala 2: an implicit value or parameter of an enclosing method whose type derives from `Type.Ctor` is used for its
      last type argument;
    - Scala 3 (typed cross-quotes): for an abstract type of a kind Hearth has no built-in constructor for (or when there
      is no built-in one in scope), the phase looks at the implicits in scope whose type derives from `Type.Ctor` with
      that type as the last type argument, and summons that type with a regular implicit search.
3. **Helpers for implementing a constructor**: `Type.Ctor.applyArguments[R](ctor)(args*)` and
   `Type.Ctor.unapplyArguments(ctor, tpe)`, which run the engine for `ctor.asUntyped` and check the number and the
   kinds of the arguments.
4. **`Type.Ctor.Of[C]`**, an implicit evidence of the `UntypedType` of the constructor of `C` (`C`'s last type argument),
   materialized where it is summoned: by a macro on Scala 2, by the typed cross-quotes phase on Scala 3. It lets a
   constructor's `of[HKT]` be an ordinary method.

A user-defined constructor, written once in code shared by Scala 2 and Scala 3:

```scala
trait AlgebraCtors { this: MacroCommons =>

  /** A type constructor of kind `(* -> *, *) -> *`. */
  trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
    final def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]] =
      Type.Ctor.applyArguments[HKT[F, A]](this)(F.asUntyped, UntypedType.fromTyped[A])
    final def unapply[X](X: Type[X]): Option[(Type.Ctor1[AnyK1], ??)] =
      Type.Ctor.unapplyArguments(this, X).map { args =>
        (Type.Ctor1.fromUntyped[AnyK1](args(0)), UntypedType.toTyped[Any](args(1)).as_??)
      }
  }
  object CtorK2 {
    def of[HKT[_[_], _]](implicit HKT: Type.Ctor.Of[CtorK2[HKT]]): CtorK2[HKT] = fromUntyped[HKT](HKT.asUntyped)
    def fromUntyped[HKT[_[_], _]](untyped: UntypedType): CtorK2[HKT] = new CtorK2[HKT] {
      val asUntyped: UntypedType = untyped
    }
  }
}
```

## Hand-written constructors are the supported form

A user-defined constructor is written **entirely by hand**, as above: the trait extends `Type.Ctor`, and its bodies call
the helpers. No annotation, compiler flag or plugin feature is needed to define one. Cross-Quotes recognise it on both
Scala versions just because its type extends `Type.Ctor`, and it behaves the same on Scala 2 and Scala 3. Any code
generation added later (an annotation filling in the bodies) has to stay an **optional shortcut**:

- it may only generate what can be written by hand with the public helpers, so a generated constructor and a
  hand-written one are indistinguishable to Cross-Quotes and to users;
- the compiler flag it needs (`-Ymacro-annotations` on Scala 2) is needed only in the modules that opt in to it;
- it has to work alike on Scala 2 and Scala 3;
- docs and skills show the hand-written form first, and the generated one as the shortcut.

## Why not generate the constructors from annotated signatures

The intended design was: the user writes the signatures, puts a Hearth annotation on the trait, and something generates
the bodies of `apply`/`unapply`/`of`/`asUntyped`. The options, and why they were not chosen:

- **A Scala 2 macro annotation** works (it is precompiled in Hearth), but it needs `-Ymacro-annotations` in every
  module that declares a constructor, and it can only generate the bodies. `of` cannot be generated as a macro: a Scala
  2 macro cannot be expanded in the module that defines it, and the module defining the constructor is the one using it
  in its macros.
- **Scala 3** has no non-experimental macro annotations that add or implement definitions. The cross-quotes plugin
  could fill the bodies in its pre-typer phase, but only syntactically (it cannot see kinds or types yet), so every
  shape of signature would need its own rewriting rule, and mistakes would surface as errors in generated code.
- **The bodies are one line each** with the helpers, and they are typed: a wrong result type or a missing evidence is
  an ordinary compile error in the macro library. What a generator would check (the number and kinds of the
  arguments) the helpers check when the macro runs, and `Type.Ctor.Of` checks the shape of the constructor's type when
  the macro library compiles.
- **Recognition needs no annotation**: extending `Type.Ctor` is what makes a value an evidence, on both platforms.

So the annotation and the generation would only remove two one-line bodies, at the cost of a compiler flag on Scala 2
and a syntactic rewriting on Scala 3. They can be added later on top of the same helpers without changing the API. The
built-in constructors follow the same convention (they extend `Type.Ctor`, their constructor is the last type
argument, they are implemented with the engine); they are generated only because there are 22 arities with bounds and
`setX` methods, and because they cache the engine's per-constructor state.

## Binary compatibility

- `Type.Ctor` is a new nested trait; `Type.CtorN.Bounded` and `Type.CtorK1` gain it as a parent. Its only member,
  `asUntyped`, they already declare (on Scala 2 with the body that reads the `HKT` field of anonymous classes expanded by
  older macros), so classes compiled against 0.4.7 still implement it. No MiMa filter is needed.
- The helpers live in the companion `object Ctor`, not in the trait: a concrete member of a trait that macro-expanded
  user code implements (`Bounded`) would be a new forwarder obligation. The object is a new module accessor of the nested
  trait `TypeConstructors#Ctors`, which only Hearth's own `Type` object implements, so its `ReversedMissingMethodProblem`
  is filtered (like `Types#TypeModule.Cache`).
- `Type.Ctor.Of.fromQuoted` is public because the code the Scala 3 plugin generates in the user's macro calls it; the
  engine and its helpers on `CrossQuotes` are `private[hearth]`.

## Edge-case matrix

`✓` - supported and tested (the test is named in the last column); `✗` - rejected, with the error message; `doc` -
documented behaviour without a test of its own. Tests live in `hearth-tests`: `UserCtorSpec` and `CtorMarkerSpec`
(`src/test/scala-typed-cq/`, run by every Scala 2 and typed Scala 3 row, on JVM, Scala.js and Scala Native),
`UserCtorMistakesScala2Spec` (`src/test/scala-2/`), `CtorEngineSpec` (`src/test/scala/`).

### Kinds

| Case                                                          | Expected behaviour                                    | Test                                              |
|---------------------------------------------------------------|-------------------------------------------------------|---------------------------------------------------|
| a hand-written constructor, without any annotation or compiler flag | ✓ (every user-defined constructor in the tests is written this way, on both Scala versions) | `UserCtorSpec`, `CtorMarkerSpec` |
| `F[_[_], _]`, `F[_, _[_]]`, `F[_[_], _[_]]`                     | ✓ apply, unapply, `of`, `fromUntyped`                 | `UserCtorSpec` "of every kind"                    |
| `F[_[_, _]]` (a parameter taking 2 types)                     | ✓ the argument is a `Type.Ctor2`                      | `UserCtorSpec` "of every kind"                    |
| `F[_[_[_]]]` (a parameter of kind `(* -> *) -> *`)            | ✓ the argument is a `Type.CtorK1`                     | `UserCtorSpec` "of every kind"                    |
| kinds Hearth ships (`F[_, _]`) with an evidence of another type | ✓                                                    | `CtorMarkerSpec` "for a kind with a built-in constructor" |
| no constructor (`Of[C[Int]]` for `trait C[A] extends Type.Ctor`) | ✗ "is not a type constructor" (see mistakes)        | `UserCtorMistakesScala2Spec`                      |
| variance (`Variant[F[+_], -A]`)                               | ✓ arguments are read off the base type, not solved    | `UserCtorSpec` "of aliases ... variant parameters" |
| bounded parameters (`F[A <: AnyVal]`)                          | doc: the helpers do not check bounds; `unapply` of an alias or lambda checks `tpe <:< F[found]` | - |
| kind-polymorphic parameters (`F[_ <: AnyKind]`, Scala 3)      | doc: not expressible on Scala 2, not supported        | -                                                 |

### Forms of the constructor

| Case                                                        | Expected behaviour                                  | Test                                         |
|-------------------------------------------------------------|-----------------------------------------------------|----------------------------------------------|
| class or trait                                              | ✓                                                   | `UserCtorSpec` "of every kind"               |
| alias reordering its parameters (`type Flip[A, F[_]] = Alg[F, A]`) | ✓ arguments in the alias' order              | `UserCtorSpec` "of aliases ..."              |
| alias fixing a parameter (`type Fixed[F[_]] = Alg[F, String]`) | ✓ unapply checks the fixed argument              | `CtorEngineSpec` (`Type.CtorK1`, same engine) |
| alias ignoring a parameter (`type Ignoring[F[_], A] = Int`)   | ✓ unapply never matches                             | `UserCtorSpec` "of aliases ..."              |
| type lambda (`[F[_], A] =>> Alg[F, A]`, kind-projector)     | doc: like an alias (shared tests use aliases, the syntax differs between the versions) | - |
| nested applications (`Alg[Option, List[Int]]`)              | ✓ a proper-type argument is a whole type            | `UserCtorSpec` "of every kind"               |
| subtype of an application (`class AlgOfOptionInt extends Alg[Option, Int]`) | ✓ unapply reads the base type       | `UserCtorSpec` "of every kind"               |
| constructor read by another constructor's `unapply`, used in a third one's `apply` | ✓                            | `UserCtorSpec` "composed"                    |

### Use sites

| Case                                                                       | Scala 2  | Scala 3 (typed) | Test                                 |
|----------------------------------------------------------------------------|----------|-----------------|--------------------------------------|
| `apply`/`unapply` in macro code                                            | ✓        | ✓               | `UserCtorSpec`                       |
| `CtorK2.of[Alg]` for a concrete `Alg`                                      | ✓        | ✓               | `UserCtorSpec`                       |
| `CtorK2.of[G]` for a type parameter `G` with an evidence in scope          | ✓ (the evidence's `asUntyped`) | ✓ | `UserCtorSpec` "as implicit evidences" |
| `CtorK2.of[G]` for a type parameter `G` without an evidence                | ✗        | ✗               | `UserCtorMistakesScala2Spec`         |
| evidences as implicit parameters, in `Type.of` and `Expr.quote`            | ✓        | ✓               | `UserCtorSpec`, `CtorMarkerSpec`     |
| `Expr.quote` inside `Expr.splice` inside `Expr.quote`                      | ✓        | ✓               | `UserCtorSpec`, `CtorMarkerSpec`     |
| lambdas and anonymous classes inside the quote                             | ✓        | ✓               | `UserCtorSpec`, `CtorMarkerSpec`     |
| evidence as a local `implicit val`                                         | ✓        | ✓               | `UserCtorSpec` "composed" (`implicit val F: Type.Ctor1[AnyK1]` from an `unapply`) |
| evidence as an implicit member of a class                                  | doc: not found (only enclosing methods are searched, as for `Type.CtorN`) | ✓ (implicit search) | - |
| `-P:hearth.cross-quotes:typed=false`                                       | n/a      | ✗ (see mistakes); evidences of other kinds are not recognised in quotes | checked manually |

### Several constructors in scope

| Case                                                        | Expected behaviour                                                     | Test           |
|-------------------------------------------------------------|------------------------------------------------------------------------|----------------|
| evidences of different user traits for different types      | ✓ each type is healed with its own                                     | `UserCtorSpec` "as implicit evidences" (`G: CtorK2[G]`, `H: CtorKK[H]` in one quote) |
| a built-in and a user evidence of the same constructor      | doc: Scala 3 summons the built-in one first, Scala 2 uses the first one in the source; both stand for the same constructor | - |
| two evidences of the same trait for the same type           | doc: Scala 3 - the implicit search is ambiguous, so the type is not healed and Staging reports the missing `scala.quoted.Type`; Scala 2 - the first one in the source is used | - |

### Platforms

| Case                                                            | Expected behaviour                                                |
|-----------------------------------------------------------------|-------------------------------------------------------------------|
| Scala 2.13 / Scala 3 LTS / Next-LTS                             | ✓ the same shared tests, with identical expected values          |
| Scala 3 Next (3.10)                                             | ✓ compiled by the Next row (`scala-typed-cq` is part of it)      |
| Scala.js / Scala Native                                         | ✓ everything runs at compile time; the shared tests run on every platform |
| sandwich (a constructor from a module of the other Scala version) | doc: the engine only reads the compiler's types, nothing depends on where the constructor was compiled |

### Mistakes when defining or using a constructor

Reported with the same message on both Scala versions (Scala 2 by the implicit macro of `Type.Ctor.Of`, Scala 3 by the
typed Cross-Quotes phase), while the macro library compiles, unless noted:

| Mistake                                                        | Message                                                                                       |
|----------------------------------------------------------------|-----------------------------------------------------------------------------------------------|
| `Type.Ctor.Of[C]` for a `C` that does not extend `Type.Ctor`   | `Type.Ctor.Of[C]: C does not extend Type.Ctor, so it is not a type constructor evidence`       |
| the constructor is not the last type parameter (`trait Misordered[HKT[_[_]], A] extends Type.Ctor`) | `Type.Ctor.Of[Misordered[HigherKinded1, Int]]: the last type argument of Misordered[HigherKinded1, Int] (Int) is not a type constructor, while by convention the constructor is the last type argument of a Type.Ctor` |
| `of[G]` for a type parameter `G` without an evidence of it     | ``Type.Ctor.Of[EvidenceK2[G]]: `G` is a type parameter of `of3`, so the type constructor it stands for is unknown here - take its evidence as an implicit parameter of `of3` instead`` |
| wrong number of arguments in `applyArguments` (when the macro expands, `HearthRequirementError`) | `Type.Ctor.applyArguments: hearth.examples.userctors.Alg takes 2 type argument(s), but 1 were given` |
| an argument of the wrong kind in `applyArguments` (when the macro expands, `HearthRequirementError`) | `Type.Ctor.applyArguments: the type argument 1 of hearth.examples.userctors.Alg (scala.Int) should take 1 type parameter(s), but it takes 0` |
| Scala 3 with `typed=false`                                     | `Type.Ctor.Of requires the typed Cross-Quotes (the default since 0.4.8): install the cross-quotes plugin and do not set -P:hearth.cross-quotes:typed=false` |
| evidence missing where a quote uses the constructor            | as for `Type.CtorN`: Scala 3 - "Reference to G within quotes requires a given scala.quoted.Type[G] in scope"; Scala 2 - the generated code does not compile where the macro expands (`not found: type G`) |
| an abstract member besides `asUntyped`, a wrong result type, a missing evidence parameter in `apply` | ordinary compile errors in the macro library: the bodies are typed code |
| a missing annotation or compiler flag                          | none are needed                                                                               |

Scala 3 reports `Type.Ctor.Of` mistakes after the typer, which `compileErrors` in tests does not run, so on Scala 3 they
were checked by compiling a file with the mistakes (the messages above), not by a test.
