# User-defined type constructors: design and edge cases

Hearth ships `Type.Ctor1`..`Type.Ctor22` (constructors taking proper types) and `Type.CtorK1` (`F[_[_]]`). Macros
deriving e.g. tagless-final algebras with extra parameters need other kinds: `Alg[_[_], _]`, `Res[_, _[_]]`,
`BiAlg[_[_], _[_]]`, `HK[_[_, _]]`. This document is the plan the implementation follows: the design, the decisions, and
the matrix of edge cases with the expected behaviour of each one and the test that checks it. Keep it in sync with the
tests when either changes.

## Building blocks

1. **One engine** (`CrossQuotes.CtorEngine`, see [Instruction for developing type
   constructors](instruction-for-developing-type-constructors.md)) applies a constructor of any kind to its arguments
   and reads the arguments back (fast paths, then the unifier, which treats holes of any kind alike).
2. **A marker supertype, `Type.Ctor`** (`def asUntyped: UntypedType`). Every constructor evidence extends it, and by
   convention **the constructor is the last type argument** of the evidence's type. Cross-Quotes recognise evidences by
   this type, not by their names (see [Which evidence a quote uses](#which-evidence-a-quote-uses)).
3. **Helpers for implementing a constructor**: `Type.Ctor.applyArguments[R](ctor)(args*)` and
   `Type.Ctor.unapplyArguments(ctor, tpe)` run the engine for `ctor.asUntyped`, and check the number, the kinds and the
   bounds of the arguments.
4. **`Type.Ctor.Of[C]`**, an implicit evidence of the `UntypedType` of the constructor of `C` (its last type argument),
   materialized where it is summoned: by a macro on Scala 2, by the Cross-Quotes plugin after the typer on Scala 3 (in
   both of its modes). It makes a constructor's `of[HKT]` an ordinary method.
5. **`@GenerateCtor`**, an optional shortcut that writes the bodies of 3. and 4. from the signatures.

## The hand-written form is the supported one

A user-defined constructor is written in code shared by Scala 2 and Scala 3, **entirely by hand**:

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

No annotation, compiler flag or plugin feature is needed to define one, and Cross-Quotes recognise it on both Scala
versions only because its type extends `Type.Ctor`.

## `@GenerateCtor`: the optional shortcut

The annotation writes exactly the code above from the signatures:

```scala
@GenerateCtor
trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
  def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]]
  def unapply[X](X: Type[X]): Option[(Type.Ctor1[AnyK1], ??)]
}
```

- `apply` gets `Type.Ctor.applyArguments[R](this)(...)`, where `R` is the type in its result `Type[R]`, and each
  implicit evidence (one per type parameter, in order, each the evidence of its type parameter) becomes
  `UntypedType.fromTyped[A]` for a `Type[A]` or `F.asUntyped` for a constructor evidence;
- `unapply` gets `Type.Ctor.unapplyArguments(this, X).map((args: List[UntypedType]) => ...)`, where each value of the
  result `Option[...]` (one, or a tuple of one per parameter of `HKT`) becomes `UntypedType.toTyped[Any](args(i)).as_??`
  for `??`, `args(i)` for `UntypedType`, and `P.fromUntyped[L](args(i))` for an evidence type `P[L]` (`Type.Ctor1[AnyK1]`,
  `Type.CtorK1[L]`, or another user-defined constructor with a `fromUntyped`);
- the companion gets `of` and `fromUntyped` (created if it does not exist);
- members with a body are left alone, and `apply`/`unapply` are optional.

Rules the implementation keeps:

- it only generates what can be written by hand with the public helpers, so a generated constructor and a hand-written
  one are indistinguishable (the same scenarios run against both, see the matrix);
- the generation is syntactic and the same on both versions: a Scala 2 macro annotation (`GenerateCtorMacros`) and a
  pre-typer phase of the Cross-Quotes plugin (`GenerateCtorPhase`, in both its typed and untyped modes). The generated
  code is then type-checked like hand-written code, so type errors in it are normal compile errors;
- `-Ymacro-annotations` is needed on Scala 2 only by the modules that declare annotated constructors (a module with
  hand-written constructors compiles without it - tested).

Why the shortcut does not replace the hand-written form: the bodies are one typed line each, and a Scala 2 macro
annotation needs a compiler flag. Why `of` is not a macro: a Scala 2 macro cannot expand in the module that defines it,
which is the module using the constructor in its macros - the `Type.Ctor.Of` implicit avoids that.

## Which evidence a quote uses

The same rule on Scala 2 and on Scala 3 (typed rewriting), for a type constructor `G` used by `Type.of`/`Expr.quote`:

1. the candidates are the implicit values in scope whose type extends `Type.Ctor` with `G` as the last type argument:
   implicit parameters and values of the enclosing method, implicit parameters of the outer methods, implicit members
   of the enclosing classes and traits (with a written type, on Scala 2), and imported implicits (named or wildcard);
2. an inner candidate shadows an outer one with the same name;
3. if exactly one candidate has the built-in type (`Type.CtorN[G]`, `Type.CtorK1[G]`), it is used, otherwise if there
   is exactly one candidate, it is used;
4. two or more built-in candidates, or no built-in one and two or more others, are a compile error: `Cross-Quotes: several type constructor evidences of
   G are in implicit scope (first, second), so it is ambiguous which constructor G stands for - keep only one of them`;
5. without candidates, the built-in evidence is summoned (an implicit `def`, the implicit scope); without one either,
   the compiler reports the missing `scala.quoted.Type[G]` (Scala 3) or the generated code does not compile (Scala 2).

The evidences are resolved only for the constructors that a quote uses, so unrelated evidences never cause errors.

## Bounds

`applyArguments` checks every proper-type argument against the bounds of its parameter (with the other arguments
substituted, so F-bounded parameters work), and fails the expansion with `Type.Ctor.applyArguments: the type argument 1
of hearth.examples.userctors.ValBox (java.lang.String) is not within its bounds: >: scala.Nothing <: scala.AnyVal`.
`unapplyArguments` does not match when the arguments it reads are outside of the bounds (e.g. an alias
`type ValAlias[A <: AnyVal, F[_]] = Alg[F, A]` does not match `Alg[Option, String]`). The bounds of parameters that are
type constructors themselves are left to the compiler (Scala checks them when the evidence type is written).

## The untyped Cross-Quotes mode (`typed=false`, Scala 3)

That rewriting runs before the typer, so it cannot tell which implicit is a `Type.Ctor` evidence: it turns only the
evidences it recognises by name (`Type.CtorN`, `Type.CtorK1`) into `scala.quoted.Type` givens. The native quotes it
makes are not healed by the typer but by the compiler's Staging phase, which runs after the Cross-Quotes post-typer
phase (`hearth:cross-quotes-evidences`, `CrossQuotesTypedPhase(evidencesOnly = true)`). That phase:

- materializes `Type.Ctor.Of`;
- for every native quote and `scala.quoted.Type.of` inside a `MacroCommons`, finds the abstract type constructors that
  Staging will have to heal and that have no `scala.quoted.Type` given (an implicit search that only finds the
  compiler's synthesized `Type.of[G]` counts as none), and adds a given for each of them, picked by the same rule as the
  typed mode (the same code), with the same ambiguity error;
- gives the `AnyK1`/`AnyK2` labels a given of its own: with the one the pre-typer rewriting makes from a
  `Type.Ctor2[AnyK2]`, Staging leaves the label class in the quote instead of the constructor.

So user-defined evidences work in quotes in both modes, with the same errors, and every test runs in the untyped row
too.

## Binary compatibility

- `Type.Ctor` is a new nested trait; `Type.CtorN.Bounded` and `Type.CtorK1` gain it as a parent. Its only member,
  `asUntyped`, they already declare, so classes compiled against 0.4.7 still implement it.
- The helpers live in the companion `object Ctor`, not in the trait: a concrete member of a trait that macro-expanded
  user code implements (`Bounded`) would be a new forwarder obligation. The object is a new module accessor of the nested
  trait `TypeConstructors#Ctors`, which only Hearth's own `Type` object implements, so its `ReversedMissingMethodProblem`
  is filtered (like `Types#TypeModule.Cache`).
- `Type.Ctor.Of.fromQuoted` is public because the code the Scala 3 plugin generates in the user's macro calls it;
  `GenerateCtor` is a new top-level class; the engine and its helpers on `CrossQuotes` are `private[hearth]`.

## Edge-case matrix

`✓` - supported and tested; `✗` - rejected, with the message (all messages are identical on both versions). Unless
noted, every row is tested for the hand-written and the generated form, on Scala 2, Scala 3 typed and untyped, LTS and
Next-LTS, on JVM, Scala.js and Scala Native.

Tests (in `hearth-tests`, `hearth-sandwich-tests`):

| Test                         | Directory                  | What                                                               |
|------------------------------|----------------------------|--------------------------------------------------------------------|
| `UserCtorSpec`, `GeneratedCtorSpec` | `src/test/scala/`   | the same scenarios against hand-written and generated constructors |
| `UserCtorQuotesSpec`         | `src/test/scala/`          | evidences in `Type.of`/`Expr.quote`                                |
| `CtorEvidenceRulesSpec`, `CtorMarkerSpec` | `src/test/scala/` | where evidences are found and which one is used          |
| `UserCtorCompileErrorsSpec`  | `src/test/scalajvm/`       | compile errors, by the real compiler in a separate JVM (`NegCompiler`) |
| `UserCtorsSandwichSpec`      | `hearth-sandwich-tests`    | constructors applied to types compiled by the other Scala version  |

### Kinds and forms

| Case                                                              | Expected                                            | Test |
|-------------------------------------------------------------------|-----------------------------------------------------|------|
| hand-written, without annotation, flag or plugin feature          | ✓                                                   | `UserCtorSpec`, `UserCtorCompileErrorsSpec` "compile without -Ymacro-annotations" |
| generated by `@GenerateCtor`                                      | ✓ the same results                                  | `GeneratedCtorSpec` |
| `F[_[_], _]`, `F[_, _[_]]`, `F[_[_], _[_]]`, `F[_[_, _]]`, `F[_[_[_]]]` | ✓ apply, unapply, unapply of a subtype, of, fromUntyped | "of every kind" |
| variance (`F[+_]`, `-A`)                                          | ✓                                                   | "of aliases ... variant parameters" |
| alias reordering / ignoring its parameters                        | ✓ own order / never matches                         | "of aliases ..." |
| alias fixing a parameter                                          | ✓                                                   | `CtorEngineSpec` (same engine) |
| a constructor read by one constructor, used in another            | ✓                                                   | "composed" |
| a constructor from `decompose1`/`decompose2`/`UntypedType.typeConstructor` (an unapplied class) as an argument | ✓                     | "constructors returned by decompose1, ..." |
| bounded parameters                                                | ✓ apply rejects, unapply does not match             | "with bounded parameters" |
| type lambdas instead of aliases                                   | ✓ like aliases (shared tests use aliases: the lambda syntax differs between versions) | engine tests |
| types compiled by the other Scala version                         | ✓                                                   | `UserCtorsSandwichSpec` |

### Use sites and evidences

| Case                                                                 | Expected                     | Test |
|----------------------------------------------------------------------|------------------------------|------|
| `of[Alg]`, `of[G]` with an evidence of `G` in scope                  | ✓                            | `UserCtorQuotesSpec` |
| evidences as implicit parameters in `Type.of`, `Expr.quote`, nested quotes, lambdas, anonymous classes, two user constructors at once | ✓ | `UserCtorQuotesSpec`, `CtorMarkerSpec` |
| evidences as members of enclosing classes and traits (also an abstract type member as the constructor) | ✓ | `CtorEvidenceRulesSpec` |
| imported evidences (named, wildcard)                                 | ✓                            | `CtorEvidenceRulesSpec` |
| a built-in and a user evidence of the same constructor               | ✓ the built-in one           | `CtorEvidenceRulesSpec` |
| bounded evidences: `Type.CtorN.UpperBounded`, `Type.CtorN.Bounded`, a user-defined constructor with bounded parameters | ✓ | `CtorEvidenceRulesSpec` |
| `AnyK1`/`AnyK2` labels standing for a decomposed constructor        | ✓                            | `AnyKLabelSpec` |
| an inner evidence with the same name as an outer one                 | ✓ the inner one              | `CtorEvidenceRulesSpec` |
| two evidences (in one method, in a method and its class, two built-in) | ✗ ambiguity error          | `UserCtorCompileErrorsSpec` |
| no evidence of `G` at all                                            | ✗ Scala 3 (both modes): the compiler's `Reference to G within quotes requires a given scala.quoted.Type[G]`; Scala 2: `G` is quoted by name, so the expanded code does not compile | `UserCtorCompileErrorsSpec` |

### Mistakes

| Mistake                                                         | Message                                                         |
|-----------------------------------------------------------------|-----------------------------------------------------------------|
| `@GenerateCtor` on a class / an object                          | `@GenerateCtor: can only annotate a trait, and X is a class` / `... is an object` |
| no type parameters / last one is not a constructor              | `@GenerateCtor: X has to take the type constructor as its last type parameter ...` / `the last type parameter of X (A) has to be a type constructor` |
| not extending `Type.Ctor`                                       | `@GenerateCtor: X has to extend Type.Ctor`                      |
| abstract members besides `apply`/`unapply`/`asUntyped`          | `@GenerateCtor: X has abstract members that cannot be generated: extra` |
| the companion already defines `of`/`fromUntyped`                | `@GenerateCtor: the companion of X already defines of, which @GenerateCtor generates` |
| `apply`: wrong number or kind of type parameters, missing/wrong evidences, wrong result | `apply of X has to take one type parameter per parameter of HKT (2), but takes 1`; `type parameter F of apply of X does not have the kind of the parameter 1 of HKT`; `apply of X has to take exactly one implicit evidence per type parameter, in one parameter list`; `the evidence A of apply of X has to be the evidence of its type parameter A (its last type argument)` / `... has to be a Type[A]` / `... has to be a type constructor evidence (e.g. Type.Ctor1[F])`; `apply of X has to return Type[HKT[...]]` |
| `unapply`: wrong signature, number or kind of values            | `unapply of X has to have the signature unapply[X](X: Type[X]): Option[...]`; `unapply of X has to return Option[...] of one value per parameter of HKT`; `... has to return one value per parameter of HKT (2), but returns 1`; `... cannot return Int: each value has to be ??, UntypedType or an evidence of a type constructor` |
| Scala 2 without `-Ymacro-annotations` / Scala 3 without the plugin | `@GenerateCtor needs the -Ymacro-annotations compiler option on Scala 2 ...` / `@GenerateCtor needs the hearth-cross-quotes compiler plugin on Scala 3` |
| `Type.Ctor.Of[C]` for a `C` not extending `Type.Ctor`           | `Type.Ctor.Of[C]: C does not extend Type.Ctor, so it is not a type constructor evidence` |
| the constructor is not the last type argument                   | `Type.Ctor.Of[...]: the last type argument of ... (Int) is not a type constructor, while by convention the constructor is the last type argument of a Type.Ctor` |
| `of[G]` without an evidence of `G`                              | ``Type.Ctor.Of[EvidenceK2[G]]: `G` is a type parameter of `of`, so the type constructor it stands for is unknown here - take its evidence as an implicit parameter of `of` instead`` |
| wrong number / kind / bounds of arguments in `applyArguments` (when the macro expands) | `Type.Ctor.applyArguments: ... takes 2 type argument(s), but 1 were given`; `... the type argument 1 of ... (scala.Int) should take 1 type parameter(s), but it takes 0`; `... is not within its bounds: >: scala.Nothing <: scala.AnyVal` |

All of these are tested by `UserCtorCompileErrorsSpec` (the `@GenerateCtor` and `Type.Ctor.Of` ones) or by the "misused" and
"with bounded parameters" scenarios (the `applyArguments` ones).
