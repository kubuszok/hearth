# Cross Quotes

Cross Quotes is a library that provides a unified way to write quoted expressions and type operations that can be compiled on both Scala 2 and Scala 3. It bridges the gap between the different metaprogramming APIs in Scala 2 and Scala 3, allowing you to write code that works across both versions.

## Installation

[![Hearth Cross Quotes JVM versions](https://index.scala-lang.org/kubuszok/hearth/hearth-cross-quotes/latest.svg?platform=jvm)](https://central.sonatype.com/search?q=hearth&namespace=com.kubuszok&name=hearth-cross-quotes_3) <br>

!!! warning "Cross Quotes is implemented as macros on Scala 2 (so it is automatically pulled in with the rest of the library) and as a compiler plugin on Scala 3 — so it has to be added **only** on Scala 3."

!!! example "[sbt](https://www.scala-sbt.org/)"

    ```scala
    libraryDependencies ++= CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((3, _)) => Seq(
        compilerPlugin("com.kubuszok" % "hearth-cross-quotes_3" % "{{ hearth_version() }}")
      )
      case _            => Seq()
    }
    ```

!!! example "[Scala CLI](https://scala-cli.virtuslab.org/)"
    
    ```scala
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    ```

!!! info "Since 0.4.8 the Scala 3 plugin rewrites Cross Quotes after type checking, by symbol"

    It rewrites only calls of Hearth's own methods and finds the `Type`s that quotes need with an implicit search.
    `-P:hearth.cross-quotes:typed=false` switches back to the old rewriting - see
    [How the Scala 3 plugin rewrites Cross Quotes](#how-the-scala-3-plugin-rewrites-cross-quotes).

!!! info "Since 0.4.8 the Scala 3 plugin also generates macro entry points"

    For `@CrossMacroBundle` traits and `@CrossMacro` defs it generates the Scala 3 bundle classes and `inline def`s, so
    that one shared source file defines a cross-compiled macro - see [Generated entry points](#generated-entry-points).
    This is optional: hand-written bundles and adapters keep working, and files that do not use the annotations are
    left alone.

!!! tip "Using a coding agent?"

    Install the `hearth` agent skills, so that the agent knows Hearth's API and pitfalls. In Claude Code:

    ```
    /plugin marketplace add kubuszok/agent-skills
    /plugin install hearth@kubuszok
    ```

    For Codex, Cursor, GitHub Copilot, OpenCode, Gemini CLI and others, see the
    [agent-skills README](https://github.com/kubuszok/agent-skills#installation).

## The Problem

Scala 2 and Scala 3 have fundamentally different metaprogramming systems:

- **Scala 2**: Uses macros with `scala.reflect.macros.blackbox.Context` and quasiquotes (`q""`, `tq""`, etc)
- **Scala 3**: Uses the new quotes system with `scala.quoted.Expr`, `scala.quoted.Type`, `scala.quoted.Quotes` and proper quotes
  and splices (`'{}` and `${}`)

This means that code using metaprogramming features cannot be shared between Scala 2 and Scala 3 without significant duplication or complex abstractions.

!!! tip "If you only target Scala 2 or only Scala 3, Cross Quotes are optional"

    Native quasi-quotes/quotes work with all of Hearth's other utilities. But using Cross Quotes in a single-version
    macro costs nothing extra: they are rewritten into native quotes once, when your macro library is compiled, not
    each time the macro is expanded, so an expansion costs the same as with native quotes. On Scala 3 any quote, native
    or not, is unpickled once per expansion and copied at each further use, which we measured at about 4-5 µs per use
    more than a tree built with `quotes.reflect` - see
    [Quotes cost a few microseconds per use on Scala 3](best-practices.md#quotes-cost-a-few-microseconds-per-use-on-scala-3).

## The Solution

Cross Quotes provides a unified API that gets transformed into the appropriate native syntax for each Scala version:

- **Scala 2**: Uses a macro to transform Cross Quotes syntax into native **quasiquotes**
- **Scala 3**: Uses a compiler plugin to transform Cross Quotes syntax into native **quotes** (after type checking,
  only the calls of Hearth's own methods - see
  [How the Scala 3 plugin rewrites Cross Quotes](#how-the-scala-3-plugin-rewrites-cross-quotes))

Additionally, under the hood, it passes around and sets some local copy of `blackbox.Context`/`scala.quoted.Quotes`,
that makes the whole process possible.

!!! note "Automatic `Quotes` management"

    Because Cross Quotes handle `scala.quoted.Quotes` passing automatically, you do **not** need to use
    `passQuotes` or `withQuotes` when building expressions with `Expr.quote` / `Expr.splice`. These utilities
    are only needed when using native Scala 3 `'{ ... }` / `${ ... }` syntax — see
    [`passQuotes` and `withQuotes`](basic-utilities.md#passquotes-and-withquotes-scala-3-only) for details.

## Usage

### Basic Type Operations

#### `Type.of[A]`

Get a type representation that works in both Scala 2 and Scala 3:

!!! example "Type without arguments"

    ```scala
    val StringType = Type.of[String]
    ```

This gets transformed to:

!!! example "Scala 2 macro expansion result"

    ```scala
    val StringType = weakTypeTag[String].asInstanceOf[Type[String]]
    ```

!!! example "Scala 3 compiler plugin rewrite"

    ```scala
    val StringType = scala.quoted.Type.of[String]
    ```

If there are some type parameters:

!!! example "Type with type parameters"

    ```scala
    def OptionType[A: Type] = Type.of[Option[A]]
    ```

then it will also handle converting them:

!!! example "Scala 2 macro expansion result"

    ```scala
    def OptionType[A: Type] = {
      implicit val A: WeakTypeTag[A] = Type[A].asInstanceOf[WeakTypeTag[A]]
      weakTypeTag[Option[A]].asInstanceOf[Type[Option[A]]]
    }
    ```

!!! example "Scala 3 compiler plugin rewrite"

    ```scala
    def OptionType[A: Type] = {
      given A: scala.quoted.Type[A] = Type[A].asInstanceOf[scala.quoted.Type[A]]
      scala.quoted.Type.of[Option[A]]
    }
    ```

!!! warning

    Both `weakTypeTag[A]` and `scala.quoted.Type.of[A]` pick up an implicit if it is in scope.

    So writing code like this:

    ```scala
    implicit val A: Type[A] = Type.of[A]
    ```

    generates:

    ```scala
    implicit val A: Type[A] = A // infinite recursion
    ```

    Therefore I **strongly** recommend running `Type.of` in the scope where its results are **not** being pulled in as `implicit`s/`given`s.

    This is necessary because there are no ad-hoc available instances for types that were not passed, e.g. via implicits.

#### Type Constructor Operations

Cross Quotes supports type constructors with up to 22 type parameters:

!!! example "`Type.CtorN[F]` and `Type.CtorN.of[F]` syntax"

    ```scala
    // For type constructors with 1 type parameter
    val optionCtor: Type.Ctor1[Option] = Type.Ctor1.of[Option]

    // For type constructors with 2 type parameters  
    val eitherCtor: Type.Ctor2[Either] = Type.Ctor2.of[Either]

    // For type constructors with 3 type parameters
    val tuple3Ctor: Type.Ctor3[Tuple3] = Type.Ctor3.of[Tuple3]

    // And so on up to Type.Ctor22.of
    ```

Type constructors provide `.apply` and `.unapply` methods to create `Type` and match on it.

!!! example "`Type.CtorN[F]` `.apply` and `.unapply` syntax"

    ```scala
    val optionCtor: Type.Ctor1[Option]

    // We can apply a type to type constructor:
      
    implicit val stringType: Type[String]
    val optionString: Type[Option[String]] = optionCtor[String]

    // And we can unapply it:

    val unknownType: ??
    unknownType.Underlying match {
      case optionCtor(innerType : ??) => // unknownType is Option[innerType]
      case _                          => // unknownType is something else
    }
    ```

You can also specify bounds:

!!! example "`Type.CtorN[F]` bounds"

    ```scala
    // Upper bounded
    val upperBounded = Type.Ctor1.UpperBounded.of[String, Option]

    // Bounded with both lower and upper bounds
    val bounded = Type.Ctor1.Bounded.of[Nothing, String, Option]
    ```

`unapply` of a bounded constructor matches only types whose arguments are within the bounds
(`upperBounded.unapply(Type.of[Option[Int]])` is `None`). On Scala 2 a bound which is an abstract type parameter of the
code creating the constructor, with no `Type` of it in scope, cannot be checked and does not restrict the match; on
Scala 3 a constructor created with `fromUntyped` does not check the bounds either.

#### Partial Application with `setA`, `setB`, ...

For type constructors with 2 or more type parameters, you can fix one parameter at a time to produce a smaller type constructor:

!!! example "Partial application of type constructors"

    ```scala
    val eitherCtor: Type.Ctor2[Either] = Type.Ctor2.of[Either]

    // Fix the first parameter (A) to String:
    // Returns a Ctor1 for Either[String, _]
    val eitherStringCtor: Type.Ctor1[Either[String, *]] = eitherCtor.setA[String]

    // Fix the second parameter (B) to Int:
    // Returns a Ctor1 for Either[*, Int]
    val eitherIntCtor: Type.Ctor1[Either[*, Int]] = eitherCtor.setB[Int]
    ```

The `setX` methods use the naming convention where type parameters are named `A`, `B`, `C`, ..., so `setA` fixes the first, `setB` the second, etc.

!!! note "Type ascriptions in the example above"

    The `Either[String, *]` and `Either[*, Int]` type ascriptions use Scala 3 syntax. On Scala 2 these types
    are inferred but cannot be written using kind-projector placeholder syntax in this position.

!!! tip "Order of partial application"

    When applying multiple parameters, apply them from the back (last parameter first). This way their names (positions) stay unchanged during partial application:

    ```scala
    // Good: names stay stable
    val ctor = Type.Ctor3.of[MyType]
    val result = ctor.setC[Double].setB[String].setA[Int]

    // Less predictable: after setA, the remaining params shift
    val result2 = ctor.setA[Int].setA[String].setA[Double]
    ```

#### Converting Between Typed and Untyped Representations

Type constructors can be converted to and from their untyped (platform-specific) representation:

!!! example "`asUntyped` and `fromUntyped`"

    ```scala
    val optionCtor: Type.Ctor1[Option] = Type.Ctor1.of[Option]

    // Convert to platform-specific representation
    // (c.universe.Type on Scala 2, TypeRepr on Scala 3)
    val untyped: UntypedType = optionCtor.asUntyped

    // Reconstruct from untyped (e.g. after receiving from another API)
    val reconstructed: Type.Ctor1[Option] = Type.Ctor1.fromUntyped[Option](untyped)

    // The reconstructed ctor works identically:
    val optionInt: Type[Option[Int]] = reconstructed[Int]
    ```

This is useful when you need to pass type constructors through APIs that work with untyped representations, or when extracting a type constructor from a `TypeRepr`/`c.universe.Type` that you obtained through reflection.

#### `Type.Ctor`: what makes a value a type constructor evidence

`Type.CtorN`, their `Bounded`/`UpperBounded` variants and `Type.CtorK1` extend one trait, `Type.Ctor` (since 0.4.8),
which only declares `asUntyped`. By convention the constructor is the **last type argument** of the evidence's type
(`Type.Ctor2[F]` is `Type.Ctor2.Bounded[Nothing, Any, Nothing, Any, F]`). Cross Quotes recognise evidences by this type,
not by their names: an implicit value whose type extends `Type.Ctor` is used for its constructor in `Type.of` and
`Expr.quote`, the way a `Type[A]` is used for `A`. That also holds for evidences of kinds Hearth does not ship:

!!! example "An evidence of `F[_[_], _]` used in a quote"

    ```scala
    // shared code
    trait EvidenceK2[HKT[_[_], _]] extends Type.Ctor

    def emptyOf[G[_[_], _]](implicit G: EvidenceK2[G]): Expr[Option[G[Option, String]]] =
      Expr.quote(Option.empty[G[Option, String]]) // G is the constructor G.asUntyped stands for
    ```

Which evidence a quote uses is decided by the same rule on Scala 2 and on Scala 3:

1. the candidates are the implicit values in scope whose type extends `Type.Ctor` with that constructor as the last type
   argument: implicit parameters and vals of the enclosing method, implicit parameters of outer methods, implicit
   members of the enclosing classes and traits (on Scala 2: with a written type), and imported implicits;
2. an inner candidate shadows an outer one with the same name;
3. if exactly one candidate is a built-in evidence (`Type.CtorN[G]`, `Type.CtorK1[G]`), it is used; otherwise, if there
   is exactly one candidate, it is used;
4. otherwise (two built-in ones, or two or more others) the quote does not compile: `Cross-Quotes: several type
   constructor evidences of G are in implicit scope (G1, G2), so it is ambiguous which constructor G stands for - keep
   only one of them`;
5. without candidates, the built-in evidence is summoned as before.

Only the constructors that a quote uses are resolved, so unrelated evidences in scope never cause errors. The rule is
the same with the old Scala 3 rewriting (`typed=false`).

#### User-defined type constructors

For a kind Hearth does not ship (`Alg[_[_], _]`, `Res[_, _[_]]`, `BiAlg[_[_], _[_]]`, `HK[_[_, _]]`, ...) you can define
a type constructor that works like `Type.CtorN` (since 0.4.8): written once in code shared by Scala 2 and Scala 3, with
`apply`/`unapply`, created with `of[HKT]`, and used by Cross Quotes when it is in implicit scope. You write it by hand -
no annotation, compiler flag or code generation is needed, the bodies are one line each, with the helpers of
`Type.Ctor` (`@GenerateCtor`, below, can write them for you):

!!! example "A type constructor of kind `(* -> *, *) -> *`"

    ```scala
    trait AlgebraCtors { this: MacroCommons =>

      trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
        final def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]] =
          Type.Ctor.applyTypeArgs[HKT[F, A]](this)(F.asUntyped, UntypedType.fromTyped[A])
        final def unapply[X](X: Type[X]): Option[(Type.Ctor1[AnyK1], ??)] =
          Type.Ctor.unapplyTypeArgs(this, X).map { args =>
            (Type.Ctor1.fromUntyped[AnyK1](args(0)), UntypedType.toTyped[Any](args(1)).as_??)
          }
      }
      object CtorK2 {
        def of[HKT[_[_], _]](implicit HKT: Type.Ctor.Of[CtorK2[HKT]]): CtorK2[HKT] = fromUntyped[HKT](HKT.asUntyped)
        def fromUntyped[HKT[_[_], _]](untyped: UntypedType): CtorK2[HKT] = new CtorK2[HKT] {
          val asUntyped: UntypedType = untyped
        }
      }

      def example[G[_[_], _]](implicit G: CtorK2[G]): Expr[Option[G[Option, Int]]] = {
        CtorK2.of[Alg].unapply(Type.of[Alg[List, String]]) // Some((Ctor1 of List, String))
        Expr.quote(Option.empty[G[Option, Int]])           // G is the constructor of the evidence
      }
    }
    ```

The convention: the trait extends `Type.Ctor` and the constructor is its **last type parameter**. Then:

- `Type.Ctor.applyTypeArgs[R](ctor)(args*)` applies the constructor to the untyped arguments (proper types and type
  constructors, in the order of the constructor's parameters) and fails the expansion with an explanation if their
  number, kinds or bounds do not match;
- `Type.Ctor.unapplyTypeArgs(ctor, tpe)` reads the arguments back like `Type.CtorN.unapply` does: through subtypes,
  aliases and lambdas that reorder or fix parameters (`None` if the constructor ignores one, or if an argument is not
  within the bounds of its parameter);
- `Type.Ctor.Of[C]` is the untyped constructor of the evidence type `C`. It is created where it is summoned (a macro on
  Scala 2, the plugin on Scala 3), so `of[HKT]` is an ordinary method. For a type parameter it is the `asUntyped` of
  the evidence in scope.

Mistakes in the constructor's type are reported while the macro library compiles, e.g.
`Type.Ctor.Of[Misordered[HigherKinded1, Int]]: the last type argument of Misordered[HigherKinded1, Int] (Int) is not a type
constructor, while by convention the constructor is the last type argument of a Type.Ctor`, and arguments outside of
the bounds when the macro expands, e.g. `Type.Ctor.applyTypeArgs: the type argument 1 of my.pkg.ValBox (java.lang.String) is
not within its bounds: >: scala.Nothing <: scala.AnyVal`.

!!! tip "`@GenerateCtor`: let Hearth write the bodies"

    The annotation is an optional shortcut: it writes exactly the code above - the bodies of `apply` and `unapply`
    and the companion's `of` and `fromUntyped` - from the signatures, so the two forms behave the same:

    ```scala
    @hearth.GenerateCtor
    trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
      def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]]
      def unapply[X](X: Type[X]): Option[(Type.Ctor1[AnyK1], ??)]
    }
    ```

    `apply` takes one type parameter per parameter of the constructor and one implicit evidence per type parameter
    (`Type[A]` or a type constructor evidence), and returns `Type[HKT[...]]`; `unapply[X](X: Type[X])` returns an
    `Option` of one value (or a tuple of values) per parameter, each `??`, `UntypedType` or a type constructor evidence
    with a `fromUntyped` (`Type.Ctor1[AnyK1]`, `Type.CtorK1[...]`, another user-defined constructor). Members with a body
    are left alone. The annotation needs `-Ymacro-annotations` on Scala 2 and the `hearth-cross-quotes` plugin on
    Scala 3, only in the module that declares the annotated trait. A wrong signature is a compile error that says what
    is expected, the same on both versions, e.g. `@GenerateCtor: can only annotate a trait, and Foo is a class` or
    `@GenerateCtor needs the -Ymacro-annotations compiler option on Scala 2 (in the module that declares the type
    constructor)`.

### Expression Quoting and Splicing

#### `Expr.quote`

As the name suggests, it _quotes_ an expression to create its typed AST representation:

!!! example "Quotation of an expression"

    ```scala
    def simpleExpr: Expr[String] = Expr.quote {
      "Hello, World!"
    }

    def complexExpr: Expr[Int] = Expr.quote {
      val x = 1
      val y = 2
      x + y
    }
    ```

These get transformed to:

!!! example "Scala 2 macro expansion result"

    ```scala
    def simpleExpr: Expr[String] =  c.Expr[String](q"""
      "Hello, World"
    """).asInstanceOf[Expr[String]]

    def complexExpr: Expr[Int] = c.Expr[Int](q"""
      val x = 1
      val y = 2
      x + y
    """).asInstanceOf[Expr[Int]]
    ```

!!! example "Scala 3 compiler plugin rewrite"

    ```scala
    def simpleExpr: Expr[String] = '{
      "Hello, World"
    }.asInstanceOf[Expr[String]]

    def complexExpr: Expr[Int] = '{
      val x = 1
      val y = 2
      x + y
    }.asInstanceOf[Expr[Int]]
    ```

This means that we are writing the code we ultimately want to produce, so the IDE can provide all IntelliSense, syntax highlighting, etc.,
while what actually gets generated is the expression's AST. 

!!! note "Calling another macro inside `Expr.quote`"

    A macro called in the quote (directly, like `TypeName.derived[A]`, or as an implicit it provides, like
    `TypeName[A]`) is expanded where the quote is spliced, with the types the quote is used with there:
    `Expr.quote(TypeName.derived[A].plainPrint)` gives `"scala.collection.immutable.List[scala.Int]"` for
    `A = List[Int]`. On Scala 3 this is how `inline` calls in quotes work (except `transparent inline` ones, which
    the plugin expands while your macro is compiled - see [How the Scala 3 plugin rewrites Cross Quotes](#how-the-scala-3-plugin-rewrites-cross-quotes)). On Scala 2 the quote's body is typed (and its
    macros expanded) while your macro is compiled, so before Hearth 0.4.8 such a macro saw the abstract type parameter
    and the quote gave `"A"`; now `Expr.quote` puts the macro call back into the generated code. This is not done
    for a macro that is not public or that materializes a `scala.reflect` tag (`ClassTag`, `TypeTag`, ...): those keep
    what they expanded to when your macro was compiled. A macro called inside `Expr.splice` runs in your macro, so it
    is not affected.

    The macro also gets the arguments it is called with where the quote is spliced:
    `Expr.quote(Converter.derive(Expr.splice(config)))` passes it the tree of `config`, so a macro that reads its
    arguments (as configuration DSLs do) works as on Scala 3. On Scala 2 a macro call that cannot be expanded while
    your macro is compiled - because it reads an `Expr.splice` argument, or because the macro is defined in the same
    module as your macro - is left as it is in the generated code (since 0.4.8; before, it failed to compile with the
    called macro's error, or with `macro implementation not found`). For that `Expr.quote` is, on Scala 2, a macro
    returning a builder that takes the quoted code (`Expr.quote(...)`, `Expr.quote { ... }` and `Expr.quote[A](...)`
    are written as before).

#### `Expr.splice`

As its name suggests, it _splices_ (or _unquotes_) an AST of an expression back into the code:

!!! example "Splicing of an expression"

    ```scala
    def combineExpressions: Expr[String] = {
      val e1 = Expr.quote(1)
      val e2 = Expr.quote(2)
      
      Expr.quote {
        val a = Expr.splice(e1) + Expr.splice(e2)
        a.toString
      }
    }
    ```

This gets transformed to:

!!! example "Scala 2 macro expansion result"

    ```scala
    def combineExpressions: Expr[String] = {
      val e1 = c.Expr[Int](q"""1""").asInstanceOf[Expr[Int]]
      val e2 = c.Expr[Int](q"""2""").asInstanceOf[Expr[Int]]
      
      c.Expr[String](q"""
        val a = ${e1.asInstanceOf[c.Expr[Int]]} + ${e2.asInstanceOf[c.Expr[Int]]}
        a.toString
      """).asInstanceOf[Expr[String]]
    }
    ```

!!! example "Scala 3 compiler plugin rewrite"

    ```scala
    def combineExpressions: Expr[String] = {
      val e1 = '{ 1 }.asInstanceOf[Expr[Int]]
      val e2 = '{ 2 }.asInstanceOf[Expr[Int]]
      
      '{
        val a = ${e1.asInstanceOf[scala.quoted.Expr[Int]]} +
          ${e2.asInstanceOf[scala.quoted.Expr[Int]]}
        a.toString
      }.asInstanceOf[Expr[String]]
    }
    ```

As we can see, if we want to weave in a quoted expression, we can only do it inside another quoted expression.

Therefore `Expr.splice` can be used **only directly inside** an `Expr.quote`, and **only** on an `Expr`.

### Working with Type Parameters

Cross Quotes handles type parameters automatically:

!!! example

    ```scala
    def genericExpr[A: Type](e: Expr[A]): Expr[String] = Expr.quote {
      Expr.splice(e).toString
    }
    ```

The `[A: Type]` context bound gets automatically converted to the appropriate syntax for each Scala version.

!!! info "How `Type[A]` works inside cross-quotes"

    When you write `Expr.quote { ... }` with a type parameter `[A: Type]`, Cross Quotes needs to make
    that type information available inside the generated code. How this works differs between Scala versions:

    - **Scala 2**: `Type[A]` is backed by `c.WeakTypeTag[A]`. Cross Quotes generates an implicit conversion
      (`convertProvidedTypesForCrossQuotes`) that transforms Hearth's `Type[A]` into the `WeakTypeTag[A]`
      required by Scala 2 quasiquotes.
    - **Scala 3**: `Type[A]` is backed by `scala.quoted.Type[A]`. Scala 3 `'{ ... }` blocks natively accept
      `given Type[A]` in scope, so no conversion is needed.

    The `[A: Type]` context bound provides type information to both platforms transparently. You write your
    code once using Hearth's `Type[A]`, and Cross Quotes ensures it compiles correctly on both Scala 2 and 3.

### Pattern Matching on Types

You can pattern match on types using the type constructor operations, or by using an `if` with an `=:=` clause:

!!! example "Pattern matching on types"

    ```scala
    val stringType = Type.of[String]
    val optionCtor = Type.Ctor1.of[Option]
    val eitherCtor = Type.Ctor2.of[Either]

    def analyzeType[In: Type]: Expr[String] = Type[In] match {
      case optionCtor(aParam) =>
        import aParam.Underlying as A
        Expr(s"Option of ${A.plainPrint}")
        
      case eitherCtor(aParam, bParam) =>
        import aParam.Underlying as A
        import bParam.Underlying as B
        Expr(s"Either of ${A.plainPrint} and ${B.plainPrint}")

      case str if str =:= stringType => Expr("String type")
        
      case _ => Expr("Unknown type")
    }
    ```

!!! warning

    Scala 3's `Type`s **do not** override `def equals` to behave the same as `=:=` on `TypeRepr` while Scala 2 `WeakTypeTag`s do.

    As a result, a pattern like ``case `stringType` =>`` would misleadingly give the expected results on Scala 2
    and virtually always fail on Scala 3. Unfortunately, we cannot fix that in Hearth.

### Nested Expressions

Nested expressions are also correctly handled by Cross Quotes:

!!! example "Nested expressions and splices"

    ```scala
    def nestedExpr: Expr[String] = {
      def intToString(i: Expr[Int]): Expr[String] = Expr.quote {
        Expr.splice(i).toString
      }

      Expr.quote {
        def localMethod(i: Int): String = Expr.splice(intToString(Expr.quote(i)))
        localMethod(42)
      }
    }
    ```

### Local Type Parameters in Splices

When a method defined inside `Expr.quote` has its own type parameters, those type parameters can be used
with `Type.of` inside `Expr.splice`. This is the key building block for generating type class instances
where methods have their own type parameters (e.g., `Functor.map[A, B]`).

!!! example "Using Type.of with local type params"

    ```scala
    def example: Expr[Data] =
      Expr.quote {
        def helper[A]: String = Expr.splice {
          hearth.fp.ignore(Type.of[A]) // Type.of[A] works for local type param A
          Expr("ok")
        }
        Data(helper[Int])
      }
    ```

!!! example "Functor skeleton with HKT + local type params"

    ```scala
    def functorSkeleton[F[_]](implicit FC: Type.Ctor1[F]): Expr[Data] = {
      hearth.fp.ignore(FC)
      Expr.quote {
        val functor: Functor[F] = new Functor[F] {
          def map[A, B](fa: F[A])(f: A => B): F[B] = {
            // Type.of[A] and Type.of[B] are available inside the splice
            val _evidence: String = Expr.splice {
              hearth.fp.ignore(Type.of[A], Type.of[B])
              Expr("ok")
            }
            null.asInstanceOf[F[B]] // placeholder
          }
        }
        // ...
      }
    }
    ```

!!! info "How local type params work across Scala versions"

    - **Scala 3**: Works natively. The staging system automatically provides `scala.quoted.Type[A]` for
      type params from enclosing `'{ ... }` blocks. No special handling needed.
    - **Scala 2**: Cross Quotes generates a workaround method with the same type param names as the originals
      and implicit `WeakTypeTag` context bounds. Free type symbols are passed as arguments, which the quasiquote
      system resolves by name to the actual type params in the generated code. All types mentioning `A` share the same
      symbol, so e.g. the type argument of `Type.of[List[A]]` is `=:=` to `Type.of[A]`.

!!! example "Higher-kinded local type params"

    A method can also have a type parameter which is a type constructor, like `G[_]` in `Traverse.traverse`. Use
    `Type.Ctor1.of[G]` (or `Type.Ctor2.of[G]` for `G[_, _]`) to pass it to a helper:

    ```scala
    Expr.quote {
      new Traverse[F] {
        def traverse[G[_]: Applicative, A, B](fa: F[A])(f: A => G[B]): G[F[B]] = {
          val applicative = implicitly[Applicative[G]]
          Expr.splice {
            traverseBody[F, G, A, B](
              FCtor,
              Type.Ctor1.of[G],
              Expr.quote(fa),
              Expr.quote(f),
              Expr.quote(applicative)
            )(Type.of[A], Type.of[B])
          }
        }
      }
    }
    ```

    On Scala 2 only type params without bounds, taking 1 or 2 type arguments, are supported this way.

!!! example "Nested `Expr.quote` inside `Expr.splice` — Functor derivation"

    Nested `Expr.quote` inside `Expr.splice` works with local type params. This enables the
    quote-splice-quote pattern needed for type class derivation:

    ```scala
    // Derive Functor[List] using nested quotes
    def deriveFunctorList: Expr[Data] =
      Expr.quote {
        val functor: Functor[List] = new Functor[List] {
          def map[A, B](fa: List[A])(f: A => B): List[B] = Expr.splice {
            val faExpr: Expr[List[A]] = Expr.quote(fa)
            val fExpr: Expr[A => B] = Expr.quote(f)
            Expr.quote {
              Expr.splice(faExpr).map(Expr.splice(fExpr))
            }
          }
        }
        Data(functor.map(List(1, 2, 3))(_.toString).mkString(", "))
      }
    ```

### Best Practice: Passing `Type.of` Directly at Call Sites

When calling helper methods inside `Expr.splice` that need `Type` values for local type params,
**pass `Type.of[A]` directly as an explicit argument** at the call site rather than binding it
to a local `implicit val` or using context bounds:

!!! example "Recommended pattern"

    ```scala
    def deriveFunctor[F[_]](implicit FCtor: Type.Ctor1[F]): Expr[Data] = {
      hearth.fp.ignore(FCtor)
      Expr.quote {
        new Functor[F] {
          def map[A, B](fa: F[A])(f: A => B): F[B] =
            Expr.splice {
              // Pass Type.of[A] and Type.of[B] directly where implicits are expected
              deriveFunctorMapBody[F, A, B](FCtor, Expr.quote(fa), Expr.quote(f))(
                Type.of[A],
                Type.of[B]
              )
            }
        }
      }
    }

    // Helper method receives types as explicit implicit parameters
    def deriveFunctorMapBody[F[_], A, B](
      fCtor: Type.Ctor1[F],
      fa: Expr[F[A]],
      f: Expr[A => B]
    )(implicit
      A: Type[A],
      B: Type[B]
    ): Expr[F[B]] = {
      // A and B are fully usable here — passed explicitly, no circular resolution
      // fCtor, fa, f are also available
      ???
    }
    ```

**Why this pattern works and alternatives don't:**

1. **`implicit val evA: Type[A] = Type.of[A]` — nothing to resolve `A` from.** Cross Quotes expands
   `Type.of[A]` by looking for an implicit `Type[A]` in scope. The val being initialized is excluded
   from that search (see [the self-referential implicit gotcha](#known-issues-and-gotchas)), and for
   a local type param `A` there is no other source of `Type[A]` at that point — so this cannot work.

2. **`val tpeA = Type.of[A]; someHelper[A](tpeA)` — works but less ergonomic.** Using a
   non-implicit `val` avoids circular resolution, but forces the helper to take `Type` as a
   regular parameter rather than an implicit, making the API less natural.

3. **`Type.of[A]` at the call site — best of both worlds.** The helper declares its type
   params with normal implicit/context-bound syntax. At the call site, `Type.of[A]` is
   evaluated in a scope where no conflicting implicit exists yet, and the result is passed
   directly to the implicit parameter. No circular resolution, no extra bindings.

!!! tip "Key points to remember"

    - **Always pass `Type.of[A]` at the call site**, in the position where the implicit
      `Type[A]` parameter is expected. Don't bind it to a local implicit first.
    - **`def` helpers with implicit `Type` params** are the natural way to structure code that
      needs local type params — the `Type.of` values flow in as explicit implicit arguments.
    - **This composes with `Type.Ctor1[F]`** — the HKT type constructor can be passed as a
      regular parameter alongside the explicit `Type.of` arguments.
    - **Works on both Scala 2 and Scala 3** — on Scala 2, the free type symbols created by
      the workaround are passed through; on Scala 3, `Type.of[A]` is natively available inside
      splice bodies.

## Generated entry points

!!! info "Since 0.4.8"

!!! note "Optional"

    `@CrossMacroBundle` and `@CrossMacro` are an optional shortcut. Hand-written bundles and adapters, as in
    [Your first Hearth-based macro](basic-utilities.md#your-first-hearth-based-macro), keep working and stay fully
    supported - and are the only way for the shapes the generators do not handle. You can mix both styles, even in one
    object. A macro library that does not use the annotations needs neither `-Ymacro-annotations` on Scala 2 nor
    anything beyond the usual `hearth-cross-quotes` plugin on Scala 3.

A cross-compiled macro needs, besides the shared logic, a macro bundle and an entry point per Scala version: a class
taking a `blackbox.Context` and a `def ... = macro ...` on Scala 2, a class taking `Quotes` and an
`inline def ... = ${ ... }` on Scala 3. `@CrossMacroBundle` and `@CrossMacro` generate both from **one shared source
file**:

```scala
@CrossMacroBundle
trait ShowMacros { this: MacroCommons =>
  def deriveShow[A: Type](config: Expr[ShowConfig]): Expr[Show[A]] = ...
}

object Shows {
  @CrossMacro
  def derived[A](implicit config: ShowConfig): Show[A] = CrossMacroBundle[ShowMacros](_.deriveShow[A](config))
}
```

 - `@CrossMacroBundle` on the trait with the shared logic generates its bundle class (on Scala 2 also the methods a
   Scala 2 macro is bound to) in the trait's companion object,
 - `@CrossMacro` on a `def` whose body is `CrossMacroBundle[Bundle](_.method(...))` turns it into a macro entry point
   calling `method` of the bundle: a `macro` def on Scala 2, an `inline def` on Scala 3.

!!! example "Generated entry points"

    ```scala
    // file: src/main/scala/example/Shows.scala - part of generated entry points example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    package example

    import hearth.*

    trait Show[A] { def show(value: A): String }

    final case class ShowConfig(separator: String)

    @CrossMacroBundle
    trait ShowMacros { this: MacroCommons =>

      def deriveShow[A: Type](config: Expr[ShowConfig]): Expr[Show[A]] = {
        val name = Expr(Type[A].shortName)
        Expr.quote {
          new Show[A] {
            def show(value: A): String = Expr.splice(name) + Expr.splice(config).separator + value.toString
          }
        }
      }

      def describe[A: Type, B: Type]: Expr[String] = Expr(Type[A].plainPrint + " and " + Type[B].plainPrint)

      def refined: Expr[Int] = Expr(42)
    }

    object Shows {

      @CrossMacro
      def derived[A](implicit config: ShowConfig): Show[A] = CrossMacroBundle[ShowMacros](_.deriveShow[A](config))

      @CrossMacro
      def describe[A, B]: String = CrossMacroBundle[ShowMacros](_.describe[A, B])

      @CrossMacro
      def refined: Any = CrossMacroBundle[ShowMacros].whitebox(_.refined)
    }
    ```

    ```scala
    // file: src/main/scala-2/example/Scala2.scala - part of generated entry points example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3 -Ymacro-annotations
    //> using dep org.scala-lang:scala-reflect:{{ scala.2_13 }}
    package example
    ```

    ```scala
    // file: src/main/scala-3/example/Scala3.scala - part of generated entry points example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    package example
    ```

    ```scala
    // file: src/test/scala/example/ShowSpec.scala - part of generated entry points example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}
    package example

    final class ShowSpec extends munit.FunSuite {

      test("generated entry points call the shared macro logic") {
        implicit val config: ShowConfig = ShowConfig(": ")
        assertEquals(Shows.derived[Int].show(1), "Int: 1")
        assertEquals(Shows.describe[Int, String], "scala.Int and java.lang.String")
        val refined: Int = Shows.refined // whitebox: the result type is refined to Int
        assertEquals(refined, 42)
      }
    }
    ```

### Writing entry points

An entry point **passes all of its parameters to the bundle method, in order and in the same parameter lists**
(implicit ones included), and type arguments of its choice. The bundle method takes:

| Entry point                         | Bundle method                                                        |
|-------------------------------------|----------------------------------------------------------------------|
| `x: X`, `x: => X` (by-name)          | `x: Expr[X]`                                                         |
| `xs: X*`                            | `xs: VarArgs[X]` (passed as `xs`, without `: _*`)                    |
| `(implicit c: C)`                   | `(c: Expr[C])` - an ordinary parameter list of `Expr`s               |
| type argument `A`                   | type parameter with a `Type[A]` (a context bound or an implicit)    |
| type argument `F[_]`, `F[_, _]`, ... | type parameter with an implicit `Type.Ctor1[F]`, `Type.Ctor2[F]`, ... |
| type argument `Alg[_[_]]`           | type parameter with an implicit `Type.CtorK1[Alg]`                   |
| result `R`                          | result `Expr[R]` (or `Expr` of a subtype of `R`)                     |

The arguments cannot be reordered, dropped or computed, because the bundle method is called with the same arguments
on both Scala versions (on Scala 2 the macro is bound to a method with the bundle method's parameter lists). When the
shared logic needs another order or a subset, add a bundle method that takes the parameters as they are and calls it.

Entry points can be defined:

 - in objects, classes and traits - e.g. a `XxxCompanionCompat` trait with an
   `@CrossMacro implicit def derived[A]: Codec[A]`, mixed into companion objects, so that it is found in implicit
   scope. The type parameters of an enclosing class can be passed to the bundle method, and so can the object the
   macro is called on - `this`, as the **first** argument (`c.prefix` on Scala 2, `'this` on Scala 3), for DSLs whose
   builders carry their configuration in type parameters:

    ```scala
    final class Builder[From, Cfg](val source: From) {
      @CrossMacro
      def withField(value: Int): Builder[From, Cfg] = CrossMacroBundle[BuilderMacros](_.withField[From, Cfg](this, value))
    }
    // the bundle method: def withField[From: Type, Cfg: Type](builder: Expr[Builder[From, Cfg]], value: Expr[Int]): ...
    ```

   The bundle method takes an `Expr` of the holder's type: `Builder[From, Cfg]` for a class or a trait (with its type
   parameters), `Holder.type` for an object - or of a supertype of it, also one coming from the trait's self-type
   (`trait NamedCompat { this: Named => ... }` can pass `this` to a bundle method taking `Expr[Named]`). `this` goes into the entry point's first parameter list, also when that
   list is implicit: `def transform(implicit tc: TypeClass): To` passes `_.transform(this, tc)` to a bundle method
   taking `(holder: Expr[Holder], tc: Expr[TypeClass])`. A bundle method may declare supertypes of what entry points pass
   (`def withFieldConst(dsl: Expr[WithRuntimeDataStore], value: Expr[Any])` called as `_.withFieldConst(this, value)`):
   it type-checks by ordinary subtyping, the trees are passed unchanged (no cast, no `upcast` ascription), and
   `expr.tpe` still gives the argument's own type. For `this` that type can be a singleton type (`b.type` when called
   on a `val b`, and on Scala 3 the type of the inlined `this` proxy); widen it with `UntypedType.typeConstructor` and
   `UntypedType.typeArguments` when you need the class. Parameter types written with the holder's own type aliases
   work too (on Scala 3 they are expanded, since the implementation is in the companion object),
 - in the file of the bundle trait, in other files and in other modules than it,
 - in an implicit class (`implicit class Ops[A](value: A)`) of an object, a class or a trait, for macros called as
   methods of a value (`value.toJson`, string interpolators): the receiver is passed **first**, then the parameters,
   e.g. `_.toJson[A](value, config)`. On Scala 2 the receiver is read from the macro's prefix with
   `Expr.macroReceiver[A]`; on Scala 3 the entry point becomes an extension
   method next to the implicit class (which keeps its other members), taking the receiver as a parameter. A receiver
   that is only syntax (`implicit class ShowDerived(companion: Show.type) { @CrossMacro def derived[A]: Show[A] = ...
   }` for `Show.derived[A]`) can be left out: `CrossMacroBundle[ShowMacros](_.deriveShow[A])`. Only the receiver can
   be left out, every other parameter has to be passed.

Options are steps of the body, so that IDEs type-check and complete them:

 - `CrossMacroBundle[B].whitebox(_.method(...))` makes a whitebox macro: bound to the bundle's `WhiteboxBundle` (taking
   a `whitebox.Context`) on Scala 2, a `transparent inline def` on Scala 3. Whitebox and blackbox entry points can be
   mixed in one object.

### What is generated

Scala 2 (macro annotations):

```scala
object ShowMacros { // the companion object, created if missing
  class Bundle(val c: blackbox.Context) extends MacroCommonsScala2 with ShowMacros {
    def deriveShow$crossMacro[A](config: c.Tree)(implicit A$crossMacroTag: c.WeakTypeTag[A]): c.Tree =
      deriveShow[A](c.Expr[ShowConfig](config)(c.WeakTypeTag[ShowConfig](config.tpe)))(A$crossMacroTag).tree
    // and deriveShow$crossMacroReceiver, for entry points in implicit classes
  }
  final class WhiteboxBundle(override val c: whitebox.Context) extends Bundle(c)
}

object Shows {
  def derived[A](implicit config: ShowConfig): Show[A] = macro ShowMacros.Bundle.deriveShow$crossMacro[A]
  // type-checks the body as an IDE sees it, so that mistakes are reported where they are written
  @unused private def derived$crossMacroCheck[A](implicit config: ShowConfig): Show[A] =
    hearth.internal.CrossMacroCheck[ShowMacros, Show[A]](CrossMacroBundle[ShowMacros])(_.deriveShow[A](config))
}
```

Scala 3 (the `hearth-cross-quotes` plugin, before the typer):

```scala
object ShowMacros {
  final class Bundle(q: Quotes) extends MacroCommonsScala3(using q), ShowMacros
}

object Shows {
  inline def derived[A](using inline config: ShowConfig): Show[A] = ${ derived$crossMacro[A]('config) }
  private def derived$crossMacro[A](config: Expr[ShowConfig])(using Type[A], Quotes): Expr[Show[A]] =
    new ShowMacros.Bundle(quotes).deriveShow[A](config) // the selection you wrote, with your positions
}
```

 - `implicit` becomes `using` (Scala 2.13 cannot parse `using` in a definition, so shared code writes `implicit`),
 - every parameter becomes `inline`, so that the macro sees the arguments as written, as a Scala 2 macro does (e.g.
   `VarArgs.toIterableOption` sees the written-out arguments, `Expr.semiEval` sees the configuration expression),
 - in a class or a trait the implementation goes to its companion object (created if missing), where it is public,
   because an inline method of a trait cannot call a private method of its companion in a macro.

The bundle classes take the access of the trait: a `private[mylib]` trait (recommended, so that the macro
implementation does not end up in your public API) gets `private[mylib]` bundle classes. The traits of the bundle
trait's self-type other than `MacroCommons` and `StdExtensions` (`this: MacroCommons & MyHelpers =>`) are mixed
into the generated bundle classes as well. Write the self-type with `&` (Scala 2.13 reads it as `with` under `-Xsource:3`): Scala 3.10 no longer parses `with` in types, which the plugin otherwise accepts up to 3.9.

The bundle method can be declared in the `@CrossMacroBundle` trait or inherited from its parents, so the shared logic
can stay in traits of its own (`@CrossMacroBundle trait ShowMacros extends ShowMacrosImpl with ShowRules { this:
MacroCommons => }`). Extend those traits: the methods of a self-type (`this: ShowMacrosImpl =>`) are not members of
the trait for its users (that is how Scala sees self-types), so the body of an entry point cannot select them.

`@nowarn` works in a `@CrossMacroBundle` trait as anywhere else. (Scala 2 narrows every position of a macro
annotation's expansion to a point, which would make an `@nowarn` there suppress nothing with `-Wmacros:after`, so
`@CrossMacroBundle` and `@CrossMacro` register the trait's `@nowarn`s with their real ranges.)

Shared source means one definition for both versions: an entry point cannot be `implicit` on one version only. On
Scala 3 an `@CrossMacro implicit def` becomes an `implicit inline def` (not an `inline given`) and all of its parameters
become `inline`. Scala 3-only sources (e.g. the Scala 3 half of a companion that has to stay a `given` for binary
compatibility or lexical scope) can also use `@CrossMacro` on a `given` (it becomes an `inline given`), on a top-level
def and on a method of an `extension` block (top-level or in an object/class/trait; the receiver is passed first, as
for implicit classes). Write a hand-written adapter only if you need a non-`inline` parameter.

### Errors and IDEs

The body of an entry point is typed through `CrossMacroBundle.Selection`, which shows the bundle's methods taking the
entry point's values instead of their `Expr`s (`Expr[A]` is seen as `A`, `VarArgs[A]` as `Seq[A]`, every `Type` is
found). So an IDE that does not expand macro annotations (Scala 2) or run compiler plugins (the Scala 3 presentation
compiler) still type-checks and completes `_.deriveShow[A](config)`: a misspelled method, a wrong argument type, an
incompatible result and an unknown option are reported there, and when the library compiles, where they are written:

```
value deriveShw is not a member of example.ShowMacros with hearth.MacroCommons with hearth.CrossMacroBundle.Selection
```

Because every `Type`/`Type.CtorN` is found in that view, an evidence that the entry point does not provide (e.g. a
`Type.Ctor1[F]` for a concrete `F` on Scala 3) is reported only by the compiler, not by IDEs. An implicit parameter
of another kind (e.g. `Ordering[A]`) is not found by the IDE either.

Mistakes in the shape of an entry point are reported as `@CrossMacro: ...` errors, with the same messages on both
Scala versions, e.g.:

```
@CrossMacro: derived has to pass all of its parameters to deriveShow, in order and in the same parameter lists: expected (config), found no arguments
```

### Version-specific bundles

A `@CrossMacroBundle` trait can also be **single-version code**: self-typed with the platform's cake
(`this: MacroCommonsScala2 =>` in `src/main/scala-2/`, `this: MacroCommonsScala3 =>` in `src/main/scala-3/`), so that
its methods can use the platform's API and types (`c.Expr`, `c.WeakTypeTag`, `scala.quoted.Expr`,
`scala.quoted.Type`, or Hearth's `Expr` and `Type`, which are the same types there). Such a trait and the entry points
calling its methods **do not cross-compile**: keep them in that version's source directory. What cross-compiles is a
shared trait self-typed with `MacroCommons`. The two combine:

```scala
// src/main/scala: shared logic, with what needs the platform's API left abstract
trait ShowMacrosImpl { this: MacroCommons =>
  protected def platformName[A: Type]: String
  def deriveShow[A: Type]: Expr[Show[A]] = ... platformName[A] ...
}
object Shows {
  @CrossMacro
  def derived[A]: Show[A] = CrossMacroBundle[ShowMacros](_.deriveShow[A]) // ShowMacros exists on both versions
}

// src/main/scala-2: a Scala 2-only bundle with the same name as the Scala 3 one
@CrossMacroBundle
private[mylib] trait ShowMacros extends ShowMacrosImpl with ScalaTwoHelpers { this: MacroCommonsScala2 =>
  override protected def platformName[A: Type]: String = c.universe.weakTypeOf[A].typeSymbol.fullName
  def scala2Only[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[String] = ... // for Scala 2-only entry points
}

// src/main/scala-3: the Scala 3 one
@CrossMacroBundle
private[mylib] trait ShowMacros extends ShowMacrosImpl with ScalaThreeHelpers { this: MacroCommonsScala3 =>
  override protected def platformName[A: Type]: String = quotes.reflect.TypeRepr.of[A].typeSymbol.fullName
}
```

 - The generated bundle classes extend the annotated trait and the traits of its self-type other than the cake, so
   your own helper traits with per-version implementations can be mixed in either way: extended by the
   version-specific bundle trait (as `ScalaTwoHelpers` above), or listed in the self-type of a shared bundle trait
   (`this: MacroCommons & PlatformHelpers =>`, with a `PlatformHelpers` of the same name in `scala-2/` and
   `scala-3/`). In the second case the shared trait sees the helpers' members as the platform declares them, so
   give them types that do not involve `Expr` or `Type` (Scala 3 sees `quoted.Expr` there, not the cake's `Expr`);
   members typed with them belong in a shared trait the version-specific bundle extends (as `platformName` above).
 - On Scala 2 the body of an entry point calling a version-specific bundle is checked on the cake itself (a misspelled
   method or a wrong argument type is reported as usual), but IDEs that do not expand macro annotations type it
   through `CrossMacroBundle.Selection`, where the platform's types do not fit, and may flag it.

### Limitations

 - **Scala 2 binds a macro to a bundle method by its name and by how it is written.** `@CrossMacroBundle` runs before
   the typer, so it recognizes `Expr[...]`, `VarArgs[...]`, `Type[A]`, `Type.Ctor1[F]`, ..., `Type.CtorK1[F]` only
   written exactly like that (not through aliases or prefixes) in the methods declared in the trait (the methods it
   inherits are read from their types, so there aliases work, but bounded type parameters do not), generates forwarders
   only for public methods, and none for overloaded methods (on Scala 3 overloads that differ in arity work). An entry
   point calling such a method gets `@CrossMacro: method of Bundle cannot be called by an entry point: <reason>`.
 - **On Scala 2 a type argument of the bundle method has to be a type parameter of the entry point (or of its
   class) or a type without type arguments** (`Int`, not `List[A]`): Scala 2 gives a macro implementation the type tag
   of the type symbol of anything else. Add a type parameter to the bundle method instead (`_.method[A]` with
   `Type[List[A]]` built inside).
 - On Scala 3 a `Type.CtorN` evidence is provided for the entry point's own higher-kinded type parameters only.
 - Not supported: context bounds on the entry point (write an implicit parameter list), type parameters with bounded
   holes (`F[_ <: X]`) or kinds other than `A`, `F[_, ...]` and `Alg[_[_]]`, bundle traits with type parameters,
   bundles with constructor parameters other than the context, entry points that read the macro application itself
   (`c.macroApplication`). Keep hand-written adapters for them.
 - A bundle trait cannot be named `Bundle` or `WhiteboxBundle`, the names of the classes generated in its companion.
 - Scala 3.9.0 crashes in the backend ("Cyclic reference involving trait CrossQuotesModule") when code creating a
   Hearth bundle is compiled against bundle classes from an earlier compilation - also with hand-written code (fixed
   for 3.9.1). That happens to entry points in another module than the bundle trait, but also in incremental builds
   of the bundle's own module, e.g. against outputs restored from the sbt 2 disk cache. On 3.9.0 keep entry points in
   the bundle's module, and clean the module if the crash appears.
 - Scala 2 compiler bugs that `-Ymacro-annotations` or the bundle shape can trigger (no Hearth code involved, so they
   happen with hand-written bundles too):
     - with `-Ymacro-annotations`, a local case class that shadows a local case class of an enclosing block resolves
       to the outer one (`case class Foo(...)` in a test inside a `group { case class Foo(...) }` of a test suite).
       Enable the flag only where bundles and entry points are defined: `Compile / scalacOptions +=
       "-Ymacro-annotations"`, not for the test sources, unless they define entry points,
     - "Internal error: unable to find the outer accessor symbol of trait ..." when a closure is passed to a method of
       a per-version trait of the self-type (`this: MacroCommons & Platform =>`) and the call needs a `Type` of an
       applied type (e.g. `Type[Option[A]]`) that the compiler materializes. Provide that `Type` explicitly before
       the call (`implicit val optionType: Type[Option[A]] = Type.of[Option[A]]`). Extending the per-version trait
       instead is not possible in shared code (its self-type is version-specific).
 - On Scala 3.9, calling an abstract method of the bundle trait that a per-version trait of the self-type implements
   without a prefix (`method(...)`) can be reported as ambiguous; `this.method(...)` works.
 - The annotations are recognized by name on Scala 3 (`@CrossMacro`, `@hearth.CrossMacro`), so do not rename them in
   an import.
 - `-Wunused:imports` on Scala 3 sees the imports of `CrossMacro` and `CrossMacroBundle` as used, except an import
   written in the body of a class or a trait with entry points (`trait Compat { import hearth.CrossMacro; ... }`):
   their implementations are generated in its companion object, out of that import's reach, so import the
   annotations at the top of the file.
 - As with any macro, changing a bundle method's body does not recompile the code that already expanded the macro in
   another module: clean the modules using the macros after changing them.

Setup:

 - Scala 2: the module that **defines** the bundle trait or the entry points needs `Compile / scalacOptions +=
   "-Ymacro-annotations"`. Modules that only **use** the macros do not. Like any Scala 2 macro module, it needs
   scala-reflect on its classpath, which Hearth only declares as `provided`: `"org.scala-lang" % "scala-reflect" %
   scalaVersion.value % Provided` in sbt, `//> using dep org.scala-lang:scala-reflect:<Scala version>` in Scala CLI. The files do not need
   `import scala.language.experimental.macros`: when neither that import nor `-language:experimental.macros` enables
   the feature, `@CrossMacro` enables it for the `macro` defs it generates.
 - Scala 3: the [`hearth-cross-quotes` compiler plugin](#installation) generates the code (in both its default and
   `typed=false` modes).

!!! note "Since 0.4.8: macros used in the compilation that defines them"

    With the `hearth-cross-quotes` plugin of 0.4.7, a file calling a macro defined in another file of the same
    compilation failed with "X is already defined" when Scala 3 compiled it again (it suspends such files until the
    macro is compiled). Since 0.4.8 such files compile as without the plugin.

!!! tip "Seeing the generated code"

    On Scala 2 add `-Xmacro-settings:hearth.crossMacro.debug` to print the generated code. On Scala 3 the cross-quotes
    logging option (`-P:hearth.cross-quotes:logging=true`, or a file/line filter) prints it as well.

## Examples

### Simple Type Analysis

!!! example

    ```scala
    // file: src/main/scala/TypeAnalysis.scala - part of Simple Type Analysis example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait TypeAnalysis { this: hearth.MacroTypedCommons =>

      def analyzeOption[A: Type]: Expr[String] = {
        val optionTest = Type.Ctor1.of[Option]
        
        Type[A] match {
          case optionTest(aParam) =>
            import aParam.Underlying as A
            Expr(s"Option[${A.plainPrint}]")
          case _ => Expr("Not an Option")
        }
      }
    }

    object Stub { def main(args: Array[String]): Unit = () }
    ```

    ```scala
    // file: src/main/scala-2/project.scala - part of Simple Type Analysis example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3
    ```

    ```scala
    // file: src/main/scala-3/project.scala - part of Simple Type Analysis example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    ```

### Generic Expression Building

!!! example

    ```scala
    // file: src/main/scala/TypeAnalysis.scala - part of Generic Expression Building example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    package example

    trait ExpressionBuilder { this: hearth.MacroTypedCommons =>

      // One flat `List(e1, e2, ...)`, not `e1 :: (e2 :: ...)`, which would nest the code once per element.
      def buildList[A: Type](elements: List[Expr[A]]): Expr[List[A]] =
        Expr.quote { List[A](Expr.splice(VarArgs.from[A](elements))*) }
    }

    object Stub { def main(args: Array[String]): Unit = () }
    ```

    ```scala
    // file: src/main/scala-2/project.scala - part of Generic Expression Building example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3
    ```

    ```scala
    // file: src/main/scala-3/project.scala - part of Generic Expression Building example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    ```

### Complex Type Matching

!!! example

    ```scala
    // file: src/main/scala/TypeAnalysis.scala - part of Complex Type Matching example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait ComplexTypeMatching { this: hearth.MacroTypedCommons =>

      def analyzeTuple[In: Type]: Expr[String] = {
        val tuple2Test = Type.Ctor2.of[Tuple2]
        val tuple3Test = Type.Ctor3.of[Tuple3]
        
        Type[In] match {
          case tuple2Test(aParam, bParam) =>
            import aParam.Underlying as A, bParam.Underlying as B
            Expr(s"Tuple2[${A.plainPrint}, ${B.plainPrint}]")
            
          case tuple3Test(aParam, bParam, cParam) =>
            import aParam.Underlying as A, bParam.Underlying as B, cParam.Underlying as C
            Expr(s"Tuple3[${A.plainPrint}, ${B.plainPrint}, ${C.plainPrint}]")
            
          case _ => Expr("Not a supported tuple")
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/project.scala - part of Complex Type Matching example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    class Example(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with ComplexTypeMatching {

      def analyzeTupleImpl[In: c.WeakTypeTag]: c.Expr[String] = analyzeTuple[In]
    }
    object Example {

      def analyzeTuple[In]: String = macro Example.analyzeTupleImpl[In]
    }
    ```

    ```scala
    // file: src/main/scala-3/project.scala - part of Complex Type Matching example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    class Example(q: Quotes) extends hearth.MacroCommonsScala3(using q), ComplexTypeMatching

    object Example {

      inline def analyzeTuple[In] = ${ analyzeTupleImpl[In] }

      def analyzeTupleImpl[In: Type](using q: Quotes): Expr[String] =
        new Example(q).analyzeTuple[In]
    }
    ```

    ```scala
    // file: src/test/scala/ExampleSpec.scala - part of Complex Type Matching example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    /** Macro implementation of [[Show]] is in [[ShowMacrosImpl]]. */
    final class ExampleSpec extends munit.FunSuite {

      test("should show type of a tuple 2 or 3") {

        assertEquals(
          Example.analyzeTuple[(Int, String)],
          "Tuple2[scala.Int, java.lang.String]"
        )
        assertEquals(
          Example.analyzeTuple[(Int, String, Double)],
          "Tuple3[scala.Int, java.lang.String, scala.Double]"
        )
        assertEquals(
          Example.analyzeTuple[(Int, String, Double, Long)],
          "Not a supported tuple"
        )
      }
    }
    ```

### Partial Application of Type Constructors

!!! example

    ```scala
    // file: src/main/scala/TypeAnalysis.scala - part of Partial Application example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait PartialApplication { this: hearth.MacroTypedCommons =>

      /** Checks if a type matches F[_, _] with the first parameter fixed to Fixed. */
      def isFixedEither[Fixed: Type, In: Type]: Expr[Boolean] = {
        // Fix the first type parameter of Either to Fixed
        val eitherFixedCtor = Type.Ctor2.of[Either].setA[Fixed]

        Type[In] match {
          case eitherFixedCtor(_) => Expr(true)
          case _                  => Expr(false)
        }
      }
    }

    object Stub { def main(args: Array[String]): Unit = () }
    ```

    ```scala
    // file: src/main/scala-2/project.scala - part of Partial Application example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    class Example(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with PartialApplication {

      def isFixedEitherImpl[Fixed: c.WeakTypeTag, In: c.WeakTypeTag]
          : c.Expr[Boolean] = isFixedEither[Fixed, In]
    }
    object Example {

      def isFixedEither[Fixed, In]: Boolean = macro Example.isFixedEitherImpl[Fixed, In]
    }
    ```

    ```scala
    // file: src/main/scala-3/project.scala - part of Partial Application example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    class Example(q: Quotes) extends hearth.MacroCommonsScala3(using q), PartialApplication

    object Example {

      inline def isFixedEither[Fixed, In]: Boolean = ${ isFixedEitherImpl[Fixed, In] }

      def isFixedEitherImpl[Fixed: Type, In: Type](using q: Quotes): Expr[Boolean] =
        new Example(q).isFixedEither[Fixed, In]
    }
    ```

    ```scala
    // file: src/test/scala/ExampleSpec.scala - part of Partial Application example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("should match Either[String, _] using partial application") {

        assertEquals(Example.isFixedEither[String, Either[String, Int]], true)
        assertEquals(Example.isFixedEither[String, Either[String, Double]], true)
        assertEquals(Example.isFixedEither[String, Either[Int, String]], false)
        assertEquals(Example.isFixedEither[String, Option[String]], false)
      }
    }
    ```

## Limitations

Since Cross-Quotes rewrites some code into the native macro representations of each Scala version, their limitations are a direct result of those representations.

 1. **Scala 2's `WeakTypeTag` implicit resolution**

    When constructing a new value with `c.weakTypeTag[SomeType]`, Scala 2 ignores:

    ```scala
    type X
    implicit val X: WeakTypeTag[X] = ...

    object someType {
      type Y = ...
      implicit val Y: WeakTypeTag[Y] = ...
    }
    import someType.Y
    ```

    As a result, if you need `Type[Either[X, Y]]`, it generates `WeakTypeTag[Either[X, Y]]` for local, abstract types,
    not the types represented by the implicits!

    However, it does not ignore type parameters and their implicits:

    ```scala
    def someMethod[A: WeakTypeTag] =
      weakTypeTag[Option[A]]

    def anotherMethod[B](implicit val B: WeakTypeTag[B]) =
      weakTypeTag[Either[String, B]]
    ```

    So Cross-Quotes tries to detect such situations and rewrites `Type.of[...]` to use that workaround under the hood.
    But it's a **best-effort approach**; passing `Type[A]` as a type bound is much more bulletproof.

 2. **Scala 2's `WeakTypeTag` lacks kind support**

    Scala 3's `Type[A]` uses the new `A <: AnyKind` type bound, so it can contain `String` (proper type), `List[_]`, `Either[_, _]`.

    Scala 2's `WeakTypeTag[A]` has to store a proper type `A`, because there is no `AnyKind` in Scala 2. So obtaining a type constructor requires manual intervention.

    That forced us to create `Type.CtorN` to have a structure allowing us to `apply` and `unapply` `Type`s. They have to be maintained manually,
    so we only support `Type.Ctor1` to `Type.Ctor22`, each accepting only proper types as type parameters.

    A type alias or a type lambda can be used as the constructor, on both Scala 2 and Scala 3: an alias such as
    `type Swap[A, B] = Either[B, A]`, a [kind-projector](https://github.com/typelevel/kind-projector) lambda
    (`Either[String, *]`, `Lambda[(a, b) => Map[b, a]]`) or a Scala 3 type lambda (`[a, b] =>> Map[b, a]`), written in
    `Type.CtorN.of[...]` or passed for a macro's own type parameter. `apply` and `unapply` use the alias's own parameter
    order: `Type.Ctor2.of[Swap].unapply(Type.of[Either[String, Int]])` gives `(Int, String)`. A constructor that uses a
    parameter twice (`[a] =>> (a, a)`) matches only types whose positions agree, and one that ignores a parameter
    (`type Const[A] = Int`) never matches, because the ignored argument cannot be recovered. Applying such a
    constructor inside `Expr.quote` (`F[Int]` in the quoted code) works as well. The same holds for `Type.CtorK1`
    (since 0.4.8): `Type.CtorK1.of[HigherKindedFixedExtra]` of `type HigherKindedFixedExtra[F[_]] = Alg[F, String]`
    matches `Alg[List, String]` (giving `List`) and does not match `Alg[List, Int]`.

    The lambda syntax differs between Scala 2 and Scala 3 (and between kind-projector settings), so in code shared by
    both prefer a named alias, or the full type constructor with some of its arguments fixed:

    ```scala
    // Assuming given Type[String]
    Type.Ctor2.of[Either].setA[String] // =:= Type.Ctor1[Either[String, *]]
    // Assuming given Type[Int]
    Type.Ctor2.of[Either].setB[Int] // =:= Type.Ctor1[Either[*, Int]]
    ```

    Names `setA`, `setB`, `setC` etc assumes convention where type parameters of each type constructor are named: `A`, `B`, `C`, ...

    Since:

     - we are fixing 1 type parameter at a time
     - fixing the type paramter returns a type constructor if arity 1 smaller
     - type parameters would be reindexed

    to apply multiple type parameters we recommend applying them from the back - this way their names (positions) will stay unchanged
    over the whole proces of partial application (e.g. use `ctor.setP[P].setM[M].setA[A]` but not `ctor.setA[A].setM[M].setP[P]`).

 3. **Scala 2's `Expr`s**

    Quasiquotes do not resolve implicit `WeakTypeTag`s out of the box. You have to interpolate them yourself:

    ```scala
    q"""$expr.asInstanceOf[${weakTypeTag[A]}]"""
    ```

    And all of the types defined in the interpolated `String` should be fully qualified type names. Even if some type is imported,
    the macro would only see the types that are available in the scope during the expansion.

    For that reason the Scala 2 implementation relies on custom tree printers ([hearth#66](https://github.com/kubuszok/hearth/issues/66)).
    It takes a well-typed `Expr`, prints it as something preserving all these (imported/global) types, and injects `weakTypeTag`s where necessary.

    Since it's quite a complex process, there might still be issues with it, so **we recommend keeping quoted expressions as simple as possible**.

 4. **Scala 3's `Type.of[A]` implicit resolution**

    Scala 3's `Type.of[A]` and `'{ ... }: Expr[A]` do not have the same WeakTypeTag resolution issues as Scala 2.

    However, native quotes require that each such implicit is a `scala.quoted.Type`. Since 0.4.8 the plugin finds
    Hearth's `Type[A]` for each abstract type used in a quote with a regular implicit search, so any implicit that
    summoning `Type[A]` would find works (see [How the Scala 3 plugin rewrites Cross Quotes](#how-the-scala-3-plugin-rewrites-cross-quotes)).

    With the old rewriting (`-P:hearth.cross-quotes:typed=false`) Cross-Quotes uses a best-effort approach to detect
    such implicits and create local `given`s to store resolved values. There, just like on Scala 2, **it's more
    reliable to use a `def` with type bounds**, where implicits are resolved before being passed into it, and the
    `Type.of` inside just picks the resolved values.

 5. **Scala 3's compiler-plugin tree-rewriting**

    Since 0.4.8 `Type.of`, `Expr.quote` and `Expr.splice` are rewritten after type checking, and only when they are
    Hearth's methods. A few constructs behave differently than in native quotes - see
    [Known differences](#known-differences).

    With the old rewriting (`-P:hearth.cross-quotes:typed=false`) they are rewritten before the trees are typed, so
    the plugin cannot rely on resolved symbols or make sure that tree rewriting happens only for targeted methods: it
    has to assume that types like `Type[A]`, `Expr[A]`, `CrossQuotes`, ... are present and represent the types
    defined in `MacroCommons`/`MacroTypedCommons`. **Using it with code that, e.g., uses `scala.quoted.Type.of`
    directly is undefined behavior (and the compiler will probably crash)**.

While all of these are inconvenient, they can usually be worked around. The issues they cause typically occur when we are compiling the macro code, not when the user expands it, so they shouldn't be a problem for end users.

 6. **Local type params inside `Expr.splice` inside `Expr.quote`**

    When a method inside `Expr.quote` defines its own type parameters (e.g., `def map[A, B](...)`),
    `Type.of[A]` and `Type.of[B]` can be used inside `Expr.splice` to access those type params at
    macro-expansion time.

    **What works:**

    - `Type.of[A]`, `Type.of[B]` for local type params inside splices
    - `Type.Ctor1.of[G]`, `Type.Ctor2.of[G]` for higher-kinded local type params (since 0.4.7 on Scala 2)
    - Multiple local type params simultaneously
    - Combining HKT (`Type.Ctor1[F]`) with local type params in the same splice
    - Nested `Expr.quote` inside `Expr.splice` with local type params (including multi-level
      quote-splice-quote-splice-quote composition)
    - Type class derivation patterns (e.g., deriving `Functor[List]` with nested quotes)
    - Using `Type.Ctor1[F]` from an outer enclosing method inside a splice whose nearest method
      is different (e.g. `map[A, B]`) — the outer method's implicits are found automatically

### Known Issues and Gotchas

!!! warning "Self-referential implicit `Type` / `Type.CtorN` initialization"

    Both `weakTypeTag[A]` (Scala 2) and `scala.quoted.Type.of[A]` (Scala 3) pick up an implicit if it is in scope —
    including the very `implicit val` being defined. Since the fix for
    [#285](https://github.com/kubuszok/hearth/issues/285), Cross Quotes excludes the definition currently
    being initialized from that implicit search, so for **statically-known types** the natural pattern just works:

    ```scala
    // OK — the value being defined is excluded from the search,
    // the Type is materialized directly from the literal type argument:
    implicit val ConfigT: Type[Configuration] = Type.of[Configuration]
    implicit val FC: Type.Ctor1[Option] = Type.Ctor1.of[Option]
    ```

    The exclusion cannot help when the type argument is an **abstract type** whose only `Type` instance would be
    the val itself — there is genuinely nothing to materialize it from:

    ```scala
    // BAD — A is abstract and its only Type[A] would be the val being defined:
    def body[A] = {
      implicit val evA: Type[A] = Type.of[A] // error: no Type[A] available
      ...
    }

    // GOOD — get Type[A] from a context bound or an implicit parameter instead:
    def body[A: Type] = ...
    ```

    For local type params inside `Expr.splice`, prefer non-implicit vals passed explicitly:

    ```scala
    Expr.splice {
      val tpeA = Type.of[A]
      val tpeB = Type.of[B]
      someHelper[A, B](tpeA, tpeB)
    }
    ```

!!! warning "Free types from local type params do not cross quasiquote boundaries (Scala 2)"

    On Scala 2, when `Expr.splice` inside `Expr.quote` uses local type params (e.g. `A`, `B` from
    `def map[A, B]` inside the quote body), these are resolved via free type symbols in the quasiquote.
    Free types are resolved **only within the quasiquote where they were created** — they do not propagate
    into separately-expanded quasiquotes.

    This means that if a helper method's `Expr.quote` expands into its own quasiquote, and that quasiquote
    references local type params that come from the outer workaround, those free types will fail to resolve:

    ```scala
    // BAD on Scala 2 — "free type variable A" error:
    // mapBody's Expr.quote expands into a separate quasiquote
    def mapBody[A: Type, B: Type](
      fa: Expr[List[A]], f: Expr[A => B]
    ): Expr[List[B]] =
      Expr.quote { Expr.splice(fa).map(Expr.splice(f)) }

    Expr.quote {
      def map[A, B](fa: List[A])(f: A => B): List[B] = Expr.splice {
        // A, B here are free types from the workaround —
        // they won't resolve inside mapBody's separate quasiquote
        mapBody[A, B](Expr.quote(fa), Expr.quote(f))
      }
    }
    ```

    **Workaround:** Keep `Expr.quote` calls that reference local type params inline in the splice body.
    Helper methods can do any non-quoting work (build strings, call `Expr(...)`, apply `Type.Ctor1`, etc.)
    — only the `Expr.quote` itself needs to stay inline:

    ```scala
    // GOOD — all Expr.quote calls are inline in the splice body:
    Expr.quote {
      def map[A, B](fa: List[A])(f: A => B): List[B] = Expr.splice {
        val faExpr: Expr[List[A]] = Expr.quote(fa)
        val fExpr: Expr[A => B] = Expr.quote(f)
        Expr.quote {
          Expr.splice(faExpr).map(Expr.splice(fExpr))
        }
      }
    }
    ```

    This limitation does not affect Scala 3, where the staging system handles type params natively across
    quote boundaries.

!!! warning "`val` vs `def` for `Expr` values — Quotes scope capture (Scala 3)"

    On Scala 3, every `Expr` is tied to the `Quotes` instance that created it. The cross-quotes plugin
    injects `given scala.quoted.Quotes = CrossQuotes.ctx` as a **val** (evaluated once), and
    `CrossQuotes.nestedCtx` dynamically updates the current context when entering splice bodies.

    If you store an `Expr` produced by a Hearth utility (`LambdaBuilder.build`, `ValDefBuilder.build`,
    etc.) in a **`val`**, the `Expr` is bound to the `Quotes` scope active at that point. When that
    `Expr` is later spliced inside `Expr.quote` — which enters a nested `Quotes` — the staging system
    detects a scope mismatch.

    **Use `def` instead of `val`** to re-evaluate the builder each time, picking up the current
    dynamic `Quotes` context:

    ```scala
    // BAD — lambda is captured at the outer Quotes scope:
    val lambda = LambdaBuilder.of1[A, B].map(...).build
    Expr.quote { Expr.splice(list).map(Expr.splice(lambda)) }
    // Fails: wrong staging level

    // GOOD — lambda is re-evaluated at the correct scope:
    def lambda = LambdaBuilder.of1[A, B].map(...).build
    Expr.quote { Expr.splice(list).map(Expr.splice(lambda)) }
    // Works: build runs with the nested Quotes context
    ```

    This is especially subtle when combined with `MIO`: `MIO` is naturally lazy and non-memoizing, so
    wrapping `Expr`-producing code in `MIO` works correctly. But extracting the result into a `val`
    (e.g. `val lambda = mio.runSync`) re-introduces the scope capture problem.

    This issue does not affect Scala 2, where `Expr` values are untyped trees without scope tracking.

!!! note "Very deeply nested expressions"

    Very deeply nested quote-splice-quote chains might hit Scala 2 scalac parser/typer limits due to
    the code-printing-and-reparsing pipeline (each nesting level adds quasiquote depth). This is a
    theoretical rather than observed limit, but if you encounter issues, try simplifying the nesting
    structure.

!!! warning "Do not build collections by folding expressions with `::`, `+:` or `:+`"

    Code generated by `exprs.foldRight(Expr.quote(List.empty[A]))((e, acc) => Expr.quote(Expr.splice(e) :: Expr.splice(acc)))`
    is nested a few levels deeper with every element, because `x :: rest` is desugared to
    `{ val elem = x; rest.::(elem) }`. With about 100 elements (e.g. one per field of a wide case class) Scala 3.10 fails
    with `Recursion limit exceeded` or `RecursionOverflow`, and other versions overflow the compiler's stack a bit later.
    Raising `-Xmax-fuel` or `-Xss` is not a fix: every user of the macro would have to do it.

    Pass all the elements to one call with [`VarArgs`](basic-utilities.md#varargs) instead - the code is equally deep for
    any number of elements:

    ```scala
    Expr.quote { List[A](Expr.splice(VarArgs.from[A](exprs))*) }
    ```

!!! note "Right-associative operators (`::`) with many elements on Scala 2"

    When `Expr.quote` contains a right-associative operator like `::` with complex sub-expressions,
    Scala 2 desugars each `a :: b` into `{ val rassoc$N = a; b.::(rassoc$N) }`. Each nested `::` adds
    another level of this pattern. The synthetic `rassoc$N` vals have unique names (e.g. `rassoc$1`,
    `rassoc$2`), and these suffixes **must be preserved** in the printed code. If they are stripped
    (e.g. by an overly aggressive post-processing regex), all vals collide as `rassoc`, and the Scala
    parser emits `not found: value rassoc$1` at deep nesting depths.

    This was fixed in Hearth 0.3.1 — the `removeMacroSuffix` function was narrowed to only strip
    Hearth's own `$macro$N` suffixes, leaving compiler-generated `$N` suffixes intact.

!!! note "Warnings of the expanded code and `-Wunused:nowarn` (Scala 2)"

    The code that a Scala 2 cross-quote expands to can trigger warnings in your macro's source (e.g. `-Wunused:params`
    on a method it generates, `-Xlint:implicit-recursion` on `implicit val T: Type[T] = Type.of[T]`), so Hearth
    suppresses every warning in the range of each `Expr.quote`/`Type.of`/`Expr.splice` call - also of the code you
    wrote inside it. Up to 0.4.7 it did so with an `@nowarn` annotation, which `-Wunused:nowarn` (enabled e.g. by
    sbt-tpolecat) reported as "@nowarn annotation does not suppress any warnings" in almost every quote. Since 0.4.8
    the suppression is registered the way the compiler registers it for `@deprecated` definitions, which
    `-Wunused:nowarn` does not report, so the `-Wconf:msg=@nowarn annotation does not suppress:s` workaround can be
    removed.

    Up to 0.4.7, under `-Wunused:implicits` (or `params`) with `-Wmacros:after`, a quote in a method with a `Type` that
    the quote does not use (`def optionOf[A: Type, B: Type](a: Expr[A]) = Expr.quote(Option(Expr.splice(a)))`) was
    reported as "evidence parameter ... in method workaround_N is never used", without a position, so no suppression
    covered it. Since 0.4.8 the generated method takes only the `Type`s that the quote uses, so the
    `-Wconf:msg=.* in method workaround_[0-9]+ is never used:s` workaround can be removed.

## Debugging

You can enable logging to see how Cross Quotes transforms your code:

!!! example "Enabling cross-quotes logging in sbt"

    ```scala
    scalacOptions ++= CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((3, _)) => Seq(
        // set to true OR file1.scala|file2.scala|... (not commas: the compiler splits settings on commas)
        // to debug cross-quotes generation on Scala 3
        "-P:hearth.cross-quotes:logging=false"
      )
      case Some((2, 13)) => Seq(
        // set to true OR file1.scala|file2.scala|... (not commas: the compiler splits settings on commas)
        // to debug cross-quotes generation on Scala 2
        "-Xmacro-settings:hearth.cross-quotes.logging=false"
      )
    }
    ```

!!! example "Enabling cross-quotes logging in Scala CLI"

    ```scala
    //> using target.scala {{ scala.2_13 }}
    // set to true OR file1.scala|file2.scala|... (not commas: the compiler splits settings on commas)
    // to debug cross-quotes generation on Scala 2
    //> using options "-Xmacro-settings:hearth.cross-quotes.logging=false"
    ```

    ```scala
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    // set to true OR file1.scala|file2.scala|... (not commas: the compiler splits settings on commas)
    // to debug cross-quotes generation on Scala 3
    //> using options "-P:hearth.cross-quotes:logging=false"
    ```

This will show you the transformation from Cross Quotes syntax to the native Scala 2/3 syntax.

## How the Scala 3 plugin rewrites Cross Quotes

!!! info "Changed in 0.4.8: the Scala 3 plugin rewrites Cross Quotes after type checking"

    If one of your macros stops compiling after upgrading to 0.4.8, you can switch back to the old behavior with
    [`-P:hearth.cross-quotes:typed=false`](#switching-back-to-the-old-rewriting) - and please
    [report an issue](https://github.com/kubuszok/hearth/issues), so that we can fix it.

### What changed

Up to 0.4.7 the Scala 3 plugin rewrote `Expr.quote`, `Expr.splice`, `Type.of` and `Type.CtorN.of` **before type
checking**, looking only at the syntax:

- it rewrote everything that *looked like* them, e.g. your own `object Expr { def quote ... }`, or an `Expr.quote(4)`
  that has nothing to do with macros,
- it had to guess where the `Type[A]` values needed by a quote came from: context bounds, `implicit` parameters,
  implicit vals in enclosing blocks and classes, imports of a fixed list of names (`Underlying`, `Returned`, ...).

Since 0.4.8 it rewrites them **after type checking, by symbol**:

- only the calls of Hearth's own `Expr.quote`, `Expr.splice`, `Type.of`, `Type.CtorN.of` (also `Bounded.of` and
  `UpperBounded.of`) and `Type.CtorK1.of` are rewritten - code that only looks like them is compiled as written,
- the `Type[A]` (`Type.CtorN[F]`, `Type.CtorK1[F]`) values that a quote needs for its abstract types and type
  parameters are found with a regular implicit search, so every implicit that `Type[A]` would summon at that place
  works: context bounds, `implicit`/`using` parameters of methods and classes, local implicits, and imported implicits
  under any name (`import e.Underlying as U`). For a type constructor of another kind, any implicit in scope whose
  type extends [`Type.Ctor`](#typector-what-makes-a-value-a-type-constructor-evidence) with that constructor as the
  last type argument is used.

The generated code is the same kind of code as before, so nothing changes for the users of your macros, and nothing
changes on Scala 2.

### What you may notice

- Code that only looked like Cross Quotes is no longer rewritten. A local `object Expr { def quote ... }` (or
  `Type.of`) inside a class extending `MacroCommons` now means what it says.
- The `Type[A]` that a quote uses is the one that summoning `Type[A]` would find at that place, chosen by the usual
  Scala rules. If there is none (or two are ambiguous), the compiler reports
  `Reference to A within quotes requires a given scala.quoted.Type[A]` at the place that uses `A`.
- Local implicit `Type` values that a quote does not need (e.g. `implicit val IntType: Type[Int] = Type.of[Int]` kept
  for Scala 2) are still counted as used, so `-Wunused` does not start reporting them.

### Known differences

- **`-Wnonunit-statement` and `Expr.splice` as a statement.** An `Expr.splice(expr)` of a non-`Unit` type, used as a
  statement inside `Expr.quote`, is reported as "unused value of type A": the lint runs while the code is still a call
  of `Expr.splice`. Assign it to make it explicit that the value is discarded:

    ```scala
    Expr.quote {
      val _ = Expr.splice(sideEffect) // instead of: Expr.splice(sideEffect)
      Expr.splice(result)
    }
    ```

- **`transparent inline` calls inside `Expr.quote`** are expanded when the macro is compiled, not when the quote is
  spliced. Calls of non-transparent `inline` methods are not affected. (Code shared with Scala 2 cannot use
  `transparent inline` anyway.)
- **Implicit `Type`s of abstract types that refer to each other**, defined as members of a class (e.g.
  `implicit lazy val A: Type[A] = ...` that needs an implicit `Type[B]` and vice versa), are not guarded against the
  deadlock of their lazy initialization, which the old rewriting guarded against. Context bounds and implicit
  parameters are not affected.

### Switching back to the old rewriting

The old rewriting is still available with the `typed=false` option of the plugin (Scala 3 only, Scala 2 does not
use the plugin):

!!! example "[sbt](https://www.scala-sbt.org/)"

    ```scala
    scalacOptions ++= CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((3, _)) => Seq("-P:hearth.cross-quotes:typed=false")
      case _            => Seq()
    }
    ```

!!! example "[Mill](https://mill-build.org/)"

    ```scala
    // in the Scala 3 module that has hearth-cross-quotes in its scalacPluginIvyDeps/scalacPluginMvnDeps
    override def scalacOptions = super.scalacOptions() ++ Seq("-P:hearth.cross-quotes:typed=false")
    ```

!!! example "[Scala CLI](https://scala-cli.virtuslab.org/)"

    ```scala
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    //> using options "-P:hearth.cross-quotes:typed=false"
    ```

It is meant as a temporary way out: if you need it, please [report an issue](https://github.com/kubuszok/hearth/issues)
with the code that does not compile, so that the default rewriting can be fixed before the old one is removed.
