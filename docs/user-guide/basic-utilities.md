# Basic Utilities

The Hearth API abstracts away from any particular macro system. It works with abstract types
backed by abstract methods that we later implement for a particular macro system.

## Installation

[![Hearth JVM versions](https://index.scala-lang.org/kubuszok/hearth/hearth/latest-by-scala-version.svg?platform=jvm)](https://central.sonatype.com/search?q=hearth&namespace=com.kubuszok&name=hearth_3) <br>
[![Hearth Scala.js 1.x versions](https://index.scala-lang.org/kubuszok/hearth/hearth/latest-by-scala-version.svg?platform=sjs1)](https://central.sonatype.com/search?q=hearth&namespace=com.kubuszok&name=hearth_sjs1_3) <br>
[![Hearth Scala Native 0.5 versions](https://index.scala-lang.org/kubuszok/hearth/hearth/latest-by-scala-version.svg?platform=native0.5)](https://central.sonatype.com/search?q=hearth&namespace=com.kubuszok&name=hearth_native0.5_3) <br>

!!! example "[sbt](https://www.scala-sbt.org/)"

    JVM only:

    ```scala
    libraryDependencies += "com.kubuszok" %% "hearth" % "{{ hearth_version() }}"
    ```

    JVM/Scala.js/Scala Native via [sbt-crossproject](https://github.com/portable-scala/sbt-crossproject) or [sbt-projectmatrix](https://github.com/sbt/sbt-projectmatrix)/sbt 2:

    ```scala
    libraryDependencies += "com.kubuszok" %%% "hearth" % "{{ hearth_version() }}"
    ```

!!! example "[Scala CLI](https://scala-cli.virtuslab.org/)"

    JVM only:
    
    ```scala
    //> using dep "com.kubuszok::hearth:{{ hearth_version() }}"
    ```

    JVM/Scala.js/Scala Native:
    
    ```scala
    //> using dep "com.kubuszok::hearth::{{ hearth_version() }}"
    ```

!!! note "Scala 2.13: `scala-compiler` is no longer transitive"

    In Hearth versions after 0.4.6, `scala-compiler` is a `provided` dependency on Scala 2.13 (see the
    [FAQ](faq.md#which-parts-of-hearth-end-up-in-my-application-at-runtime-can-i-remove-the-rest-from-a-fat-jar)), so it is
    not pulled in transitively anymore. sbt puts the compiler on the compile classpath by itself, but with Maven, Gradle
    or Scala CLI you have to declare it in the module that implements your macros:

    ```scala
    // Maven / Gradle, Scala 2.13:
    // "org.scala-lang" % "scala-compiler" % "<scala-version>" % "provided"
    // Scala CLI, Scala 2.13:
    //> using dep org.scala-lang:scala-compiler:2.13.16
    ```

!!! note "Scala.js and Scala Native versions"

    Hearth's Scala.js artifacts are built with Scala.js **1.23.0** (use sbt-scalajs 1.23.0+) and its Scala Native
    artifacts need sbt-scala-native **0.5.14+** (the versions they are built with, see the [FAQ](faq.md#what-are-the-requirements-to-use-this-library)).

!!! warning

    If you want to cross-compile, you most likely also want to [add cross-quotes compiler plugin for Scala 3](cross-quotes.md#installation).

    It is not needed if you want to use Hearth directly with Scala-2-macros-only or with Scala-3-macros-only.

!!! tip "Examples in this documentation"

    Most examples in this documentation are intended to be runnable.

    That's why most file names follow the conventions from [sbt](https://www.scala-sbt.org/) + [projectmatrix](https://github.com/sbt/sbt-projectmatrix)
    (or sbt 2.0).

    However, all runnable examples are tested using [Scala CLI](https://scala-cli.virtuslab.org/) and contain the directives needed to make it happy.

!!! tip "Using a coding agent?"

    Install the `hearth` agent skills, so that the agent knows Hearth's API and pitfalls. In Claude Code:

    ```
    /plugin marketplace add kubuszok/agent-skills
    /plugin install hearth@kubuszok
    ```

    For Codex, Cursor, GitHub Copilot, OpenCode, Gemini CLI and others, see the
    [agent-skills README](https://github.com/kubuszok/agent-skills#installation).

## Your first Hearth-based macro

Once you add Hearth to your project, you can start writing Hearth-powered macros.

You can either:

 - write cross-compilable macros (we suggest also using [cross-quotes](cross-quotes.md) in that case)
 - write Scala-2-only or Scala-3-only macros

Here is how you can write a cross-compilable macro.

!!! example "Cross-compilable API"

    If you want to write cross-compilable macros, you'll work with types and methods such as:

    ```scala
    // file: src/main/scala/example/SharedMacroLogic.scala - part of shared macro logic example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    package example
    
    import hearth.MacroCommons

    // Shared part
    trait SharedMacroLogic { this: MacroCommons =>

      // Type[A] - represents information about a type A, where we know what A is:
      //           it's either some known type like `java.lang.String`, or a type parameter,
      //           or that type we know exists, that we named as `A` (about that later)

      // Expr[A] - represents an expression of type A

      // These and other types become available to us in traits that extend from MacroCommons

      def yourMacro[A: Type](expr: Expr[A]): Expr[String] = Expr {
        s"${expr.plainPrint} : ${Type[A].plainPrint}"
      }
    }
    ```

    Then we pair `MacroCommons` with adapters we write for Scala 2 and Scala 3.

    ```scala
    // file: src/main/scala-2/example/YourMacro.scala - part of shared macro logic example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3
    package example
    
    import hearth.MacroCommonsScala2

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    // Scala 2 adapter
    class YourMacro(val c: blackbox.Context) extends MacroCommonsScala2 with SharedMacroLogic {

      // Type[A] = c.WeakTypeTag[A]

      // Expr[A] = c.Expr[A]

      // Unfortunately,
      // while compiler is clever enough to see that the types are the same when we apply them...
      def yourMacroImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] = yourMacro(expr)
    }

    object Example {
      // ... it is not smart enough to see it if we want to call YourMacro.yourMacro directly.
      def callingMacro[A](expr: A): String = macro YourMacro.yourMacroImpl[A]
    }
    ```

    ```scala
    // file: src/main/scala-3/example/YourMacro.scala - part of shared macro logic example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    package example
    
    import hearth.MacroCommonsScala3

    import scala.quoted.*

    // Scala 3 adapter
    class YourMacro(q: Quotes) extends MacroCommonsScala3(using q), SharedMacroLogic

    object YourMacro {

      // Scala 3 requires all macros to be defined in objects or other stable locations.
      // Since we define things in a mixin, we need to write an adapter that instantiates it
      // inside a method.
      def yourMacro[A: Type](expr: Expr[A])(using q: Quotes): Expr[String] =
        new YourMacro(q).yourMacro(expr)
    }

    object Example {
      inline def callingMacro[A](inline expr: A): String = ${ YourMacro.yourMacro('expr) }
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of shared macro logic example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}
    package example

    final class ExampleSpec extends munit.FunSuite {

      test("Example.callingMacro runs our cross-compilable macro") {
        assertEquals(Example.callingMacro("value"), "\"value\" : java.lang.String")
      }
    }
    ```

These examples show how to write Scala-specific macros with Hearth.

!!! example "Scala 2 API"

    If you want to write Scala 2-only macros, you can simplify the code: use `MacroCommonsScala2` directly,
    use `c.WeakTypeTag` and `c.Expr` directly, etc., while still using extension methods and utilities from Hearth:

    ```scala
    // file: src/main/scala/example/Example.scala - part of Scala-2-only macro example
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    package example

    import hearth.MacroCommonsScala2

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    class YourMacro(val c: blackbox.Context) extends hearth.MacroCommonsScala2 {

      // Type[A] = c.WeakTypeTag[A]

      // Expr[A] = c.Expr[A]

      def yourMacro[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] = Expr {
        s"${expr.plainPrint} : ${Type[A].plainPrint}"
      }
    }

    object Example {
      def callingMacro[A](expr: A): String = macro YourMacro.yourMacro[A]
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of Scala-2-only macro example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}
    package example

    final class ExampleSpec extends munit.FunSuite {

      test("Example.callingMacro runs our Scala-2-only macro") {
        assertEquals(Example.callingMacro("value"), "\"value\" : java.lang.String")
      }
    }
    ```

!!! example "Scala 3 API"

    If you want to write Scala 3-only macros, you can simplify the code: use `MacroCommonsScala3` directly,
    use `quoted.Type` and `quoted.Expr` directly, etc., while still using extension methods and utilities from Hearth:

    !!! warning "Quotes context management"

        When using native Scala 3 `'{ ... }` / `${ ... }` syntax with Hearth builders (e.g. `LambdaBuilder`,
        `ValDefBuilder`), you must use [`passQuotes` and `withQuotes`](#passquotes-and-withquotes-scala-3-only) to keep
        the `Quotes` context in sync. This is **not** needed when using [Cross Quotes](cross-quotes.md)
        (`Expr.quote` / `Expr.splice`), which handle it automatically.

    ```scala
    // file: src/main/scala/example/Example.scala - part of Scala-3-only macro example
    //> using scala {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    package example

    import hearth.MacroCommonsScala3

    import scala.quoted.*

    class YourMacro(q: Quotes) extends hearth.MacroCommonsScala3(using q) {

      // Type[A] = scala.quoted.Type[A]

      // Expr[A] = scala.quoted.Expr[A]

      def yourMacro[A: Type](expr: Expr[A]): Expr[String] = Expr {
        s"${expr.plainPrint} : ${Type[A].plainPrint}"
      }
    }
    object YourMacro {

      // Scala 3 requires all macros to be defined in objects or other stable locations.
      // Since we define things in a mixin, we need to write an adapter that instantiates it
      // inside a method.
      def yourMacro[A: Type](expr: Expr[A])(using q: Quotes): Expr[String] =
        new YourMacro(q).yourMacro(expr)
    }

    object Example {
      inline def callingMacro[A](inline expr: A): String = ${ YourMacro.yourMacro('expr) }
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of Scala-3-only macro example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}
    package example

    final class ExampleSpec extends munit.FunSuite {

      test("Example.callingMacro runs our Scala-3-only macro") {
        assertEquals(Example.callingMacro("value"), "\"value\" : java.lang.String")
      }
    }
    ```

!!! tip "Platform-specific code in shared logic"

    Shared code (e.g. a macro extension) that only has a `MacroCommons` can still use the platform's API when it runs on
    that platform: `MacroCommonsScala2`, `MacroTypedCommonsScala2`, `MacroUntypedCommonsScala2` and their Scala 3
    counterparts have an extractor that matches the implementation of their platform:

    ```scala
    commons match {
      case MacroCommonsScala3(platformCommons) => // platformCommons.quotes is available here
      case _                                   => // not on Scala 3
    }
    ```

    The Scala 2 extractors exist only in the Scala 2 build and the Scala 3 ones only in the Scala 3 build, so the
    match belongs in a platform-specific source directory.

    The optional Standard Extensions mixin has the same kind of extractor (since 0.4.6), in shared code: `StdExtensions`
    matches a cake that has `std.StdExtensions` mixed in, keeping what was already known about it, so it nests with the
    platform extractors:

    ```scala
    (commons: MacroCommons) match {
      case MacroCommonsScala3(StdExtensions(std)) => // std: MacroCommons & MacroCommonsScala3 & StdExtensions
      case StdExtensions(std)                      => // std: MacroCommons & StdExtensions, on either platform
      case _                                       => // this cake has no Standard Extensions
    }
    ```

    It is useful when code receives a `MacroCommons` from a cake it does not control - e.g. a `MacroExtension` of a
    library whose cake may or may not mix in `StdExtensions`. A cake that extends `StdExtensions` itself (as
    `MacroCommonsScala2`/`MacroCommonsScala3` do) does not need it.

    The bound value is a different path than the cake you matched on, even though it is the same object: `std.Type[A]`
    and `this.Type[A]` are different types to the compiler. So work through `std` after the match (`std.Type.of[A]`,
    `std.IsOption.unapply(...)` on `std`'s own `Type`s). Code that has to mix the enclosing cake's own `Type`/`Expr`
    values with the Standard Extensions is better served by a `MacroCommons & StdExtensions` self-type (or would need a
    cast).

### Generated adapters

!!! info "Since 0.4.8"

!!! note "Optional"

    `@MacroAdapters` is an optional shortcut. Hand-written adapters, as in the examples above, keep working and stay
    the documented, fully supported way to wire macros - and the only way for the shapes the generator does not handle.
    Nothing in Hearth requires the annotation: a macro library that does not use it needs neither `-Ymacro-annotations`
    on Scala 2 nor anything beyond the usual `hearth-cross-quotes` plugin on Scala 3. You can also mix both styles,
    even in one object.

The forwarding glue in the examples above (`yourMacroImpl` on Scala 2, `object YourMacro { def yourMacro(using Quotes) }`
on Scala 3) does nothing but create the bundle and call one of its methods. If you prefer not to write it, `@MacroAdapters`
can generate it: you still write the bundle classes and the public entry points (they differ between Scala versions
anyway), but the body of each entry point becomes `MacroAdapters.forward[Bundle]("methodName")`. The generated code is
exactly what you would write by hand (see below), so you can switch an entry point back to a hand-written adapter at
any time.

!!! example "Generated adapters"

    ```scala
    // file: src/main/scala/example/ShowMacrosImpl.scala - part of generated adapters example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    package example

    import hearth.MacroCommons

    trait Show[A] { def show(value: A): String }

    final case class ShowConfig(separator: String)

    trait ShowMacrosImpl { this: MacroCommons =>

      def deriveShow[A: Type](config: Expr[ShowConfig]): Expr[Show[A]] = {
        val name = Expr(Type[A].shortName)
        Expr.quote {
          new Show[A] {
            def show(value: A): String = Expr.splice(name) + Expr.splice(config).separator + value.toString
          }
        }
      }

      def describe[A: Type, B: Type]: Expr[String] = Expr(Type[A].plainPrint + " and " + Type[B].plainPrint)
    }
    ```

    ```scala
    // file: src/main/scala-2/example/ShowMacros.scala - part of generated adapters example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3 -Ymacro-annotations
    package example

    import hearth.{MacroAdapters, MacroCommonsScala2}

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    // no *Impl methods: only the platform-specific parts, if there are any
    final class ShowMacros(val c: blackbox.Context) extends MacroCommonsScala2 with ShowMacrosImpl

    @MacroAdapters
    object Shows {
      def derived[A](implicit config: ShowConfig): Show[A] = MacroAdapters.forward[ShowMacros]("deriveShow")
      def describe[A, B]: String = MacroAdapters.forward[ShowMacros]("describe")
    }
    ```

    ```scala
    // file: src/main/scala-3/example/ShowMacros.scala - part of generated adapters example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    package example

    import hearth.{MacroAdapters, MacroCommonsScala3}

    import scala.quoted.*

    final class ShowMacros(q: Quotes) extends MacroCommonsScala3(using q), ShowMacrosImpl

    @MacroAdapters
    object Shows {
      inline def derived[A](using config: ShowConfig): Show[A] = MacroAdapters.forward[ShowMacros]("deriveShow")
      inline def describe[A, B]: String = MacroAdapters.forward[ShowMacros]("describe")
    }
    ```

    ```scala
    // file: src/test/scala/example/ShowSpec.scala - part of generated adapters example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}
    package example

    final class ShowSpec extends munit.FunSuite {

      test("generated adapters forward to the shared macro logic") {
        implicit val config: ShowConfig = ShowConfig(": ")
        assertEquals(Shows.derived[Int].show(1), "Int: 1")
        assertEquals(Shows.describe[Int, String], "scala.Int and java.lang.String")
      }
    }
    ```

What is generated for an entry point `def name[A, F[_]](a: X)(implicit b: Y): R` (`inline def` with `using` on
Scala 3):

 - a macro implementation that creates `new Bundle(c)` / `new Bundle(quotes)` and calls
   `bundle.methodName[A, F](a, b)` with:
     - the value parameters of **all** parameter lists (implicit/`using` ones included) as `Expr`s, in **one** parameter
       list, in the same order (`Expr[X]`, `Expr[Y]`; a by-name `=> X` becomes `Expr[X]`),
     - the type parameters as type arguments, in the same order, with an implicit `Type[A]` for each proper type and an
       implicit `Type.Ctor1[F]`/`Type.Ctor2[F]`/.../`Type.CtorK1[Alg]` for each `F[_]`/`F[_, _]`/.../`Alg[_[_]]`
       (so the shared method takes them as context bounds or implicit parameters),
 - the result has to be an `Expr` of `R` or of its subtype.

The same rules extend to a few more shapes:

 - **varargs** `values: A*` are passed as [`VarArgs[A]`](#varargs) (on Scala 3 make them `inline values: A*` if the
   macro should see the individual arguments, as with hand-written adapters),
 - in an annotated **class or trait** (`class Builder[P] { def apply[T](...) }`), the class's type parameters come
   before the method's own: `bundle.methodName[P, T](...)`,
 - in an **implicit class** of the annotated holder (Scala 2) or an **extension** in it (Scala 3), the receiver comes
   first: its type parameters before the method's own, the receiver itself before the method's parameters (see
   [receivers](#receivers-implicit-classes-and-extension-methods) below),
 - an **explicit call** lists exactly what to pass (see [explicit calls](#explicit-calls) below).

In other words, `def derived[A](implicit config: ShowConfig): Show[A] = MacroAdapters.forward[ShowMacros]("deriveShow")`
generates the same adapter as this hand-written one:

```scala
// Scala 2
def derived[A](implicit config: ShowConfig): Show[A] = macro ShowGlue.derived[A]
class ShowGlue(val c: blackbox.Context) {
  def derived[A](config: c.Tree)(implicit A: c.WeakTypeTag[A]): c.Expr[Show[A]] = {
    val bundle = new ShowMacros(c)
    implicit val AType: bundle.Type[A] = A.asInstanceOf[bundle.Type[A]]
    bundle.deriveShow[A](bundle.c.Expr[ShowConfig](config.asInstanceOf[bundle.c.Tree])).asInstanceOf[c.Expr[Show[A]]]
  }
}

// Scala 3
inline def derived[A](using config: ShowConfig): Show[A] = ${ derivedImpl[A]('config) }
private def derivedImpl[A](config: Expr[ShowConfig])(using A: Type[A], quotes: Quotes): Expr[Show[A]] =
  new ShowMacros(quotes).deriveShow[A](config)
```

#### Receivers: implicit classes and extension methods

A macro called as a method of a value (`value.toJson`, `"..."`-interpolators, `obj.modify(_.field)`) is written as a
method of an implicit class on Scala 2 and as an extension method on Scala 3. Put them into the annotated holder; the
shared method takes the receiver as its first parameter:

```scala
// shared
def deriveToJson[A: Type](value: Expr[A], config: Expr[JsonConfig]): Expr[String] = ...

// Scala 2
@MacroAdapters
object syntax {
  implicit class JsonOps[A](private val value: A) extends AnyVal {
    def toJson(implicit config: JsonConfig): String = MacroAdapters.forward[JsonMacros]("deriveToJson")
  }
}

// Scala 3
@MacroAdapters
object syntax {
  extension [A](value: A) {
    inline def toJson(using config: JsonConfig): String = MacroAdapters.forward[JsonMacros]("deriveToJson")
  }
}
```

On Scala 3 the receiver is simply a parameter (`'value`). On Scala 2 the macro is called on the implicit class's
instance (`c.prefix` is `JsonOps[A](value)`), and the generated code unwraps it with `Expr.macroReceiver[A]` - which
you can also call in a hand-written Scala 2 adapter:

```scala
// Scala 2, hand-written
implicit class JsonOps[A](private val value: A) extends AnyVal {
  def toJson(implicit config: JsonConfig): String = macro JsonMacros.toJsonImpl[A]
}
class JsonMacros(val c: blackbox.Context) extends MacroCommonsScala2 with JsonMacrosImpl {
  def toJsonImpl[A: c.WeakTypeTag](config: c.Expr[JsonConfig]): c.Expr[String] =
    deriveToJson[A](Expr.macroReceiver[A], config)
}
```

`Expr.macroReceiver[A]` returns the argument of the implicit class (or of an implicit conversion, also when the
implicit class is created explicitly: `new JsonOps(x).toJson`), the expression as the user wrote it (it is not
evaluated, so splice it once), and reports an error if the macro was called on something else (e.g. a stored
`val ops = new JsonOps(x)`). It sees through the same wrappers as `DestructuredExpr.MethodCall.receiver`. The
implicit class has to take exactly one parameter (and no implicit ones), the extension one parameter (and no `using`
clauses). A receiver the macro does not need (e.g.
`implicit class ShowDerived(companion: Show.type)` adding `Show.derived[A]`) is left out with an explicit call:
`MacroAdapters.forward[ShowMacros]("deriveShow[A]")`.

#### Explicit calls

When the shared method does not take every type parameter and parameter of the entry point, in the same order, write
the call in the string: `MacroAdapters.forward[Bundle]("method[B, A](b, a)(c)")`. It passes exactly the listed type
parameters and parameters (the receiver included, by its name), each parenthesized group as a separate parameter list;
`"method[A]"` passes no value arguments at all, `"method[A]()"` an empty parameter list. Type arguments and arguments
have to be names of the entry point's type parameters and parameters (anything else is an
`@MacroAdapters: x in "..." is not a parameter of method` error), e.g.:

```scala
// one shared method for 23 overloads, which only needs the result type
def wireWith[A, B, RES](factory: (A, B) => RES): RES = MacroAdapters.forward[WiringMacros]("wireWith[RES](factory)")
// the shared method takes the type parameters in a different order and does not need the evidence
def apply[P](t: T)(implicit ev: Refined[T, P] =:= FTP, v: Validate[T, P]): FTP =
  MacroAdapters.forward[RefinedMacros]("applyRef[FTP, T, P](t, v)")
```

The generated code is still type-checked, and `Expr`s are covariant, so an `Expr[(A, B) => RES]` can be passed where
the shared method takes an `Expr[Any]`.

#### Platform-specific logic around the shared method

The generated code calls a method of the bundle, which does not have to be the shared method: when one platform has
to do something around it (e.g. bind an argument before the derivation sees it), give the shared trait an entry-point
method and override it in that platform's bundle:

```scala
// shared
def toJsonEntry[A: Type](value: Expr[A], config: Expr[JsonConfig]): Expr[String] = deriveToJson[A](value, config)

// Scala 2 bundle
override def toJsonEntry[A: Type](value: Expr[A], config: Expr[JsonConfig]): Expr[String] =
  withConfigBound(config)(deriveToJson[A](value, _))
```

Both entry points then forward to `"toJsonEntry"`. Bundles that take more constructor parameters than the context
(or type parameters) cannot be created by the generated code, so keep hand-written adapters for them.

#### Where the generated code goes

On Scala 2 the implementations live in a private class nested in the annotated object, on Scala 3 they are private
methods of the object (named `name$macroAdapter`). If you annotate a class or a trait (e.g. a `XxxCompanionCompat`
trait with `implicit def derived`/`inline given derived`, mixed into companion objects), they are put into its
companion object, created if needed (on Scala 3 they are public there, because an inline method of a trait cannot call
its companion's private method in a macro).

The generated code is type-checked when **your macro library** is compiled, like hand-written code, so a wrong method
name, a wrong number or type of arguments or an incompatible result is a compile error pointing at
`MacroAdapters.forward`, e.g.:

```
value deriveShw is not a member of example.ShowMacros - did you mean bundle$macroAdapter.deriveShow?
```

Setup:

 - Scala 2: `@MacroAdapters` is a macro annotation, so a module that **defines** macros **with `@MacroAdapters`** needs
   `scalacOptions += "-Ymacro-annotations"`. Modules that only **use** your macros, and macro modules with
   hand-written adapters only, do not. The holder's file does not need `import scala.language.experimental.macros`:
   when neither that import (before the holder) nor `-language:experimental.macros` enables the feature, the annotation
   enables it for the `macro` defs it generates (since 0.4.8).
 - Scala 3: the [`hearth-cross-quotes` compiler plugin](cross-quotes.md) handles it (in both its default and
   `typed=false` modes). Entry points have to be `inline def`s (or `inline given`s, `transparent inline def`s).

Shapes that are not supported, keep a hand-written adapter for them (other entry points of the same object can still
be generated): context bounds on the entry point (write an explicit `implicit`/`using` parameter instead), type
parameters with bounded holes (`F[_ <: X]`) or kinds other than `A`, `F[_, ...]` and `Alg[_[_]]`, implicit classes
with more than one (or implicit) parameters and extensions with `using` clauses, and explicit calls with arguments
other than the entry point's own type parameters and parameters. Each of them is reported with an
`@MacroAdapters: ...` compile error. Bundles with constructor parameters other than the context (or with type
parameters) and entry points that inspect the macro application itself (`c.macroApplication`) cannot be generated
either.

Whitebox macros: on Scala 2 the generated implementations are blackbox unless the holder is annotated with
`@MacroAdapters(MacroAdapters.Whitebox)`, which makes all of its entry points whitebox. A bundle that takes a
`whitebox.Context` needs it. On Scala 3 the option has no effect, because there a macro is whitebox when its entry
point is a `transparent inline def`, so the same markers compile on both:

```scala
// Scala 2
@MacroAdapters(MacroAdapters.Whitebox)
object Evidences {
  implicit def derived[A]: IsElementOf[A] = MacroAdapters.forward[EvidenceMacros]("deriveIsElementOf")
}
// Scala 3
@MacroAdapters(MacroAdapters.Whitebox)
object Evidences {
  transparent inline given derived[A]: IsElementOf[A] = MacroAdapters.forward[EvidenceMacros]("deriveIsElementOf")
}
```

Options of `@MacroAdapters` are values of `MacroAdapters.Option` (so far only `MacroAdapters.Whitebox`; later versions
may add more without changing the annotation). The annotation is read before it is type-checked, so write each option
out as `MacroAdapters.Whitebox` (or `hearth.MacroAdapters.Whitebox`): a bare `Whitebox` (which would need an import),
an option stored in a `val`, a computed one or one passed as varargs is reported as
`@MacroAdapters: cannot read the option ... passed to @MacroAdapters`, an option given twice as
`@MacroAdapters: MacroAdapters.Whitebox is passed more than once`.

Whether an implementation is whitebox is decided only by the annotation, not per entry point: if an object needs
both kinds, put the blackbox entry points in another annotated holder, e.g. a trait the object extends, or write some
of the adapters by hand:

```scala
// Scala 2
@MacroAdapters
trait EvidencesBlackbox {
  def describe[A]: String = MacroAdapters.forward[DescribeMacros]("describe")
}
@MacroAdapters(MacroAdapters.Whitebox)
object Evidences extends EvidencesBlackbox {
  implicit def derived[A]: IsElementOf[A] = MacroAdapters.forward[EvidenceMacros]("deriveIsElementOf")
}
```

!!! tip "Seeing the generated code"

    On Scala 2 add `-Xmacro-settings:hearth.macroAdapters.debug` to print the generated code. On Scala 3 the
    cross-quotes logging option (`-P:hearth.cross-quotes:logging=true`, or a file/line filter) prints it as well.

## Library conventions

Inside a shared-logic trait (`MacroCommons`) we work with abstract types and abstract methods:

!!! example "`MacroCommons` API"

    ```scala
    type Type[A]
    
    val Type: TypeModule
    trait TypeModule { this: Type.type => }
    
    implicit class TypeOps[A](tpe: Type[A]) {
      // ops
    }

    type Expr[A]
    val Expr: ExprModule
    trait ExprModule { this: Expr.type => }

    implicit class ExprOps[A](expr: Expr[A]) {
      // ops
    }
    ```
  
Their implementations are mixed in later (`MacroCommonsScala2`, `MacroCommonsScala3`).
   
Hearth implements shared utilities from the bottom up: `Type[A]` and `Expr[A]` build on top of `UntypedType` and `UntypedExpr`,
then `Method`s build on top of `Type[A]` and `Expr[A]`, then `CaseClass[A]`, `Enum[A]` and `JavaBean[A]` build on top of them.
`DestructuredExpr` builds on top of `Expr` and `Method` to provide semantic expression decomposition.
(The lower the abstraction level is, the less likely the API is to change).

For most common use cases, you probably want to use high-level utilities like:

!!! example "High-level `Class[A]` API"

    ```scala
    Class[A] match {
      case caseClass: CaseClass[A] => // use case class utilities
      case enumType: Enum[A] =>       // use enum utilities
      case javaBean: JavaBean[A] =>   // use Java Bean utilities
      case classType: Class[A] =>     // just a class
    }
    ```

They are a work in progress, and when the high-level API is not sufficient you can fall back on lower-level ones.

!!! tip

    If there is no API for what you're trying to do, you can always define:

    ```scala
    // in some common trait in src/main/scala

    type Result // abstract type

    def mySharedAPI(): Result // abstract method
    ```

    in the common part and implement the platform-specific logic in the traits where you are mixing in:

    ```scala
    // in some trait/class in src/main/scala-2 (using MacroCommonsScala2 and Scala 2 types)
    //           and again in src/main/scala-3 (using MacroCommonsScala3 and Scala 3 types)

    final override type Result = ... // type implementation

    override final def mySharedAPI(): Result = ... // method implementation
    ```

    I suggest doing this as little as possible and separating _the intent_ (what you're trying to achieve) from _the means_
    (how you're doing it). That makes the code easier to reason about and maintain.

## `Type`, `UntypedType` and `??`

You can see 3 different representations of a type in the Hearth codebase:

 * `Type[A]` - corresponds to `c.WeakTypeTag[A]` or `scala.quoted.Type[A]`. Because the type for which information
   is stored is reflected in the, well, type (e.g. `Type[String]` vs `Type[Int]`), we can use them in type bounds, implicits,
   etc.
 * `UntypedType` - corresponds to `c.Type` or `q.reflect.TypeRepr`. Because the type for which information is stored
   is NOT reflected in the type, it's useful for working with the types of unknown kind (e.g. `A` vs `F[_]` vs `G[_[_]]`, etc)
 * `??` - an existential type. We know that it's a `Type[A]` for some `A` but we don't know which. It differs from `UntypedType`, 
   because we can do this:
   ```scala
   val unknownType: ??
   import unknownType.Underlying as Param
   // now, references to Param would resolve to unknownType.Underlying

   Type[Param] // works!
   ```
   which is useful when we, for example, receive a list of subtypes of some enum `E`: we get a `List[??<:[E]]` (list of existential types
   with `E` as upper bound).

### Why do so many types exist?

All 3 are necessary:

 * `Type[A]` represents the typed form of a proper type. If a method is type parametric, this is how
   the information is passed into the macro. (While Scala 3 allows handling any kind, on Scala 2 only
   proper types can be passed with typed representation.) It's also required for creating typed expressions on Scala 3.
   For other purposes it might not be _required_, but it's _easier to reason_ about the code if we keep things typed
   as much as possible.
 * `UntypedType` represents the untyped representation of a type. This allows handling types of any kind on Scala 2
   and also passing around "work in progress" kinds of types, e.g. something that is not yet a type constructor but needs to be modified.
   They are more powerful, but it's a low-level API, so **we avoid it as much as possible** in the Hearth API.
 * `Expr_??` exists because on Scala 3 we cannot use something like `Expr[?]` or `Expr[_]`, especially if we have to pass
   `Expr[_]` and `Type[_]` together and be able to prove that they both use the same existential type.
   Meanwhile, we need to represent, e.g., a list of annotations (we don't know their types ahead of time).
   `UntypedExpr`s would be overkill—we know their type, we could splice them or return from the macro—but we have to
   "forget" their actual type to, e.g., fit a bunch of them into some collection. We can still name their type and make it available
   as an `implicit`/`given`.

So we should prefer typed `Expr` when actually working with it, `Expr_??` when we have to pass around a collection of types,
and only use `UntypedExpr` if we need to design some low-level API ourselves to handle cases that the typed API would not.

### Obtaining `Type`

You might see that some examples use `Type[A]`, some `Type(value)` and some use `Type.of[A]`. What is the difference?

`Type[A]` (`Type.apply[A]`) is the same thing as `implicitly[Type[A]]` - it summons a value of `Type[A]`
if it's already in the implicit scope: passed as a type bound (`[A: Type]`), `import`ed or defined explicitly
as `implicit`.

`Type(value)` (`Type.apply(value)`) is the same thing as `implicitly[TypeCodec[A]].apply(value)` -
it summons a value of [`TypeCodec[A]`](#typecodec) and uses it to convert `A` into `Type[A]`.
`TypeCodec[A]` has to be available in the implicit scope.

`Type.of[A]` is a [cross-quotes](cross-quotes.md#typeofa) utility that creates `Type[A]`. While on Scala 2 you can
always summon `c.WeakTypeTag[A]` and on Scala 3 you can always call `scala.quoted.Type.of[A]`,
in cross-compiled code there are no such implicits. Either the `Type` was passed into the macro,
or returned by some utility (often as `??`), or you have to create an instance yourself with `Type.of[A]`.

You should prefer `Type[A]` when `A: Type` is present, and only use `Type.of[A]` to construct the `Type[A]` for known types.
`Type(value)` is only intended to convert values that could be singleton types into singleton types.

### `Type` Operations

`Type[A]` provides many operations for introspecting and manipulating types:

**Printing and display**:

| Companion method        | Extension method        | Example result | Description                                          |
|-------------------------|-------------------------|----------------|------------------------------------------------------|
| `Type.shortName[Int]`   | `Type[Int].shortName`   | `"Int"`        | no package, no type parameters                       |
| `Type.fqcn[Int]`        | `Type[Int].fqcn`        | `"scala.Int"`  | fully-qualified class name, no type parameters (*)   |
| `Type.plainPrint[Int]`  | `Type[Int].plainPrint`  | `"scala.Int"`  | with package name and type parameters, no coloring   |
| `Type.prettyPrint[Int]` | `Type[Int].prettyPrint` | `"scala.Int"`  | with package name and type parameters, ANSI coloring |

(*) `fqcn` is meant for messages and coarse heuristics, not as a type identity: `Box[Int]` and `Box[String]` share
it. Compare types with `=:=` (or key by them with `Type.Cache`), and constructors with `Type.hasSameTypeConstructor`.
A refinement's `fqcn` is the one of the type it refines (since 0.4.6).

A refinement is printed the same way on Scala 2 and Scala 3 (since 0.4.6), with its members as they would be declared
in sources and their types dealiased - an alias member as `type T = java.lang.String` (not `type T >: String <: String`),
bounds only when declared:

```
hearth.examples.refined.WithMembers {
  type T = scala.Int
  def pick[B <: scala.AnyVal](b: B, i: scala.Int): scala.collection.immutable.List[B]
  val label: java.lang.String
}
```

**Runtime-aware printing** (since 0.3.0):

These methods build `Expr[String]` values that substitute abstract type parameters with runtime-provided expressions,
while keeping concrete parts identical to the corresponding compile-time print:

| Companion method                 | Extension method                 | Fallback style | Description                                     |
|----------------------------------|----------------------------------|----------------|-------------------------------------------------|
| `Type.runtimePlainPrint[A](fn)`  | `Type[A].runtimePlainPrint(fn)`  | `plainPrint`   | runtime-aware plain print with overrides        |
| `Type.runtimePrettyPrint[A](fn)` | `Type[A].runtimePrettyPrint(fn)` | `prettyPrint`  | runtime-aware ANSI-colored print with overrides |
| `Type.runtimeShortPrint[A](fn)`  | `Type[A].runtimeShortPrint(fn)`  | `shortName`    | runtime-aware short print with overrides        |

The `fn` parameter is a callback `?? => Option[Expr[String]]` that is called for each type and its type arguments.
Return `Some(expr)` to override the printing for that type, or `None` to use the default.

**`Type` predicates**:

| Companion method                     | Extension method                     | Description                                                             |
|--------------------------------------|--------------------------------------|-------------------------------------------------------------------------|
|                                      |                                      | **Primitives and built-ins**                                            |
| `Type.isPrimitive[Int]`              | `Type[Int].isPrimitive`              | `true` for Boolean, Byte, Short, Int, Long, Float, Double, Char, Unit   |
| `Type.isArray[Array[Int]]`           | `Type[Array[Int]].isArray`           | `true` for array types                                                  |
| `Type.isIArray[IArray[Int]]`         | `Type[IArray[Int]].isIArray`         | `true` for `IArray` (Scala 3 only; always `false` on 2)                 |
| `Type.isJvmBuiltIn[String]`          | `Type[String].isJvmBuiltIn`          | `true` for primitives, Unit, String, arrays, `java.lang.*` types        |
| `Type.isInJavaLangPackage[String]`   | `Type[String].isInJavaLangPackage`   | `true` for types defined directly in the `java.lang` package            |
| `Type.isTypeSystemSpecial[Any]`      | `Type[Any].isTypeSystemSpecial`      | `true` for Any, AnyRef, AnyVal, Null, Nothing                           |
| `Type.isOpaqueType[MyType]`          | `Type[MyType].isOpaqueType`          | `true` for `opaque type`s                                               |
| `Type.isUnionType[MyType]`           | `Type[MyType].isUnionType`           | `true` for union types (`A \| B`, Scala 3 only; always `false` on 2)    |
| `Type.isIntersectionType[MyType]`    | `Type[MyType].isIntersectionType`    | `true` for `A & B` (Scala 3), `A with B` (Scala 2) (since 0.4.8)        |
| `Type.isTuple[(Int, String)]`        | `Type[(Int, String)].isTuple`        | `true` for tuples (`TupleN`; on Scala 3 also `*:`-based ones)           |
| `Type.isNamedTuple[MyType]`          | `Type[MyType].isNamedTuple`          | `true` for named tuples (Scala 3.7+ only; always `false` otherwise)     |
| `Type.isProperType[A]`               | `Type[A].isProperType`               | `false` for type constructors (`List`, `F[_]`), wildcards (0.4.7+)      |
| `Type.isFunction[MyType]`            | `Type[MyType].isFunction`            | `true` for `FunctionN` types, also classes extending them (since 0.4.4) |
| `Type.isContextFunction[MyType]`     | `Type[MyType].isContextFunction`     | `true` for `A ?=> B` (Scala 3 only; always `false` on 2) (since 0.4.4)  |
| `Type.isPolyFunction[MyType]`        | `Type[MyType].isPolyFunction`        | `true` for `[A] => A => B` (Scala 3 only; always `false` on 2) (0.4.6)  |
|                                      |                                      | **Class types**                                                         |
| `Type.isClass[MyClass]`              | `Type[MyClass].isClass`              | `true` for classes                                                      |
| `Type.notJvmBuiltInClass[MyClass]`   | `Type[MyClass].notJvmBuiltInClass`   | `true` when `isClass && !isJvmBuiltIn`                                  |
| `Type.isPlainOldJavaObject[MyClass]` | `Type[MyClass].isPlainOldJavaObject` | `true` for non-abstract, non-sealed, non-enum class                     |
| `Type.isJavaBean[MyClass]`           | `Type[MyClass].isJavaBean`           | `true` for POJO with default constructor                                |
|                                      |                                      | **Modifiers**                                                           |
| `Type.isAbstract[MyClass]`           | `Type[MyClass].isAbstract`           | `true` for abstract class or trait                                      |
| `Type.isFinal[MyClass]`              | `Type[MyClass].isFinal`              | `true` for final class                                                  |
| `Type.isTrait[MyClass]`              | `Type[MyClass].isTrait`              | `true` for traits (not classes)                                         |
| `Type.isSealed[MyClass]`             | `Type[MyClass].isSealed`             | `true` for sealed trait/class                                           |
| `Type.isObject[MyClass]`             | `Type[MyClass].isObject`             | `true` for object/module                                                |
| `Type.isVal[MyClass]`                | `Type[MyClass].isVal`                | `true` for `someValue.type` (e.g. parameterless `enum` `case`s)         |
|                                      |                                      | **Case classes and enums**                                              |
| `Type.isCase[MyClass]`               | `Type[MyClass].isCase`               | `true` for case class, case object, or case val                         |
| `Type.isCaseClass[MyClass]`          | `Type[MyClass].isCaseClass`          | `true` for case class specifically                                      |
| `Type.isCaseObject[MyClass]`         | `Type[MyClass].isCaseObject`         | `true` for case object specifically                                     |
| `Type.isCaseVal[MyClass]`            | `Type[MyClass].isCaseVal`            | `true` for parameterless `enum` `case`s                                 |
| `Type.isJavaEnum[MyClass]`           | `Type[MyClass].isJavaEnum`           | `true` for Java enum                                                    |
| `Type.isJavaEnumValue[MyClass]`      | `Type[MyClass].isJavaEnumValue`      | `true` for Java enum value                                              |
| `Type.isEnumeration[MyClass]`        | `Type[MyClass].isEnumeration`        | `true` for `scala.Enumeration` values (not Scala 3/Java `enum`s)        |

A wildcard (`? <: Parent`, e.g. a type argument of `List[? <: Parent]` from `Type.typeArguments` on Scala 3) is not a
class, a trait, an object or an enum, whatever its bounds are: all the predicates in the "Class types", "Modifiers" and
"Case classes and enums" groups are `false` for it, as is `isProperType`, on both Scala versions (before 0.4.8, on
Scala 3 they described the upper bound, e.g. `isCaseClass` was `true` for `? <: MyCaseClass`).

`isJavaEnum` is `false` for a Scala 3 `enum Color extends java.lang.Enum[Color]`: it is a Scala `enum`, decomposed and
constructed like one. If you need every type that compiles to a JVM enum class (with `values()`, `valueOf(String)`,
`name()` and `ordinal()`, usable with `EnumSet`/`EnumMap`), combine the predicates:

```scala
val isJvmEnumClass = Type[A].isJavaEnum ||
  (Type[A].isSealed && !Type[A].isVal && !Type[A].isObject && Type[A] <:< Type.of[java.lang.Enum[?]])
```

**`Type` relationships**:

| Companion method                   | Extension method                | Description                                         |
|------------------------------------|---------------------------------|-----------------------------------------------------|
| `Type.isSubtypeOf[String, AnyRef]` | `Type[String] <:< Type[AnyRef]` | whether the left type is a subtype of the right one |
| `Type.isSameAs[Int, Int]`          | `Type[Int] =:= Type[Int]`       | whether types are equal                             |

**Metadata and navigation**:

| Companion method                          | Extension method                          | Result type                                  | Description                             |
|-------------------------------------------|-------------------------------------------|----------------------------------------------|-----------------------------------------|
| `Type.position[MyClass]`                  | `Type[MyClass].position`                  | `Option[Position]`                           | where type is defined                   |
| `Type.companionObject[MyClass]`           | `Type[MyClass].companionObject`           | `Option[Expr_??]`                            | companion object if exists              |
| `Type.pseudoCompanionObject[MyType]`      | `Type[MyType].pseudoCompanionObject`      | `Option[Expr_??]`                            | companion or newtype's object (2)       |
| `Type.annotations[MyClass]`               | `Type[MyClass].annotations`               | `List[Expr_??]`                              | annotations of the type (4)             |
| `Type.annotationsOfType[MyClass, Ann]`    | `Type[MyClass].annotationsOfType[Ann]`    | `List[Expr[Ann]]`                            | annotations that are `<:< Ann` (3)      |
| `Type.hasAnnotationOfType[MyClass, Ann]`  | `Type[MyClass].hasAnnotationOfType[Ann]`  | `Boolean`                                    | has an annotation `<:< Ann` (3)         |
| `Type.typeAnnotations[MyType]`            | `Type[MyType].typeAnnotations`            | `List[Expr_??]`                              | annotations in type position (4)        |
| `Type.typeAnnotationsOfType[MyType, Ann]` | `Type[MyType].typeAnnotationsOfType[Ann]` | `List[Expr[Ann]]`                            | type-position annotations `<:< Ann` (4) |
| `Type.typeArguments[List[Int]]`           | —                                         | `List[??]`                                   | type arguments, e.g. `List(Type[Int])`  |
| `Type.opaqueUnderlyingType[MyType]`       | `Type[MyType].opaqueUnderlyingType`       | `Option[??]`                                 | `Y` of `opaque type X = Y` (5)          |
| `Type.classOfType[MyClass]`               | `Type[MyClass].getRuntimeClass`           | `Option[java.lang.Class[MyClass]]`           | runtime class, if on the classpath (6)  |
| `Type.parents[MyClass]`                   | `Type[MyClass].parents`                   | `List[??]`                                   | direct parent types                     |
| `Type.baseClasses[MyClass]`               | `Type[MyClass].baseClasses`               | `List[??]`                                   | all ancestors (linearization)           |
| `Type.directChildren[MyClass]`            | `Type[MyClass].directChildren`            | `Option[ListMap[String, ??<:[MyClass]]]`     | immediate subtypes (1)                  |
| `Type.directChildrenList[MyClass]`        | —                                         | `Option[List[(String, ??<:[MyClass])]]`      | immediate subtypes, as a list (7)       |
| `Type.directChildrenInOrder[MyClass](o)`  | `Type[MyClass].directChildrenInOrder(o)`  | `Option[List[(String, ??<:[MyClass])]]`      | immediate subtypes, in order `o` (8)    |
| `Type.exhaustiveChildren[MyClass]`        | `Type[MyClass].exhaustiveChildren`        | `Option[NonEmptyMap[String, ??<:[MyClass]]]` | all subtypes (1)                        |
| `Type.symbolFullName[MyClass]`            | `Type[MyClass].symbolFullName`            | `Option[String]`                             | full name of the type's symbol (9)      |
| `Type.typeMember[MyType]("T")`            | `Type[MyType].typeMember("T")`            | `Option[??]`                                 | type member `T` seen from `MyType` (10) |
| `Type.prefixObject[MyType]`               | `Type[MyType].prefixObject`               | `Option[Expr_??]`                            | `Obj` of `Obj.Value`, `Obj.Inner` (11)  |

1. `directChildren` and `exhaustiveChildren` work for sealed traits, Scala 3 enums, Java enums (all constants in
   declaration order, also for an enum read from a class file), Scala `Enumeration`s (the non-private `val`s), and
   **disjoint union types** (Scala 3 only). For union types like `String | Int`, the flattened members
   are returned when they are safe for exhaustive pattern matching at runtime — meaning no subtype overlap and
   no related runtime classes (after boxing of primitives and unwrapping opaque types). Unsafe unions
   (e.g. `List[Int] | Seq[String]`, where a `List` value would be caught by either branch) return `None`,
   unless the user provides a `scala.reflect.TypeTest` for the ambiguous members (see [Union types](#union-types-scala-3-only)).
   Stable singleton members (e.g. `Color.Red.type`, case objects) are matched by value, so they are
   accepted even when they share a runtime class. Tuples are not enums, also on Scala 3.8+ where `*:` is sealed.
   Children of a type declared inside a trait and used through an object mixing that trait in (e.g.
   `MyObject.Color` for a `sealed trait Color` inside `trait Cake`) are typed as seen from the object
   (`MyObject.Red.type`), so they are subtypes of the type asked about and `Expr.singletonOf` + `upcast` work.
   Scala 2 `Enumeration` value types are recognized through any number of type aliases (`type P = WeekDay.Value`), and
   their values come in declaration order, also for an `Enumeration` read from the classpath (before 0.4.8 they were
   sorted by position, so the values of one `val A, B, C = Value` came sorted by name, and on Scala 3 an `Enumeration`
   compiled by Scala 2, e.g. `BigDecimal.RoundingMode`, had no children).
2. `pseudoCompanionObject` is `companionObject`, but when the type (after dealiasing) is an abstract or opaque type
   member of an object - the encoding of newtype libraries, e.g. `object UserName extends Newtype[String]` with
   `type UserName = UserName.Type` (neotype, zio-prelude, monix-newtypes) or the `@newtype` expansion of
   estatico/scala-newtype - it returns that object (the type's prefix). Then e.g. `Type.Ctor1.of[Newtype].unapply`
   on the object's type extracts the wrapped type, and its `apply` method can be found with the `Method` API.
3. `annotationsOfType`/`hasAnnotationOfType` (since 0.4.0) match with `<:<`, so a whole annotation hierarchy can be
   selected by its base type, and the results are already typed as `Expr[Ann]`. The same methods exist on `Method`
   and `Parameter` - see [Reading annotation arguments](#reading-annotation-arguments).
4. `annotations` reads the annotations of the type's *symbol* (`@Ann class Foo`), while `typeAnnotations` (since 0.4.1)
   reads the ones written *after* a type (`String @Ann`, an annotated type), e.g. on a case class field
   `name: String @Action("anonymize")`. Stacked annotations are all returned.
5. `opaqueUnderlyingType` (since 0.4.0) sees through bounds, chains of opaque types, applied parameterized opaque types
   and aliases. It is `None` for non-opaque types and always `None` on Scala 2.
6. `classOfType`/`getRuntimeClass` only work for types whose class can be loaded by the compiler, so not for types
   from the module being compiled (they don't have a class file yet), nor for abstract types and type parameters -
   then the result is `None`.
7. `directChildren` is keyed by the subtype's *simple* name, so same-named subtypes from different scopes (e.g. a
   `case object Green` inside `object Color` and a top-level `case object Green`) collapse into one entry.
   `directChildrenList` (since 0.4.1) keeps all of them. Don't rely on the key format of `directChildren` - it is
   planned to change to the full name in 0.5.0.
8. The children come in declaration order when the compiler knows it: always on Scala 3, but on Scala 2 only for a
   sealed type compiled together with the code expanding the macro - Scala 2 class files store the subtypes sorted by
   name, so for a sealed type from another module (or one an incremental build did not recompile) they come sorted by
   name. `directChildrenInOrder` (since 0.4.5) takes a `ChildrenOrder`: `ChildrenOrder.DeclarationWhenAvailable` (the
   order of `directChildren`) or `ChildrenOrder.ByName`, which is the same on both Scala versions and in every build.
9. `symbolFullName` (since 0.4.8) is computed from the type's symbol and its owners, in the form the name is written in
   sources, while `fqcn` is read from the printed type. They differ for a class nested in a class and referred to
   through an instance: for `val outer = new Outer`, `Type[outer.Inner].fqcn` is `"outer.Inner"` and
   `symbolFullName` is `Some("com.example.Outer.Inner")`. Aliases are dealiased (opaque types and abstract type
   members keep their own name), objects, Scala 3 `enum` cases and Java enum constants give their own name
   (`"com.example.Color.Red"`), other singleton and literal types are widened, package objects (and the objects holding
   Scala 3 top-level definitions) are skipped. It is `None` for type parameters, wildcards, unions, intersections and
   type lambdas.
10. `typeMember` (since 0.4.8) reads a type member as seen from the type: an abstract member fixed by a subclass, an
    object, a refinement or a type argument gives the type it is fixed to (`Some(Type[Int])` for `Context` of
    `Derivation { type Context = Int }`). A member with type parameters gives a type constructor - wrap it with
    `Type.Ctor1.fromUntyped[F](member.Underlying.asUntyped)` (or `Ctor2`, ...) to apply it. `None` when there is no such
    member or it is still abstract (or only bounded) there. The singleton type of a value (`pd.type` for
    `val pd: Derivation { type Context = Int }` - on Scala 3 the type of a reference to a `val`) has the members of the
    value's type, so it gives the same answers as `Derivation { type Context = Int }`.
11. `prefixObject` (since 0.4.8) returns the object of which the type is a member: the prefix of the fully dealiased
    type, when it is a stable path to an object (not a package or a package object), typed with the object's singleton
    type. `Obj` for `Obj.Value` (of a `scala.Enumeration`, whose `Value` is declared in `Enumeration`), for an alias of
    it, for a type member `Obj.Type` (also one inherited by `Obj`), for a nested class `Obj.Inner` and for `Obj.Nested.type`.
    `None` when the prefix is a package (a top-level class, `Obj.type`, an alias dealiasing to `List[Int]`), a value that
    is not an object (`holder.Inner`) or not a path (`Holder#Inner`). Both Scala versions give the same answers. For a
    `scala.Enumeration` it is the object to call `withName`/`values` on in the generated code, and the values are
    `directChildrenList` (or `Enum.parse`'s children), in declaration order:

    ```scala
    implicit val EnumerationType: Type[Enumeration] = Type.of[Enumeration]
    val enumeration: Option[Expr[Enumeration]] =
      if (Type[A].isEnumeration) Type.prefixObject[A].map { obj =>
        import obj.Underlying as O
        obj.value.upcast[Enumeration]
      }
      else None
    ```

**Intersection and union types** (since 0.4.8):

| Companion method                 | Extension method                | Result type          | Description                                          |
|----------------------------------|---------------------------------|----------------------|------------------------------------------------------|
| `Type.intersectionMembers[A]`    | `Type[A].intersectionMembers`   | `Option[List[??]]`   | `List(A, B)` for `A & B` / `A with B`                |
| `Type.intersectionOf(members)`   | —                               | `??`                 | `A & B & ...` / `A with B with ...`                  |
| `Type.unionMembers[A]`           | `Type[A].unionMembers`          | `Option[List[??]]`   | `List(A, B)` for `A \| B` (always `None` on Scala 2) |
| `Type.unionOf(members)`          | —                               | `Option[??]`         | `A \| B \| ...` (always `None` on Scala 2)            |

The members come as written (nested intersections/unions are flattened, aliases of them too), and `unionMembers` keeps
`Null` - unlike `directChildren`, which treats a union as an enum and refuses one whose members cannot be told apart at
runtime. A refinement (`A { type T = Int }`, `(A with B) { def x: Int }`) is not an intersection, so it gives `None`, and
neither is the singleton type of a value (`x.type` for `val x: A & B`) - on both Scala versions.
`intersectionOf`/`unionOf` take a `NonEmptyList[??]`; a single member gives the member itself (`unionOf` on Scala 3).

!!! example "`T | Null` to `T` (Scala 3)"

    ```scala
    def nonNullable[A: Type]: Option[??] =
      Type.unionMembers[A].flatMap { members =>
        val (nulls, others) = members.partition(_.Underlying =:= Type.of[Null])
        if (nulls.isEmpty) None
        else NonEmptyList.fromList(others).flatMap(Type.unionOf) // Some(Type[T]) for T | Null
      }
    ```

**Visibility checks**:

| Companion method                        | Extension method                        | Description                                                 |
|-----------------------------------------|-----------------------------------------|-------------------------------------------------------------|
| `Type.isAvailable[MyClass](Everywhere)` | `Type[MyClass].isAvailable(Everywhere)` | `true` for public types                                     |
| `Type.isAvailable[MyClass](AtCallSite)` | `Type[MyClass].isAvailable(AtCallSite)` | `true` if accessible from call site (incl. package-private) |

`AtCallSite` follows Scala's access rules for the place where the macro expands (since 0.4.6 also for `private` and
`protected` definitions referred to from inside their owner):

- `private` and `protected` definitions are available anywhere inside their owner - its methods, vals, lambdas, nested
  classes and objects - and inside the owner's companion,
- `private[X]` and `protected[X]` definitions are available inside `X`: a package (with its subpackages) or an
  enclosing class or object (with its companion),
- members of Java classes: package-private and `protected` ones are available in their package.

Two cases are answered more strictly than the compiler would: `protected` members are not available in subclasses
(there they can be selected only on a value of the subclass' type, and Hearth does not know which value the generated
code will use), and `private[this]` is treated like `private` (Scala 3 infers `private[this]` for plain `private`
definitions, so the two cannot be told apart).

**Function types** (since 0.4.4):

| Companion method                    | Extension method                    | Result type              | Description                            |
|-------------------------------------|-------------------------------------|--------------------------|----------------------------------------|
| `Type.functionComponents[A]`        | `Type[A].functionComponents`        | `Option[(List[??], ??)]` | parameter types and result type of `A` |
| `Type.contextFunctionComponents[A]` | `Type[A].contextFunctionComponents` | `Option[(List[??], ??)]` | the same for `A ?=> B` (Scala 3 only)  |

`functionComponents` reads the `FunctionN` base type, so it works for `(A, B) => C` as well as for aliases, singleton
types of function values and classes extending a function type (`class P extends (Int => Boolean)`). It is `None` for
non-functions and for context functions (which are not `FunctionN`s); `contextFunctionComponents` handles those and
is always `None` on Scala 2. Prefer these (and `isFunction`) over checks like `Type[A].fqcn.startsWith("scala.Function")`.

!!! example "Reading a function type"

    ```scala
    Type.of[(Int, String) => Boolean].functionComponents match {
      case Some((params, result)) =>
        params.map(_.plainPrint) // List("scala.Int", "java.lang.String")
        result.plainPrint        // "scala.Boolean"
      case None => // not a function
    }
    ```

**Polymorphic function types** (Scala 3 only, since 0.4.6):

`Type.isPolyFunction[A]` recognizes polymorphic function types (`[A] => A => List[A]`, `[A, B <: A] => (A, B) => B`,
`[A] => A ?=> List[A]`). They are not function types (`isFunction` is `false`), and the compiler represents them as a
refinement `PolyFunction { def apply... }` - which Scala 3.10 changed (from `def apply[A](x: A): List[A]` to
`def apply[A]: A => List[A]`). Hearth hides that difference, so the same code works on every Scala 3 version:

- `plainPrint`/`prettyPrint` print them as in sources: `[A <: scala.AnyVal, B] => (A, B) => scala.collection.immutable.List[B]`
  (bounds only when declared, also when nested: `scala.Option[[A] => A => A]`), `fqcn` is `"scala.PolyFunction"` and
  `shortName` is `"PolyFunction"`;
- their `apply` is listed among their methods, always with the type parameters and the value parameters as separate
  steps (`OnInstance`, `ApplyTypes`, `ApplyValues`, value parameters named `x$1`, `x$2`, ...). That is also how
  a polymorphic function type is decomposed: the `NeedsTypes` expectation lists its type parameters (with bounds), the
  value parameters' types and the result type are resolved once type arguments are applied. Calling it with `fold`
  emits the call the way the compiler would.

!!! example "Calling a polymorphic function"

    ```scala
    // f: Expr[[A] => A => List[A]]
    Type[F].methods.find(_.name == "apply").map { apply =>
      apply.fold(
        onInstance = _ => f.as_??,
        onTypes = at => at.typeParams.flatten.map(_ -> Type.of[Int].as_??).toMap,
        onValues = av => av.parameters.flatten.map { case (name, _) => name -> Expr(1).as_?? }.toMap
      ) // Right(f.apply[Int](1))
    }
    ```

**Decomposing applied types** (since 0.4.0):

When the type constructor is known upfront, use [`Type.Ctor1.of[F].unapply`](cross-quotes.md#type-constructor-operations).
When it is not - e.g. a field has type `G[X]` and we want to know both `G` and `X` - use:

| Companion method                    | Result type                        | Description                                                  |
|-------------------------------------|------------------------------------|--------------------------------------------------------------|
| `Type.decompose1[A]`                | `Option[(Ctor1[AnyK1], ??)]`       | splits `G[X]` into a usable `Type.Ctor1` of `G` and `X`      |
| `Type.decompose2[A]`                | `Option[(Ctor2[AnyK2], (??, ??))]` | splits `G[X, Y]` into a usable `Type.Ctor2` of `G`, `X`, `Y` |
| `Type.hasSameTypeConstructor[A, B]` | `Boolean`                          | `true` for e.g. `List[Int]` and `List[String]`               |

The types are dealiased first (so `type StringMap[V] = Map[String, V]` is decomposed as a `Map` with 2 arguments) and
singleton types are widened. `AnyK1`/`AnyK2` are just static labels - the returned constructor is the real `G`, so it can
be re-applied to other types, compared, or used to summon a type class for `G`:

!!! example "Summoning `MyTC[G]` for a `G` discovered during expansion"

    ```scala
    Type.decompose1[A] match {
      case Some((gCtor, _)) =>
        implicit val tcOfG: Type[MyTC[AnyK1]] = Type.CtorK1.of[MyTC].apply(using gCtor)
        Expr.summonImplicit[MyTC[AnyK1]] // looks for the real MyTC[G]
      case None => // A is not a type applied to exactly 1 argument
    }
    ```

Inside `Expr.quote` (and `Type.of`) the label stands for the real constructor too (since 0.4.8), when the constructor is
in implicit scope as a `Type.Ctor1[AnyK1]` (`Type.Ctor2[AnyK2]`). The generated code then names `G`, not `AnyK1`:

!!! example "Using a constructor found by `decompose1` in generated code"

    ```scala
    Type.decompose1[A] match {
      case Some((gCtor, arg)) =>
        import arg.Underlying as X
        implicit val G: Type.Ctor1[AnyK1] = gCtor
        implicit val tcOfG: Type[MyTC[AnyK1]] = Type.CtorK1.of[MyTC].apply(using G)
        Expr.summonImplicit[MyTC[AnyK1]].toOption.map { instance =>
          Expr.quote {
            val empty: List[AnyK1[X]] = Nil // List[List[Int]] for A = List[Int]
            Expr.splice(instance).name      // MyTC[List] is spliced as such
          }
        }
      case None => None
    }
    ```

Before 0.4.8 the label had to stay out of quoted code: pass the constructor to a method with a type parameter
(`def body[F[_]](implicit F: Type.Ctor1[F]): Expr[...]`, called as `body[AnyK1](using gCtor)`) - which still works - or
splice the instance through a supertype without the label.

**Building type lambdas** (since 0.4.6):

`UntypedType.lambdaOver(body, params)` is the inverse of applying a type constructor: it turns every occurrence of the
types in `params` inside `body` into the parameters of a type lambda. It builds type constructors which a macro cannot
write in its own sources because they are known only during the expansion, e.g. `[F[_]] =>> EitherT[F, E, A]` for some
`E` and `A`, to look up `FunctorK` for it. The usual way is to build `body` with a marker in place of the parameter,
then abstract over the marker:

!!! example "Summoning a type class for `[F[_]] =>> EitherT[F, E, A]`"

    ```scala
    sealed trait Marker[A] // only ever used as a placeholder

    // `nested` is e.g. `EitherT[Marker, E, A]`, the type of a member of `Alg[Marker]`
    UntypedType.lambdaOver(nested, List(Type.Ctor1.of[Marker].asUntyped)) match {
      case Right(lambda) =>
        // Ctor1/CtorK1/CtorN.fromUntyped make it usable in the typed API; AnyAlg is just a static label
        val ctor = Type.CtorK1.fromUntyped[AnyAlg](lambda)
        ctor.apply(using Type.Ctor1.of[Option]) // Type of EitherT[Option, E, A]
        // the lambda can be a type argument of another type
        val functorK = UntypedType.applyTypeArgs(UntypedType.fromTyped(using functorKOfAnyAlg), List(lambda))
        Expr.summonImplicit(using functorK.asTyped[Any]) // looks for FunctorK[[F[_]] =>> EitherT[F, E, A]]
      case Left(error) => // e.g. Marker[Int] was passed instead of the bare Marker
    }
    ```

Each param is a named type without type arguments: a proper type (a marker `class Marker`, a type parameter) gives a
lambda parameter of kind `*`, a type constructor (`Type.Ctor1.of[Marker].asUntyped`) gives `F[_]` (`Ctor2` gives
`F[_, _]` and so on). Several params give a lambda with several parameters (usable as a `Type.Ctor2`, ...). The lambda
parameters are unbounded and named after the params, and occurrences are found by the param's symbol, so a param
hidden behind an alias in `body` is not abstracted over.

The lambda applies (`applyTypeArgs`, `Type.CtorN.fromUntyped(...).apply`) with beta-reduction, so the result is `=:=`
the type written directly, and implicit search sees it as it would see an equivalent alias (an implicit
`FunctorK[EitherTOf]` with `type EitherTOf[F[_]] = EitherT[F, E, A]` is found). `Type.CtorN.unapply` of such a lambda
is not supported.

`plainPrint`/`prettyPrint` print a type lambda the same way on Scala 2 and Scala 3 (since 0.4.6), with its parameters
as they would be declared: `[Marker[_]] =>> EitherT[Marker, E, A]`.

### `Type.Cache` and `Type.Lazy`

`Type[A]` has no value-based `equals` (on Scala 3 `==` compares references), so it should not be used as a key of
a `Map`. `Type.Cache[F[_]]` (since 0.4.1) is a mutable memo that stores one `F[A]` per type, comparing keys with `=:=`:

!!! example "Computing something once per type within a macro expansion"

    ```scala
    private type Encoder[A] = Expr[String]
    private val encoders = new Type.Cache[Encoder]

    def encoderFor[A: Type]: Expr[String] =
      encoders.getOrPut(Type[A])(computeExpensively[A]) // also: get(Type[A]), put(Type[A], value)
    ```

It is meant to live as long as a single macro expansion (e.g. as a field of your macro class); it is not thread-safe.
On Scala 3 entries are also partitioned by the current `Expr.splice` scope, so an `Expr` cached inside one splice is
never handed out in another one - which would fail with a `ScopeException` (a miss just recomputes the value).

`Type.Lazy[A]` (since 0.4.1) is for helper `Type`s kept in the macro class. An eager `val StringType = Type.of[String]`
is computed on every expansion, even if never used, while a plain `lazy val` is unsafe on Scala 3: if it is first
used inside an `Expr.splice` it is tied to that splice, and using it in another splice fails with
`Expression created in a splice was used outside of that splice` (under `-Xcheck-macros`). `Type.Lazy` computes the
`Type` only when needed, but always in the scope of the whole macro expansion:

```scala
// a field of the macro trait/class: nothing is computed yet
private val StringType: Type.Lazy[String] = Type.Lazy(Type.of[String])

def myMacro[A: Type](expr: Expr[A]): Expr[String] = {
  // Type.Lazy[A] converts to Type[A] implicitly - the Type is computed on the first use
  implicit val String: Type[String] = StringType
  ...
}
```

On Scala 3-only code the same problem can be solved for any value with
[`withMacroEntryCtx`](#withmacroentryctx-scala-3-only).

### `TypeCodec`

`TypeCodec[A]` provides bidirectional conversion between singleton/literal type values and their type representation:

!!! example "`TypeCodec`'s `apply` and `unapply`"

    ```scala
    // Creating a literal type from a value. Codecs are defined for the widened type (TypeCodec[Int],
    // TypeCodec[String], ...), so ascribe Type[Int] - an expected Type[5] would pick the codec for objects instead
    val five: Type[Int] = Type(5)                // the literal type 5 (prints as "5")
    val hello: Type[String] = Type("hello")      // the literal type "hello"

    // Extracting a value from a literal type (if available)
    Type.unapply(five) // Some(5)
    Type.unapply[Int](Type.of[Int]) // None (not a literal type)
    ```

Built-in codecs exist for:

**Bidirectional** (`toType` + `fromType`):

- Primitives: `Null`, `Unit`, `Boolean`, `Byte`, `Short`, `Int`, `Long`, `Float`, `Double`, `Char`, `String`
- Tuples: `Tuple1[A]` through `Tuple22[A,...,V]`
- Options: `Option[A]`, `Some[A]`, `None.type`
- Either: `Either[L,R]`, `Left[L,R]`, `Right[L,R]`
- Module singletons: any `object` in classpath

**One-way** (`toType` only):

- Special: `Class[A]`, `ClassTag[A]`
- Collections: `Array[A]`, `Seq[A]`, `List[A]`, `Nil.type`, `Vector[A]`, `Map[K,V]`, `Set[A]`

### Existential Types

Existential types (`??`) allow working with types whose exact identity is unknown at macro-writing time but will be known at macro-execution time:

!!! example "Working with existential types"

    ```scala
    val tpe: ?? = someType.as_??
    import tpe.Underlying as A
    // Now A can be used as a type parameter, and implicit Type[A] is available

    Type[A] // works!
    ```

!!! example "Bounded variants"

    ```scala
    val subtypeOfFoo:   ??<:[Foo] = ...       // upper bound (subtypeOfFoo.Underlying <: Foo)
    val supertypeOfBar: ??>:[Bar] = ...       // lower bound (supertypeOfBar.Underlying >: Bar)
    val bounded:        Foo <:??<: Bar = ...  // both bounds (Foo <: bounded.Underlying <: Bar)
    ```

## `Expr`, `UntypedExpr` and `Expr_??`

You can see 3 different representations of expressions in the Hearth codebase:

 * `Expr[A]` - corresponds to `c.Expr[A]` or `scala.quoted.Expr[A]`. Because the type for which information
   is stored is reflected in the, well, type (e.g. `Expr[String]` vs `Expr[Int]`) we can use them in quotes and splices
 * `UntypedExpr` - corresponds to `c.universe.Tree` or `q.reflect.Term`. Because type for which information is stored
   is NOT reflected in the type, it's useful for working with AST directly (almost always in the platform-specific code)
 * `Expr_??` - existential expression. We know that it's a `Expr[A]` for some `A` but we don't know which. It differs from `UntypedExpr`, 
   because we can do this:
   ```scala
   val unknownExpr: Expr_??
   import unknownExpr.{Underlying as Param, value as expr}
   // Now, references to Param would resolve to unknownExpr.Underlying...
   Type[Param]
   // ...and this is an Expr of Param type that we can use
   expr: Expr[Param]
   ```
   which is useful when we, for example, try to call some method or constructor.

### Why do so many expr representations exist?

All 3 are necessary:

 * `Expr[A]` represents the typed expression. If a method takes arguments, this is how the body of an argument is passed into the macro.
   This is what Scala 3's quotes create, and what Scala 2 quasi-quotes are aligned to by Hearth.
   Only typed expressions allow us to quote and splice in both Scala 2 and Scala 3, which is why this is the preferred representation.
   For other purposes it might not be required, but it's easier to reason about the code if we keep things typed as much as possible.
 * `UntypedExpr` represents the AST tree. This representation allows us to use the expression while constructing other AST nodes,
   which aren't necessarily representable as standalone expressions.
   They are more powerful, but it's a low-level API, so **we avoid it as much as possible** in Hearth.
 * `Expr_??` exists because on Scala 3 we cannot always use something like `Type[?]` or `Type[_]`. Meanwhile, we need to
   represent, e.g., a list of types of some method arguments or a list of children of some `enum`. `UntypedType`s would be overkill—we
   know that they are proper types, ready to use—but we have to "forget" their actual type to, e.g., fit a bunch of them
   into some collection. And we can easily make any of them available as an `implicit`/`given` while giving them a name.

So we should prefer typed `Expr` when actually working with it, `Expr_??` when we have to pass around a collection of expressions,
and only use `UntypedExpr` if we need to design some low-level API ourselves to handle cases that the typed API would not.

### Obtaining `Expr`

You might see that some examples use `Expr(value)` and some use `Expr.quote(value)`. What is the difference?

`Expr(value)` (`Expr.apply(value)`) is the same thing as `implicitly[ExprCodec[A]].apply(value)` -
it summons a value of [`ExprCodec[A]`](#exprcodec) and uses it to convert `A` into `Expr[A]`.
`ExprCodec[A]` has to be available in the implicit scope.

`Expr.quote(value)` is a [cross-quotes](cross-quotes.md#exprquote) utility that creates `Expr[A]`.
On Scala 2 it would translate to `c.Expr(q"value")` and on Scala 3 to `'{ value }`.

You should use `Expr(value)` only when there is an `ExprCodec` that can lift a value available in the macro
into an expression that reconstructs it (only the final result!).

You should prefer `Expr.quote(value)` to preserve the whole code that creates the value, which is often possible,
as long as you are not quoting something that's only computed in the macro (for that `Expr.apply` + `Expr.splice`
might be necessary).

### Expression Operations

`Expr[A]` provides operations for working with expressions:

**Printing and display**:

| Companion method         | Extension method   | Example result               | Description                        |
|--------------------------|--------------------|------------------------------|------------------------------------|
| `Expr.plainPrint(expr)`  | `expr.plainPrint`  | `"42"`                       | code representation without colors |
| `Expr.prettyPrint(expr)` | `expr.prettyPrint` | `"42"`                       | colored code representation        |
| `Expr.plainAST(expr)`    | `expr.plainAST`    | `"Literal(IntConstant(42))"` | AST representation without colors  |
| `Expr.prettyAST(expr)`   | `expr.prettyAST`   | `"Literal(IntConstant(42))"` | colored AST representation         |

**Summoning implicits**:

| Companion method                                                                     | Extension method                                                                 | Result type                         | Description                                                     |
|--------------------------------------------------------------------------------------|----------------------------------------------------------------------------------|-------------------------------------|-----------------------------------------------------------------|
| `Expr.summonImplicit[Ordering[String]]`                                              | `Type[Ordering[String]].summonExpr`                                              | `SummoningResult[Ordering[String]]` | summon implicit value as expression, on failure give reason why |
| `Expr.summonImplicitIgnoring[Ordering[String]](untypedMethod1, untypedMethod2, ...)` | `Type[Ordering[String]].summonExprIgnoring(untypedMethod1, untypedMethod2, ...)` | `SummoningResult[Ordering[String]]` | same as above, but ignores the symbols of provided methods      |

These are the simple forms of `Expr.summoning[A]` (since 0.4.8), the general form of an implicit search, described
[below](#configured-summoning): `Expr.summoning[A].resolve` and `Expr.summoning[A].ignoring(methods*).resolve` do the
same. A search with settings - implicits to ignore, how to ignore them, extra givens, settings shared by every search of
a derivation - is built with `Expr.summoning[A]`, and new settings are added only there.

On Scala 2 a diverging implicit search is reported as `SummoningResult.NotFound`, not as
`SummoningResult.Diverging`: the compiler's silent implicit search returns the same empty result for "not found" and
"diverging", so the two cannot be told apart. Scala 3 reports `Diverging`.

`summonImplicitIgnoring`/`summonExprIgnoring` rely on functionality that, on Scala 2.13, is available since 2.13.17 and on Scala 3 since 3.7.0 - it will throw if you use it on lower versions of Scala.

It can be used to e.g. prevent the macro from summoning itself, so that recursion will be handled within the same macro expansion by the macro.

The implicits to ignore are `UntypedMethod`s. Take them from the untyped listing, not from `Type[A].methods` /
`Type[A].unsortedMethods`: those convert every member into a typed `Method` (resolving all parameter and return types),
which for a type class companion with an instance for every standard type costs more than the search itself. Since
0.4.8 `UntypedType.implicitMethods` lists only the implicit members and `UntypedType.unsortedMethodsNamed(name)` only
the members of one name (both give the same methods as filtering `unsortedMethods`, without computing every member
of the type):

```scala
// computed on every expansion, so keep it cheap
lazy val ignored: Seq[UntypedMethod] =
  Type.of[MyTypeClass.type].asUntyped.unsortedMethodsNamed("derived") ++
    Type.of[MyAutoDerivation.type].asUntyped.implicitMethods

Expr.summonImplicitIgnoring[MyTypeClass[A]](ignored*)
```

Name the object with `Type.of[X.type].asUntyped` rather than `UntypedType.fromTyped[X.type]`: `fromTyped` uses the
implicit `Type[X.type]` found where it is called, which in a trait or class with implicit `Type` values of its own (e.g.
the rules of a derivation) is not always the type of `X` - then the methods of another type are listed. `Type.of`
always builds the type written in it.

The compilers exclude the given implicits only as the candidate for the searched type itself, not in the searches for
the implicit parameters of a candidate. With an auto-derivation `derived` imported by the user, excluding `derived` while
searching `Encoder[Page[Item]]` does not stop `Page.enc[A](implicit a: Encoder[A])` from getting `derived[Item]` as its
`Encoder[Item]` - which expands the macro again:

 - on Scala 2 (since 0.4.6) an excluded implicit that is imported or defined locally at the expansion site is excluded
   from those nested searches too: Hearth searches in a scope where its name is bound to a value that is not implicit,
   and the compiler skips an imported implicit whose name no longer refers to it. One that comes from an implicit scope
   (a companion object) is still a candidate of the nested searches
 - on Scala 3 an excluded implicit is still a candidate of the nested searches (a macro cannot change the scope of
   `Implicits.search`). A self-excluding auto-derivation imported by the user can then be expanded again for a
   dependency (in the cases we tested that nesting ended, as the nested expansion's own search failed)

`Expr.summoning[A].ignoring(...).hidingIgnoredInNestedSearches(false)` (since 0.4.8, see
[below](#configured-summoning)) keeps the compilers' own semantics on both versions: the ignored implicits are not used
as the candidate for the searched type, but the searches for a candidate's implicit parameters can use them, also when
they are imported at the expansion site (on Scala 2 `summonImplicitIgnoring` hides those). Use it when your macro takes
part in those nested searches on purpose - e.g. an imported auto-derivation that only records what a user's generic
instance needs, so that the user's instance is still found and used.

**An implicit that only the macro uses is unused to `-Wunused`**: when a macro summons an implicit only to decide
something - e.g. a marker allowing it to derive a type - and the found expression is not in the generated code,
`-Wunused` reports the definition that brings it into scope as unused: a local or private `implicit val`/`given` on
both Scala 2 and Scala 3, and on Scala 3 also an import (Scala 2 counts the macro's implicit search as a use of an
import). A `-Werror` build then fails, and a tool removing unused definitions changes what the macro does. Reference the
found expression from the generated code:

```scala
// marker: Expr[AllowDerivation] found by Expr.summonImplicit, result: Expr[A] - the generated code
Expr.quote {
  val _ = Expr.splice(marker)
  Expr.splice(result)
}
```

**Why a search failed** (since 0.4.6): `SummoningResult.reason: Option[String]` is the compiler's explanation of a
failed search (`None` for `Found`), and `isCandidateMacroFailure` tells whether it failed because the macro of a
candidate threw an exception during its expansion. A derivation should then fail with the `reason` instead of deriving
the type some other way, which would silently change the result. `candidateMacroFailure` (since 0.4.7) is then the exception that macro threw and its
message, without the stack trace that `reason` includes:

!!! example "Failing on a crashed candidate instead of deriving the type"

    ```scala
    Expr.summonImplicit[Encoder[A]] match {
      case SummoningResult.Found(instance)              => instance
      case failure if failure.isCandidateMacroFailure => Environment.reportErrorAndAbort(failure.candidateMacroFailure.get)
      case _                                            => deriveEncoder[A]
    }
    ```

 - on Scala 3 the reason is the explanation of the failed implicit search (it names the nested instance that was
   missing, e.g. `no implicit values were found that match type Encoder[Item]` when summoning `Encoder[Page[Item]]`),
   and a candidate whose macro threw is reported
 - on Scala 2 the reason is the message of a non-silent `implicitly[A]` (`could not find implicit value for parameter
   e: ...`, or the `@implicitNotFound` text). Computing it repeats the search, so `reason` is computed only when you
   ask for it. A candidate whose macro throws is reported as `Found` by the silent search, and the compiler reports
   the exception where the found expression is used, so `isCandidateMacroFailure` is always `false` there
 - `toEither`, `fold` and the existing pattern matches are unchanged

**Summoning with extra givens** (since 0.4.6): `Expr.summonImplicitWith[A](givens, excluded*)` searches `A` as if
implicit values of the types `givens` were defined locally - e.g. a user's generic instance that needs an instance the
macro would derive itself:

```scala
case class Item(n: Int)
case class Page[A](items: List[A])
object Page {
  implicit def enc[A](implicit a: Encoder[A]): Encoder[Page[A]] = ... // or a Scala 3 `given ... (using ...)`
}
// summonImplicit[Encoder[Page[Item]]] fails, because there is no Encoder[Item] yet
```

!!! example "Using the user's `Page.enc` with an `Encoder[Item]` derived by the macro"

    ```scala
    Expr.summonImplicitWith[Encoder[Page[Item]]](List(Type.of[Encoder[Item]].as_??)) match {
      case Right(found) =>
        // found.usedGivens - indices (in givens) of the givens the instance uses; found.usedGivenTypes - their types
        found.build(found.usedGivens.map(_ => deriveEncoder[Item].as_??))
      case Left(failure) => // a failed SummoningResult (never Found), with its reason
    }
    ```

The values of the givens are only needed after the search, so a macro can build only the ones that are used. The built
expression defines the used givens as local implicit values and summons `A` again where the code ends up
(`{ implicit val g: Encoder[Item] = ...; implicitly[Encoder[Page[Item]]] }` on Scala 2,
`{ given Encoder[Item] = ...; summonInline[Encoder[Page[Item]]] }` on Scala 3). That second search does not ignore
`excluded`, except that on Scala 2 it hides the excluded implicits imported at the expansion site (see below).

Use it after `summonImplicit` found nothing. Platform differences:

 - on Scala 3 a macro cannot add givens to the context of an implicit search, so `A` is searched with each type `B` of a
   given `F[B]` replaced with `B & Marker` (whose companion provides a placeholder `F[B & Marker]`). Each given has to
   be a type constructor applied to a single type, and it can only be used by an instance whose type mentions `B`
   (`Encoder[Page[Item]]` or `Encoder[List[Page[Item]]]` for an `Encoder[Item]`, but not an unrelated `Encoder[Foo]`
   whose instance happens to need `Encoder[Item]`). Implicit `def`s with an `implicit` clause and `given`s with a
   `using` clause both work, also for covariant type classes. A non-empty `excluded` needs Scala 3.7.0+
 - on Scala 2 a block defining the givens with placeholders is type-checked at the expansion site, so any givens are
   allowed. `excluded` is honoured by rejecting a found instance that refers to an excluded implicit, rather than by
   searching for another candidate. An excluded implicit imported (or defined locally) at the expansion site is hidden
   from the probe and from the built block by binding its name to a value that is not implicit
 - with an auto-derivation imported and excluded, on Scala 3 a dependency of the found instance can still use the
   imported auto-derivation, even instead of a given (see the exclusion caveat above)
 - an instance that needs none of the givens is found with empty `usedGivens` (on Scala 3 only when its type does not
   mention the types of the givens)

#### Configured summoning

`Expr.summoning[A]` (since 0.4.8) is the way to configure an implicit search. Its steps say how to search, and one of
its terminals runs the search and chooses the shape of the result:

| Step / terminal                               | Meaning                                                                                                   |
|-----------------------------------------------|-----------------------------------------------------------------------------------------------------------|
| `.ignoring(untypedMethods*)`                  | do not use these implicits as the candidate for `A` (adds to the ones of the earlier steps) (1)           |
| `.hidingIgnoredInNestedSearches(hiding)`      | `true` (default): as `summonImplicitIgnoring`; `false`: the compilers' own semantics (differs on Scala 2) |
| `.using(config)`                              | takes the settings of a reusable `Expr.SummoningConfig`                                                   |
| `.withGivens(types*)`                         | search as if values of these types were defined locally, as `summonImplicitWith` does                     |
| `.resolve`                                    | `SummoningResult[A]` (after `withGivens`: `Either[SummoningResult[A], ImplicitWithGivens[A]]`)            |
| `.resolveAsOption`                            | `Option[Expr[A]]` (after `withGivens`: `Option[ImplicitWithGivens[A]]`)                                   |
| `.resolveAsEither`                            | `Either[String, Expr[A]]` (after `withGivens`: `Either[String, ImplicitWithGivens[A]]`)                   |

1. A non-empty `ignoring` needs Scala 2.13.17+ / 3.7.0+ where the macro expands, as `summonImplicitIgnoring` does: the
   compilers have no API for it before. On an older compiler (e.g. a library still built with Scala 3.3 LTS used from
   3.3) the terminal throws a `HearthRequirementError` saying which API needs which version. A macro that has to work
   there checks `Environment.currentScalaVersion` and falls back on a search without `ignoring`.

```scala
// the same as Expr.summonImplicit[A].toOption
Expr.summoning[A].resolveAsOption

// the same as Expr.summonImplicitIgnoring[A](ignored*)
Expr.summoning[A].ignoring(ignored*).resolve

// ignored only as the candidate for A itself, as the compilers do it
Expr.summoning[A].ignoring(ignored*).hidingIgnoredInNestedSearches(false).resolveAsOption

// the same as Expr.summonImplicitWith[A](List(Type.of[Encoder[Item]].as_??), ignored*)
Expr.summoning[A].ignoring(ignored*).withGivens(Type.of[Encoder[Item]].as_??).resolve
```

`summonImplicit`, `summonImplicitIgnoring` and `summonImplicitWith` (and `Type[A].summonExpr*`) stay as the simple
forms of the same searches. New settings of an implicit search are added only as steps of `Expr.summoning`.

The builder is typed by `A`, so it cannot be reused for another type. Settings shared by every search of a derivation
(e.g. the library's own auto-derivation to ignore) go to an `Expr.SummoningConfig`, built once and passed to each search
with `.using(config)`:

```scala
// computed once per expansion
lazy val summoningConfig: Expr.SummoningConfig =
  Expr.SummoningConfig.default
    .withIgnored(Type.of[MyAutoDerivation.type].asUntyped.implicitMethods*)
    .withHidingIgnoredInNestedSearches(false)

def summonField[F: Type]: Option[Expr[MyTypeClass[F]]] =
  Expr.summoning[MyTypeClass[F]].using(summoningConfig).resolveAsOption
```

`SummoningConfig.default` ignores nothing and hides the ignored implicits from the nested searches. Its `withX` methods
replace one setting (`withIgnored` replaces the list), while `.using(config)` adds the config's ignored implicits to the
ones of the earlier steps and takes its other settings. Steps after `.using(config)` refine it, and `.config` gives
the settings a builder has collected. Configs compare by their settings.

Builders and configs are immutable values: each step returns a new one, and nothing is searched until a terminal is
called. A builder can be shared (e.g. across `MIO.parTraverse`), and in an `MIO` the search is `MIO(builder.resolve)`.

For a type known only as an `UntypedType`, summon the `Underlying` of its `as_??`:

```scala
import untypedType.as_??.Underlying as T
Expr.summoning[T].resolveAsOption.map(_.asUntyped)
```

!!! warning "A forgotten terminal is silent by default"

    `Expr.summoning[A].ignoring(ignored*)` without `.resolve` (or another terminal) searches nothing, and with the default
    compiler flags nothing reports it - e.g. when the step is the last statement of a method returning `Unit`, or
    inside an `if` without `else`. Enable both `-Wnonunit-statement` and `-Wvalue-discard` in your macro module (with
    `-Werror`, or `-Wconf` turning them into errors): on Scala 2 `-Wnonunit-statement` reports every such case, on
    Scala 3 each flag catches cases the other misses. The same flags also report a dropped step on a config
    (`config.withIgnored(...)` whose result is unused).

**`Expr` operations**:

| Companion method                          | Extension method             | Result type                         | Description                                                                                              |
|-------------------------------------------|------------------------------|-------------------------------------|----------------------------------------------------------------------------------------------------------|
| `Expr.upcast[String, AnyRef](stringExpr)` | `stringExpr.upcast[AnyRef]`  | `Expr[...]`                         | safe upcast to a supertype                                                                               |
| `Expr.suppressUnused[A](expr)`            | `expr.suppressUnused`        | `Expr[Unit]`                        | prevents "unused value" warnings                                                                         |
| `Expr.singletonOf[A]`                     | —                            | `Option[Expr[A]]`                   | returns singleton reference if `A` is a singleton type (see below)                                       |
| `Expr.semiEval[A](expr)`                  | `expr.semiEval`              | `Either[NonEmptyVector[String], A]` | reconstructs a runtime value from expression AST using reflection                                        |
| `Expr.semiEval[A](expr, overrides)`       | `expr.semiEval(overrides)`   | `Either[NonEmptyVector[String], A]` | like `semiEval` but with custom per-type evaluation dispatch via `EvalOverride`                          |
| `Expr.semiQuote[A](value)`                | —                            | `Either[String, Expr[A]]`           | converts a runtime value to an expression tree (inverse of `semiEval`)                                   |
| `Expr.semiQuote[A](value, overrides)`     | —                            | `Either[String, Expr[A]]`           | like `semiQuote` but with custom per-type quoting dispatch via `QuoteOverride`                           |
| `Expr.typeOf[A](expr)`                    | `expr.tpe`                   | `Type[A]`                           | extracts the compiler-inferred type of an expression                                                     |
| `Expr.annotated[A, Ann](expr, args)`      | `expr.annotated[Ann](args*)` | `Expr[A]`                           | wraps `expr` in a `val` annotated with `@Ann(args...)` (since 0.4.1)                                     |
| —                                         | `expr.position`              | `Option[Position]`                  | where the expression is in the source (since 0.4.0)                                                      |
| —                                         | `expr.sourceCode`            | `Option[String]`                    | the original source text of the expression (since 0.4.0)                                                 |

!!! warning "Expr.typeOf / expr.tpe returns the compiler-inferred type"

    The returned `Type[A]` may be **narrower** than the declared type parameter `A`. For instance, if `A` is `Any` but
    the expression tree carries `String`, `expr.tpe` returns `Type[String]` (typed as `Type[A]`). Use this only when
    you need the exact type the compiler inferred for the expression — not when you need the declared type parameter.

`Expr.singletonOf[A]` returns the reference to the only value of `A` when `A` is the type of an object (`case object`
or plain `object`), a Java enum value, a Scala 2 `Enumeration` value (`WeekDay.Mon.type`), a stable `val`
(`Config.default.type`) or a Scala 3 parameterless enum case; for any other type (including literal types like `1024`,
which have no reference to point to) it returns `None`. The reference is typed with `A` itself, so it can be used
where `A` is expected without a cast, and `expr.tpe =:= Type[A]` holds (before Hearth 0.4.8 on Scala 2 a reference to
an `Enumeration` value or a `val` was typed with the declared type of the `val`, e.g. `WeekDay.Value`, and on Scala 3
the type of a Java enum constant listed by `directChildren` was not `=:=` to the type of the reference to it).

`expr.annotated[Ann](args*)` generates the equivalent of `{ @Ann(args...) val fresh: A = expr; fresh }`. It takes the
annotation *type* (and its constructor arguments as `UntypedExpr`s), so it also works for Java annotations, which
cannot be created in expression position. Use it e.g. to silence warnings in generated code with an annotation your
user configured:

```scala
expr.annotated[scala.annotation.nowarn]()                         // @nowarn
expr.annotated[scala.annotation.nowarn](Expr("msg").asUntyped)    // @nowarn("msg")
expr.annotated[java.lang.SuppressWarnings](                       // @SuppressWarnings(Array("..."))
  Expr.quote(scala.Array("org.wartremover.warts.All")).asUntyped
)
```

The `val` has the type `A`, so singleton and literal types are kept (`Expr[1024]` stays a `1024`, not an `Int`); on
Scala 2 before Hearth 0.4.8 the `val` had no type and the compiler widened them.

On Scala 2 the annotation has the position of the macro call, so the result can also be typed inside the macro (e.g.
with `c.typecheck`). Before Hearth 0.4.8 it had no position, and a second such `@nowarn` in a file crashed scalac with
`Position.point on NoPosition`.

`expr.sourceCode` (also available as `pos.sourceCode` on any [`Position`](#position)) returns the code as the user wrote it,
which is handy for assert-like macros that show the failing (sub)expression. It is `None` for synthetic positions that
don't point at real source code; then `expr.plainPrint` can be used as a fallback.

### `Expr.semiEval`

`semiEval` reconstructs a runtime value from a macro expression AST by recursively decomposing the tree and replaying
operations using JVM runtime reflection. It is a limited alternative to Scala 2's `eval` (which was never ported to
Scala 3 by design).

It handles:

- **Literals** — `42`, `"hello"`, `true`, etc.
- **Primitive operators** — `+`, `-`, `*`, `/`, `%`, comparisons, bitwise ops, unary ops on numeric types
- **Singleton objects** — `None`, `Nil`, or any `object` on the classpath
- **Java static fields and enum constants** — `java.math.RoundingMode.FLOOR`, `java.io.File.separator`, also qualified
  and nested in other expressions (e.g. in an annotation's arguments)
- **Companion object members** — `MyConfig.default` (val), `MyConfig.create(42)` (def), including chained access like `MyConfig.default.value`
- **Constructor calls** — `new Foo(arg1, arg2)` where all arguments are also semi-evaluable
- **Method calls** — `obj.method(args)` where the receiver and all arguments are semi-evaluable, including varargs and overloaded methods,
  and methods added by implicit value classes (`StringOps`, `RichInt`, `ArrayOps`), also when the underlying type has
  a method with the same name (`s.split('.')` calls `StringOps.split(Char)`, not `String.split(String)`)
- **Blocks with val definitions** — `{ val x = 1; x + 2 }`, including compiler-generated blocks from implicit resolution
- **Named and default arguments** — `MyConfig(enabled = true)`
- **String interpolation** — `s"code-${200}"` and `raw"..."` (Scala 2 rewrites them before the macro sees them, Scala 3
  keeps `StringContext(...).s(...)`, which `semiEval` interprets)
- **`if` and `match`** — `if`/`else`, and `match` with literal patterns (`case "a"`), type patterns (`case i: Int`),
  wildcards and binders (`case other`), alternatives (`case 'a' | 'e'`), stable identifiers (`case None`) and guards.
  Extractor patterns (`case Some(x)`, case class patterns) are not supported. `&&` and `||` evaluate their right
  operand only when needed, as at runtime (so `s.nonEmpty && s.head == 'a'` works for an empty `s`)
- **Local definitions outside the evaluated tree** — a reference to an immutable local `val`, a local `lazy val`, a
  local `implicit val` or (Scala 3) a local `given` alias defined before the expansion is replaced with its right-hand
  side. On Scala 3 this includes the proxy vals that bind the non-`inline` arguments (and the receiver of an extension
  method) of an `inline` method, so `derived[A](using MyConfig(enabled = true))` is evaluable when `derived` is
  `inline`. A definition that refers to itself is reported instead of evaluated. On Scala 2 the enclosing block is
  still being type-checked, so a right-hand side that is not typed yet is type-checked again at the expansion (where
  the same names are visible, unless a later definition shadows one of them). A reference that cannot be evaluated
  says why (a `var`, a parameter of the enclosing method, a local method, ...)
- **Definitions compiled together with the expansion, when their tree is available** — see
  [below](#definitions-compiled-together-with-the-macro-expansion)
- **Lambdas** (any arity) — `(x: Int) => x + 1`, including eta-expanded method references; uses `FunctionN` for arity 0–22 and `FunctionXXL` beyond that on Scala 3
- **`PartialFunction` literals** (since 0.4.8) — `{ case "firstName" => "given" }` typed as a `PartialFunction`
  evaluates to a `PartialFunction` whose `isDefinedAt` is true only where a case (with its guard) matches, so
  `applyOrElse`, `lift` and `orElse` work as at runtime. The cases follow the rules of `match` above; a literal with an
  extractor pattern is refused. A function literal typed as a `PartialFunction` (`n => n * 2`) is defined everywhere
- **Eta-expanded methods as function arguments** — `config.withMapper(MyUtils.transform)` where a `def` is auto-converted to a function value
- **Nested combinations** of the above — `Some(List(1, 2, 3).size)`, `2 + "foo".length`, etc.
- **Inherited members** — methods and vals defined on a parent class but accessed via a module singleton, also through
  an unqualified reference as an implicit search or an import inserts it (e.g., `wrapString`, which `Predef` inherits
  from `LowPriorityImplicits`, or a member of an imported object or a package object). The member is called on the
  module that the reference names, even when several modules extend the same parent

It cannot handle:

- **Definitions** — `def`s and class/trait/object definitions inside the evaluated tree (`val`s, `lazy val`s and `var`s
  of a block are evaluated in order)
- **Extractor patterns** — `case Some(x)`, `case Point(x, y)` and other patterns calling an `unapply`
- **Lambdas whose body it cannot evaluate** — a lambda is only run when the function is applied, so instead of
  returning a function that would fail later, `semiEval` fails for a lambda (or a `PartialFunction` literal) using an
  extractor pattern, loops, `try`, `return`, assignments or local definitions
- **Lambdas with arity > 22** on Scala 2 (Scala 3 supports any arity via `FunctionXXL`)
- **`var`s** — the value read at compile time is not the value the `var` would have at runtime
- **Members of the module being compiled**, except as described [below](#definitions-compiled-together-with-the-macro-expansion)

When evaluation fails, it returns `Left` with all the reasons (a `NonEmptyVector[String]`). This includes the
compiler failing while `semiEval` inspects a tree (e.g. a `CyclicReference` when the macro expands inside the
right-hand side of a `val` whose type is still being inferred): `semiEval` does not throw.

A function returned by `semiEval` evaluates its body when it is applied. If the body cannot be evaluated then, the
function throws an unchecked exception whose message lists the reasons.

#### Definitions compiled together with the macro expansion

Classes and objects compiled together with the code expanding the macro cannot be loaded by reflection, so a
reference to their members is refused - even when an earlier incremental compilation left their class files behind,
so that a clean and an incremental build give the same result. There are two exceptions:

- a `final val` without a type ascription (`final val pattern = "^[a-z]+$"`): its type is a literal type, so its value
  is taken from the type, both for `Module.pattern` and for `ValueOf[Module.pattern.type]` (e.g. summoned by a type
  class instance for a literal type);
- a `val`, `lazy val`, `given`/`implicit val` of an `object` (also a top-level one), or a default value of a parameter
  (e.g. `Option[Int] = Some(3)` of a case class, which `Parameter.defaultValue` calls), whose **tree is available**:
  `semiEval` evaluates its right-hand side instead (following references to other such definitions, and reporting a
  definition that refers to itself). The tree is available:
    - on Scala 3, when the code defining it is compiled with `-Yretain-trees` (`scalacOptions += "-Yretain-trees"`);
      the compiler then keeps the trees of members, also of classes loaded from an earlier compilation;
    - on Scala 2, when the compiler has already type-checked the right-hand side, in the same compilation run. Scala 2
      keeps no trees of classes compiled earlier, and type-checks files one after another, in the order the build tool
      passes them (sbt: sorted by path). So:
        - a definition in a file that the compiler finished type-checking earlier in the run is always used;
        - in the same file, or in a file type-checked later, the right-hand side is used only when it was type-checked
          in place before the expansion, which happens for a simple right-hand side such as a literal
          (`val pattern = "^[a-z]+$"`) when its definition was type-checked before the macro call in the same file, or
          when it has no type ascription - the compiler type-checks it to infer the type of the `val` as soon as
          something refers to it, also from a later file. A right-hand side the compiler rewrites while type-checking
          it (e.g. `List("a", "b").mkString`, with its inserted type arguments) is refused there, and so is any
          definition with a type ascription (`val pattern: String = "^[a-z]+$"`) that has not been type-checked yet
          (typing it out of order at the expansion would be unsafe);
        - a definition in a file that an incremental compilation did not recompile is refused.

      So the same code can compile on Scala 2 and fail on Scala 3 (without `-Yretain-trees`): a library validating a
      value at compile time may want to tell its users to keep such values in a dependency, or in `final val`s
      without a type ascription.

  Members of a class instance are never followed, since their right-hand side may depend on the instance.

  Incremental compilation (Zinc) does not record that the expansion depends on the right-hand side of a non-`inline`
  definition, so after changing only that right-hand side the code expanded with the old value may not be
  recompiled. Prefer an `inline` definition (`inline given`, `inline val`), which the macro sees as its right-hand
  side and Zinc tracks, or a definition in a dependency, when the value matters for correctness.

!!! example "Evaluating definitions of the module being compiled (Scala 3, `-Yretain-trees`)"

    ```scala
    // file: src/main/scala/example/Describe.scala - part of semiEval with retained trees example
    //> using scala {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    //> using options -Yretain-trees
    package example

    import scala.quoted.*

    class Describe(q: Quotes) extends hearth.MacroCommonsScala3(using q) {

      def describeImpl[A: Type](expr: Expr[A]): Expr[String] = Expr(expr.semiEval match {
        case Right(value) => s"evaluated: $value"
        case Left(errors) => s"refused: ${errors.mkString(", ")}"
      })
    }
    object Describe {
      inline def describe[A](inline expr: A): String = ${ describeImpl('expr) }
      private def describeImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[String] =
        new Describe(q).describeImpl(expr)
    }
    ```

    ```scala
    // file: src/test/scala/example/DescribeSpec.scala - part of semiEval with retained trees example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}
    package example

    // compiled together with the code expanding the macro
    object Settings {
      val prefix: String = "user_"
      given naming: (String => String) = name => prefix + name
      def runtimeOnly(name: String): String = name
    }

    final class DescribeSpec extends munit.FunSuite {

      test("a val of an object compiled together with the expansion is evaluated from its tree") {
        assertEquals(Describe.describe(Settings.prefix + "name"), "evaluated: user_name")
      }

      test("a given of such an object is evaluated from its tree too") {
        assertEquals(Describe.describe(Settings.naming("name")), "evaluated: user_name")
      }

      test("a method of such an object is still refused") {
        assert(Describe.describe(Settings.runtimeOnly("name")).startsWith("refused: Cannot semi-evaluate runtimeOnly"))
      }
    }
    ```

#### `semiEval` with overrides

`Expr.semiEval(expr, overrides)` accepts an `overrides: UntypedType => Existential[EvalOverride]` function that
provides custom evaluation logic for specific types. Before evaluating a sub-expression, `semiEval` checks if the
expression's widened type has an override. If the override returns `Some(f)`, `f` is called instead of the default
evaluation. If `None`, default evaluation proceeds.

```scala
type EvalOverride[A] = Option[Expr[A] => Either[String, A]]
```

#### `semiQuote`

`Expr.semiQuote[A: Type](value)` is the inverse of `semiEval` — it converts a runtime value to an expression tree
at macro time. It handles built-in types (primitives, `String`, `BigInt`, `BigDecimal`, `Data`), singletons, case
classes (via `Product.productElement` + `CaseClass.construct`), and sealed traits/enums (singleton children are matched by value, other children by the value's runtime class).

`Expr.semiQuote(value, overrides)` accepts `overrides: UntypedType => Existential[QuoteOverride]` for custom quoting
of specific types.

```scala
type QuoteOverride[A] = Option[A => Either[String, Expr[A]]]
```

!!! example "Compile-time even number validation"

    This example shows a macro that uses `semiEval` to evaluate an arithmetic expression at compile time
    and fails compilation if the result is not an even number.

    ```scala
    // file: src/main/scala/example/EvenMacro.scala - part of semiEval example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    package example

    trait EvenMacro { this: hearth.MacroCommons =>

      def requireEvenImpl(expr: Expr[Int]): Expr[Int] = {
        expr.semiEval match {
          case Right(value) =>
            if (value % 2 == 0) expr
            else Environment.reportErrorAndAbort(
              s"Expected an even number, got $value"
            )
          case Left(errors) =>
            Environment.reportErrorAndAbort(
              s"Cannot evaluate expression at compile time: ${errors.mkString(", ")}"
            )
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/Even.scala - part of semiEval example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3
    package example

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    class Even(val c: blackbox.Context) extends hearth.MacroCommonsScala2 with EvenMacro {
      def requireEvenMacro(expr: c.Expr[Int]): c.Expr[Int] = requireEvenImpl(expr)
    }
    object Even {
      def requireEven(expr: Int): Int = macro Even.requireEvenMacro
    }
    ```

    ```scala
    // file: src/main/scala-3/example/Even.scala - part of semiEval example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    package example

    import scala.quoted.*

    class Even(q: Quotes) extends hearth.MacroCommonsScala3(using q), EvenMacro
    object Even {
      inline def requireEven(inline expr: Int): Int = ${ requireEvenImpl('expr) }
      private def requireEvenImpl(expr: Expr[Int])(using q: Quotes): Expr[Int] =
        new Even(q).requireEvenImpl(expr)
    }
    ```

    ```scala
    // file: src/test/scala/example/EvenSpec.scala - part of semiEval example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}
    package example

    final class EvenSpec extends munit.FunSuite {

      test("accepts even literal") {
        assertEquals(Even.requireEven(42), 42)
      }

      test("accepts even arithmetic expression") {
        assertEquals(Even.requireEven(2 + 2), 4)
      }

      test("accepts compound expression") {
        assertEquals(Even.requireEven((3 + 1) * 2), 8)
      }

      test("evaluates method calls in expressions") {
        assertEquals(Even.requireEven(1 + "foo".length + 2), 6)
      }

      test("rejects odd number at compile time") {
        val errors = compileErrors("Even.requireEven(3)")
        assert(errors.contains("Expected an even number, got 3"))
      }

      test("rejects odd arithmetic expression at compile time") {
        val errors = compileErrors("Even.requireEven(2 + 1)")
        assert(errors.contains("Expected an even number, got 3"))
      }
    }
    ```

### `ExprCodec`

`ExprCodec[A]` generalizes over Scala 2's `Lifting`/`Unliftable` and Scala 3's `ToExpr`/`FromExpr`, allowing bidirectional conversion between values and expressions:

!!! example "`ExprCodec`'s `apply` and `unapply`"

    ```scala
    // Creating expressions from values (lifting)
    val intExpr: Expr[Int] = Expr(42)
    val listExpr: Expr[List[Int]] = Expr(List(1, 2, 3))
    val mapExpr: Expr[Map[String, Int]] = Expr(Map("a" -> 1, "b" -> 2))

    // Extracting values from expressions (unlifting)
    Expr.unapply(intExpr)   // Some(42)
    intExpr.value           // Some(42)
    ```

Built-in codecs exist for:

**Bidirectional** (`toExpr` + `fromExpr`):

- Primitives: `Null`, `Unit`, `Boolean`, `Byte`, `Short`, `Int`, `Long`, `Float`, `Double`, `Char`, `String`
- Numeric: `BigInt`, `BigDecimal`
- Special: `Class[A]`, `ClassTag[A]`, `StringContext`
- Collections: `Array[A]`, `IArray[A]` _(Scala 3 only)_, `Seq[A]`, `List[A]`, `Nil.type`, `Vector[A]`, `Map[K,V]`, `Set[A]`
- Options: `Option[A]`, `Some[A]`, `None.type`
- Either: `Either[L,R]`, `Left[L,R]`, `Right[L,R]`

**Hearth internals** (bidirectional):

- `data.Data`, `HearthVersion`, `JDKVersion`, `ScalaVersion`, `LanguageVersion`, `Platform`

#### Deriving `ExprCodec` for custom types

For case classes, sealed traits, and singletons, `ExprCodec.derived[A]` derives a codec semi-automatically:

!!! example "Deriving `ExprCodec`"

    ```scala
    // Inside your macro (which extends MacroCommons):
    case class Config(host: String, port: Int)

    val codec: ExprCodec[Config] = ExprCodec.derived[Config]

    // Use it to lift and unlift Config values:
    val expr: Expr[Config] = codec.toExpr(Config("localhost", 8080))
    val value: Option[Config] = codec.fromExpr(expr) // Some(Config("localhost", 8080))
    ```

Derivation supports:

- **Case classes** — fields are quoted via `semiQuote` (built-in for primitives, recursively handled for user types), constructed via `CaseClass.construct`
- **Sealed traits / enums** — runtime dispatch to the child type's codec, with automatic upcast
- **Singletons** (case objects) — lifted directly via `SingletonValue.singletonExpr`
- **Nested types** — handled recursively by `semiQuote` (e.g., a case class containing another case class)
- **Implicit ExprCodec instances** — during derivation, the type is traversed and `ExprCodec[F]` is summoned from implicit scope for each nested type. Found instances are used as overrides in `semiEval`/`semiQuote`, so user-defined codecs are respected. The search happens in the implicit scope of the code expanding the macro (e.g. companion objects), so an `implicit val` declared inside your macro implementation is not seen - pass such codecs as `EvalOverride`/`QuoteOverride` to `semiEval`/`semiQuote` instead

`toExpr` uses `semiQuote` with override maps built from implicit scope. `fromExpr` uses `semiEval` with matching overrides — it evaluates constructor calls, method invocations, and literals at macro time via reflection.

### `VarArgs`

Imagine you need to implement a macro with the following signature:

```scala
def someMethod(args: String*): Unit
```

Once you start implementing it, you will find out that:

 * on Scala 2 you would have to expect `Seq[Expr[String]]`
 * but on Scala 3 you would have to pass `Expr[Seq[String]]`

If you want to keep one version of the code for both implementations, you have to add adapters
that convert variadic arguments into the same representation.

`VarArgs` allows cross-platform handling of variadic arguments (Scala 2 uses `Seq[Expr[A]]`, Scala 3 uses `Expr[Seq[A]]`):

!!! example "How `VarArgs` are used"

    ```scala
    // file: src/main/scala/example/VarArgsMacro.scala - part of VarArgs example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait VarArgsMacro { this: hearth.MacroCommons =>

      def myMacro[A: Type](args: VarArgs[A]): Expr[Unit] = {
        // VarArgs allow converting to some collection of Expr[A], here: List[Expr[A]]
        // regardless of whether it was the Scala 2 or Scala 3 variadic argument representation.
        val exprs: List[Expr[A]] = args.toList

        Environment.reportInfo(
          // work with individual expressions
          exprs.map(_.prettyPrint).mkString("\n")
        )

        Expr.quote { () }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/VarArgsMacroImpl.scala - part of VarArgs example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3
    
    import hearth.MacroCommonsScala2

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      // Scala 2 macro-method - A* becomes Seq[Expr[A]]
      def method[A](args: A*): Unit = macro VarArgsMacroImpl.myMacroImpl[A]
    }

    // Scala 2 adapter
    class VarArgsMacroImpl(val c: blackbox.Context) extends MacroCommonsScala2 with VarArgsMacro {

      def myMacroImpl[A: c.WeakTypeTag](args: c.Expr[A]*): c.Expr[Unit] =
        myMacro[A](args)
    }
    ```

    ```scala
    // file: src/main/scala-3/example/VarArgsMacroImpl.scala - part of VarArgs example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    
    import hearth.MacroCommonsScala3

    import scala.quoted.*

    object Example {
      // Scala 3 inline def - A* becomes Expr[Seq[A]]
      inline def method[A](inline args: A*): Unit = ${ VarArgsMacroImpl.myMacroImpl('{ args }) }
    }

    // Scala 3 adapter
    class VarArgsMacroImpl(q: Quotes) extends MacroCommonsScala3(using q), VarArgsMacro
    object VarArgsMacroImpl {

      def myMacroImpl[A: Type](args: Expr[Seq[A]])(using q: Quotes): Expr[Unit] =
        new VarArgsMacroImpl(q).myMacro[A](args)
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of VarArgs example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.method should work") {
        Example.method("a", "b" + "c", s"d ${1}, ${2}, ${3}")
      }
    }
    ```

`toList` (as well as `toIterable`, `toSeq`, `toVector` and `to(factory)`) can only split the arguments into
individual expressions when they were written out (`method(a, b, c)`). When the user passes an existing sequence
(`method(xs*)`, or `method(xs: _*)` on Scala 2) its elements are only known at runtime: Scala 3 would give you no
expressions at all (as if no arguments were passed) and Scala 2 a single expression of type `Seq[A]`.
`toIterableOption` (since 0.4.4) lets you tell these cases apart:

```scala
args.toIterableOption match {
  case Some(exprs) => // written out (also `method()`): one Expr[A] per argument
  case None        => // `method(xs*)`: handle the sequence as a whole (or report an error)
}
```

`asSeqExpr` (since 0.4.8) gives all the arguments as one `Expr[Seq[A]]` in both cases, e.g. to pass them on to a
runtime method that takes a `Seq`:

```scala
Expr.quote { registry.registerAll(Expr.splice(args.asSeqExpr)) }
```

If you want to pass variadic arguments into AST, you can use `VarArgs.apply` or `VarArgs.from`, combined with `Expr.splice`:

```scala
implicit val intType: Type[Int] = ...
Expr.quote {
  // Notice `*` after Expr.splice(...)
  List(Expr.splice(VarArgs(Expr(1), Expr(2)))*)
  // On Scala 2 without -Xsource:3, it would be:
  // List(Expr.splice(VarArgs(Expr(1), Expr(2))): _*)
}
```

!!! tip "This is how to build a collection from a `List[Expr[A]]`"

    `VarArgs.from(exprs)` works with any variadic factory (`List`, `Vector`, `Set`, `Json.obj`, ...). Prefer it to folding
    the expressions with `::`, which nests the generated code once per element and makes wide types fail to compile - see
    [the warning in Cross Quotes](cross-quotes.md#limitations).

### `FreshName`

`FreshName` describes a strategy for generating fresh variable names to avoid clashes, used, e.g., by [`MatchCase`](#matchcase)es,
[`ValDefs`](#valdefs), [`ValDefBuilder`](#valdefbuilder)s, [`ValDefsCache`](#valdefscache) and [`LambdaBuilder`](#lambdabuilder)s.

When we need to generate a new `val`/`var`/`lazy val`/`def`/`case` binding, we cannot safely use just any string as a name;
we have to make sure there will be no name conflict. With `FreshName` we can tell the utilities
that create them which strategy we prefer:

| Syntax                         | Example               | Description                                                     |
|--------------------------------|-----------------------|-----------------------------------------------------------------|
| `FreshName.FromType`           | `string$macro$1`      | use lowercased simple name of the type as a fresh name prefix   |
| `FreshName.FromExpr`           | `sthtostring$macro$1` | use printed expr as a fresh name prefix (if available)          |
| `FreshName.FromPrefix("name")` | `name$macro$1`        | use provided name as a fresh name prefix                        |
| `"name"`                       | `name$macro$1`        | when implicit conversions are enabled, turns string into prefix |

### `MatchCase`

If you know the type of the expression that you would pattern match on, and all the cases upfront, things are simple:

```scala
val eitherExpr: Expr[Either[String, Int]] = ...

def rightCase(right: Expr[String]): Expr[Result]
def leftCase(left: Expr[Int]): Expr[Result]

Expr.quote {
  Expr.splice(eitherExpr) match {
    case Right(int) => Expr.splice { rightCase(Expr.quote(int)) }
    case Left(string) => Expr.splice { leftCase(Expr.quote(string)) }
  }
}
```

But what if:

 - the type is only resolved during the macro expansion?
 - and cases are figured out during the macro expansion as well?
 - maybe with some error handling (`Either[Error, Expr[Result]]`), where you would like to aggregate them
   (then direct style won't be enough)?

Then we would have to build that expression programmatically with `MatchCase`.

!!! example "How `MatchCase`es are used"

    ```scala
    // file: src/main/scala/example/MatchCaseMacro.scala - part of MatchCase example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import hearth.fp.syntax.* // for map syntax on MatchCase

    trait MatchCaseMacro { this: hearth.MacroCommons =>

      val either = Type.Ctor2.of[Either]
      val left   = Type.Ctor2.of[Left]
      val right  = Type.Ctor2.of[Right]
      val unit   = Type.of[Unit]

      def makeMatch[L: Type, R: Type](either: Expr[Either[L, R]]): Expr[Unit] = {
        // Types required to make .matchOn work
        implicit val eitherType: Type[Either[L, R]] = this.either[L, R]
        implicit val leftType: Type[Left[L, R]]     = left[L, R]
        implicit val rightType: Type[Right[L, R]]   = right[L, R]
        implicit val unitType: Type[Unit]           = unit
        
        // either match {
        either.matchOn[Unit](
          // case l: Left[L, R] =>
          MatchCase.typeMatch[Left[L, R]]("l").map { l =>
            Expr.quote { println(s"left value ${ Expr.splice(l) }") }
          },
          // case r: Right[L, R] =>
          MatchCase.typeMatch[Right[L, R]]("r").map { r =>
            Expr.quote { println(s"right value ${ Expr.splice(r) }") }
          }
        )
        // }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/MatchCaseMacroImpl.scala - part of MatchCase example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3
    
    import hearth.MacroCommonsScala2

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def makeMatch[L, R](either: Either[L, R]): Unit =
        macro MatchCaseMacroImpl.makeMatchImpl[L, R]
    }

    // Scala 2 adapter
    class MatchCaseMacroImpl(val c: blackbox.Context) extends MacroCommonsScala2 with MatchCaseMacro{

      def makeMatchImpl[L: c.WeakTypeTag, R: c.WeakTypeTag](
        either: c.Expr[Either[L, R]]
      ): c.Expr[Unit] =
        makeMatch[L, R](either)
    }
    ```

    ```scala
    // file: src/main/scala-3/example/MatchCaseMacroImpl.scala - part of MatchCase example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import hearth.MacroCommonsScala3

    import scala.quoted.*

    object Example {
      // Scala 3 inline def - A* becomes Expr[Seq[A]]
      inline def makeMatch[L, R](inline either: Either[L, R]): Unit =
        ${ MatchCaseMacroImpl.makeMatchImpl('{ either }) }
    }

    // Scala 3 adapter
    class MatchCaseMacroImpl(q: Quotes) extends MacroCommonsScala3(using q), MatchCaseMacro
    object MatchCaseMacroImpl {

      def makeMatchImpl[L: Type, R: Type](
        either: Expr[Either[L, R]]
      )(using q: Quotes): Expr[Unit] =
        new MatchCaseMacroImpl(q).makeMatch[L, R](either)
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of MatchCase example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.method should work") {
        Example.makeMatch(Left("string"): Either[String, Int])
        // expected output:
        // left value Left(string)

        Example.makeMatch(Right(2586): Either[String, Int])
        // expected output:
        // right value Right(2586)
      }
    }
    ```

!!! tip "`matchOn` and `MatchCase` are not needed if you can make the whole `match` at once inside (cross) quotes. Only if you have to construct the `case`s (e.g. types are being resolved, they're not known during the compilation of a macro) you have to use it as a `match`-builder."

#### `MatchCase.anyOf`

`MatchCase.anyOf[A](alternatives)` (since 0.4.7) matches when any of the passed cases would:
`case x @ (_: Foo | _: Bar) => ...`. `A` is the type of the matched value. For the subtypes of a sealed type or an enum
use [`Enum.Cases`](#nested-sealed-types-and-grouped-cases) instead, which also takes care of the order of cases.

#### `MatchCase.eqValue`

While `MatchCase.typeMatch[A]` generates `case x: A => ...`, `MatchCase.eqValue[A](expr)` matches by value equality
against a known expression. The generated pattern is optimized where possible:

| Expression kind                              | Generated pattern            |
|----------------------------------------------|------------------------------|
| Literal (`Expr(42)`, `Expr("hello")`)        | `case x @ 42 => ...`         |
| Case object / module reference               | `case x @ SomeObject => ...` |
| Scala 3 parameterless enum case or Java enum | `case x @ EnumValue => ...`  |
| Other stable reference                       | `case x @ stableRef => ...`  |
| General expression                           | `case x if x == expr => ...` |

This is useful when matching on enum children: `Enum[A].matchOn` automatically uses `eqValue` for children that
are values with erased types (Scala 3 parameterless enum cases, Java enum values), where a type-based `typeMatch`
would not be specific enough. `Expr.singletonOf[A]` can be used to obtain the singleton reference for such types.

!!! example "How `MatchCase.eqValue` is used"

    ```scala
    // file: src/main/scala/example/EqValueMacro.scala - part of EqValue example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import hearth.fp.syntax.* // for map syntax on MatchCase

    trait EqValueMacro { this: hearth.MacroCommons =>

      val string = Type.of[String]

      def matchByValue[A: Type](expr: Expr[A], expected: Expr[A]): Expr[String] = {
        implicit val stringType: Type[String] = string

        // match expr against expected value
        expr.matchOn[String](
          // case x @ <expected> =>  or  case x if x == <expected> =>
          MatchCase.eqValue[A](expected, "matched").map { _ =>
            Expr("matched!")
          },
          // case x: A =>
          MatchCase.typeMatch[A]("other").map { other =>
            Expr.quote { s"got something else: ${ Expr.splice(other) }" }
          }
        )
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/EqValueMacroImpl.scala - part of EqValue example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3
    
    import hearth.MacroCommonsScala2

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object EqValueExample {
      def matchByValue[A](expr: A, expected: A): String =
        macro EqValueMacroImpl.matchByValueImpl[A]
    }

    // Scala 2 adapter
    class EqValueMacroImpl(val c: blackbox.Context)
        extends MacroCommonsScala2 with EqValueMacro {

      def matchByValueImpl[A: c.WeakTypeTag](
        expr: c.Expr[A], expected: c.Expr[A]
      ): c.Expr[String] =
        matchByValue[A](expr, expected)
    }
    ```

    ```scala
    // file: src/main/scala-3/example/EqValueMacroImpl.scala - part of EqValue example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}
    
    import hearth.MacroCommonsScala3

    import scala.quoted.*

    object EqValueExample {
      inline def matchByValue[A](inline expr: A, inline expected: A): String =
        ${ EqValueMacroImpl.matchByValueImpl[A]('expr, 'expected) }
    }

    // Scala 3 adapter
    class EqValueMacroImpl(q: Quotes) extends MacroCommonsScala3(using q), EqValueMacro
    object EqValueMacroImpl {

      def matchByValueImpl[A: Type](
        expr: Expr[A], expected: Expr[A]
      )(using q: Quotes): Expr[String] =
        new EqValueMacroImpl(q).matchByValue[A](expr, expected)
    }
    ```

    ```scala
    // file: src/test/scala/example/EqValueSpec.scala - part of EqValue example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class EqValueSpec extends munit.FunSuite {

      test("EqValueExample.matchByValue should match equal values") {
        assertEquals(EqValueExample.matchByValue(42, 42), "matched!")
      }

      test("EqValueExample.matchByValue should not match different values") {
        assertEquals(EqValueExample.matchByValue(42, 99), "got something else: 42")
      }
    }
    ```

!!! warning "`DirectStyle[MatchCase]` requires an explicit import"

    `MatchCase` wraps exactly one metadata (name + expression) alongside the value. This means `runSafe` **must** be
    called exactly once inside `scoped` — calling it zero times will throw an error, and calling it more than once
    will silently discard metadata from earlier calls. Because of these constraints, the `DirectStyle[MatchCase]`
    implicit requires an explicit import:

    ```scala
    import MatchCase.unsafe.*

    val result: MatchCase[Expr[B]] = DirectStyle[MatchCase].scoped { runSafe =>
      runSafe(MatchCase.typeMatch[A]("x"))
      // ...
    }
    ```

### Code for many cases or items (since 0.4.8)

Folding an expression once per subtype, field or element (`cases.foldRight(default)(...)` building `if ... else ...`,
`items.foldRight(Nil)(... :: ...)`) nests the tree once per step. A few hundred steps overflow the compiler's stack
(also on Scala 2 and on 3.3), Scala 3.10 rejects such code with `Recursion limit exceeded` (`-Xmax-fuel`), and a
method with hundreds of branches is over the 8000 bytes that HotSpot JIT-compiles. These builders produce the same
behaviour with bounded depth:

| Method                                                                 | Generates                                                                                                                                             |
|------------------------------------------------------------------------|-------------------------------------------------------------------------------------------------------------------------------------------------------|
| `MatchCase.matchOnValues[K, A](scrutinee, cases, default)` | `scrutinee match { case "a" => ...; case "b" => ...; case _ => default }`: keys that `ExprCodec[K]` reads as literals (`String`, `Int`, `Long`, `Char`, ...) are literal patterns (a switch), other keys are compared in a guard, a repeated literal is dropped (the first case wins); more than 32 cases are split into local `def`s falling through to the next one |
| `Expr.foldRightChunked[X, A](items, last)(link)`       | `items.foldRight(last)(link)` with the chain split into local `def`s of 16 items, each ending with a call of the next one - `16 + n / 16` levels deep; items are tested in order and only as far as needed |
| `Expr.concatLists[A](parts)`                                           | `parts` concatenated as a balanced tree of `:::` (`log2(n)` levels deep), evaluated in order                                                           |

```scala
// decoding an enum by name: one switch, chunks of 32 cases
MatchCase.matchOnValues[String, A](nameExpr, values.map(v => Expr(v.name) -> v.expr), Expr.quote(fail(name)))

// subtypes tested by something else than a name
Expr.foldRightChunked(subtypes, Expr.quote(fail(name))) { (subtype, rest) =>
  Expr.quote(if (Expr.splice(isOf(subtype))) Expr.splice(decode(subtype)) else Expr.splice(rest))
}
```

A block of `Unit` statements (one per field, case, ...) is a chain too - folding it into nested blocks has the same
depth problem, `foldRightChunked` does not:

```scala
// statements: List[Expr[Unit]]
Expr.foldRightChunked(statements, Expr.quote(())) { (statement, rest) =>
  Expr.quote { Expr.splice(statement); Expr.splice(rest) }
}
```

`matchOnValues[K, A]` takes the key's `Type[K]` and `ExprCodec[K]` implicitly. The `ExprCodec` of the built-in keys
(`String`, the primitives, ...) is found in `ExprCodec`'s companion, but in shared code `Type[K]` is an abstract type
that the compiler cannot provide by itself, so the macro defines it as for any other type
(`implicit val StringType: Type[String] = Type.of[String]`) and lets the compiler pass both - passing
the evidence explicitly would require passing all of it (`Type.of[String]`, `Expr.StringExprCodec`, `Type[A]`).

A list with one element per item is one call, `List[A](Expr.splice(VarArgs.from[A](items))*)` (see
[`VarArgs`](#varargs)), which is flat for any number of items.

`link` should use the rest of the chain at most once. The builders bound the depth of the tree, not its size: 400
parts of a `concatLists` or items of a `List(...)` are still one method of that size, so keep each part small (e.g. a
call of a cached `def`, see [`ValDefsCache`](#valdefscache)).

### `ValDefs`

If you know the types and number of `val`/`var`/`lazy val`/`def` upfront, things are simple:

```scala
Expr.quote {
  val definition1 = Expr.splice { ... }
  var definition2 = Expr.splice { ... }
  lazy val definition2 = Expr.splice { ... }
  def definition2 = { ... }
  ... // the code that uses the definitions defined above
}
```

But what if:

 - the types are only resolved during the macro expansion?
 - you don't know how many you will need?
 - maybe you have to compute them with some error handling (`Either[Error, Expr[Result]]`), and you would like to aggregate them (then direct style won't be enough)?

Then we would have to create these definitions programmatically with automatic scope management using `ValDefs`:

!!! example "How `ValDefs` are used"

    ```scala
    // file: src/main/scala/example/ValDefsMacro.scala - part of ValDefs example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import hearth.fp.syntax.*

    trait ValDefsMacro { this: hearth.MacroCommons =>

      private val IntType = Type.of[Int]

      // Use each definition immediately:
      def createAndUse(value: Expr[Int]): Expr[Int] = {
        implicit val intType: Type[Int] = IntType

        // Create a val: { val a = value; a + 1 }
        val valResult = ValDefs.createVal(value, "a").use { (a: Expr[Int]) =>
          Expr.quote(Expr.splice(a) + 1)
        }

        // Create a var: { var b = value; b = b + 1; b * 10 }
        val varResult = ValDefs.createVar(value, "b").use { case (b, set) =>
          Expr.quote {
            Expr.splice(set(Expr.quote(Expr.splice(b) + 1)))
            Expr.splice(b) * 10
          }
        }

        // Create a lazy val: { lazy val c = value; (c + 2) * 100 }
        val lazyResult = ValDefs.createLazy(value, "c").use { (c: Expr[Int]) =>
          Expr.quote((Expr.splice(c) + 2) * 100)
        }

        // Create a def: { def d = value; (d + 3) * 1000 }
        val defResult = ValDefs.createDef(value, "d").use { (d: Expr[Int]) =>
          Expr.quote((Expr.splice(d) + 3) * 1000)
        }

        // Create:
        // { val a = value; a + 1 } +
        //   { var b = value; b = b + 1; b * 10 } +
        //   { lazy val c = value; (c + 2) * 100 } +
        //   { def d = value; (d + 3) * 1000 }
        Expr.quote {
          Expr.splice(valResult) + Expr.splice(varResult) + 
          Expr.splice(lazyResult) + Expr.splice(defResult)
        }
      }

      // Combine definitions into a single scope before using them
      def createCombineThenUse(value: Expr[Int]): Expr[Int] = {
        implicit val intType: Type[Int] = IntType

        // Create a val: val a = value
        // AND create an expr: a + 1
        val valResult = ValDefs.createVal(value, "a").map { (a: Expr[Int]) =>
          Expr.quote(Expr.splice(a) + 1)
        }

        // Create a var: var b = value
        // AND create an expr: b = b + 1; b * 10
        val varResult = ValDefs.createVar(value, "b").map { case (b, set) =>
          Expr.quote {
            Expr.splice(set(Expr.quote(Expr.splice(b) + 1)))
            Expr.splice(b) * 10
          }
        }

        // Create a lazy val: lazy val c = value
        // AND create an expr: (c + 2) * 100
        val lazyResult = ValDefs.createLazy(value, "c").map { (c: Expr[Int]) =>
          Expr.quote((Expr.splice(c) + 2) * 100)
        }

        // Create a def: def d = value
        // AND create an expr: (d + 3) * 1000
        val defResult = ValDefs.createDef(value, "d").map { (d: Expr[Int]) =>
          Expr.quote((Expr.splice(d) + 3) * 1000)
        }

        // Create:
        // {
        //   val a = value
        //   var b = value
        //   lazy val c = value
        //   def d = value
        //   { a + 1 } +
        //     { b = b + 1; b * 10 } +
        //     { (c + 2) * 100 } +
        //     { (d + 3) * 1000 }
        // }
        valResult.tuple(varResult.tuple(lazyResult.tuple(defResult))).use {
          case (valExpr, (varExpr, (lazyExpr, defExpr))) =>
            Expr.quote {
              Expr.splice(valExpr) + Expr.splice(varExpr) + 
              Expr.splice(lazyExpr) + Expr.splice(defExpr)
            }
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/ValDefsMacroImpl.scala - part of ValDefs example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def createAndUse(value: Int): Int = macro ValDefsMacroImpl.createAndUseImpl
      def createCombineThenUse(value: Int): Int =
        macro ValDefsMacroImpl.createCombineThenUseImpl
    }

    // Scala 2 adapter
    class ValDefsMacroImpl(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2 with ValDefsMacro {

      def createAndUseImpl(value: c.Expr[Int]): c.Expr[Int] =
        createAndUse(value)

      def createCombineThenUseImpl(value: c.Expr[Int]): c.Expr[Int] =
        createCombineThenUse(value)
    }
    ```

    ```scala
    // file: src/main/scala-3/example/ValDefsMacroImpl.scala - part of ValDefs example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def createAndUse(inline value: Int): Int =
        ${ ValDefsMacroImpl.createAndUseImpl('value) }
      inline def createCombineThenUse(inline value: Int): Int =
        ${ ValDefsMacroImpl.createCombineThenUseImpl('value) }
    }

    // Scala 3 adapter
    class ValDefsMacroImpl(q: Quotes) extends hearth.MacroCommonsScala3(using q), ValDefsMacro
    object ValDefsMacroImpl {

      def createAndUseImpl(value: Expr[Int])(using q: Quotes): Expr[Int] =
        new ValDefsMacroImpl(q).createAndUse(value)
      def createCombineThenUseImpl(value: Expr[Int])(using q: Quotes): Expr[Int] =
        new ValDefsMacroImpl(q).createCombineThenUse(value)
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of ValDefs example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.createAndUse should work") {
        val result = Example.createAndUse(1)
        // val: 1 + 1 = 2
        // var: (1 + 1) * 10 = 20
        // lazy: (1 + 2) * 100 = 300
        // def: (1 + 3) * 1000 = 4000
        assertEquals(result, 2 + 20 + 300 + 4000)
      }

      test("Example.createCombineThenUse should work") {
        val result = Example.createCombineThenUse(1)
        // val: 1 + 1 = 2
        // var: (1 + 1) * 10 = 20
        // lazy: (1 + 2) * 100 = 300
        // def: (1 + 3) * 1000 = 4000
        assertEquals(result, 2 + 20 + 300 + 4000)
      }
    }
    ```

!!! tip "`ValDefs` utilities are not needed if you can make `var`/`val`/`lazy val`/`def` inside (cross) quotes. Only if you need to use the fresh names they become necessary to avoid the name clashes."

!!! tip "Splicing the same `Expr` more than once copies its whole tree at every use site. If you reference an expression repeatedly (e.g. once per field of a product), bind it with `ValDefs.createVal` first and splice the reference instead - otherwise a wide inline argument can push a single macro expansion over the JVM's 64 KB per-method limit (\"Method too large\")."

!!! tip "`ValDefs` creates `var`/`val`/`lazy val`/`def` when you know their (initial) value upfront. If you need to construct it, use [`ValDefBuilder`](#valdefbuilder)."

!!! info "`DirectStyle[ValDefs]` is available without extra imports"

    `ValDefs` accumulates definitions, so zero `runSafe` calls produce empty definitions and multiple calls correctly
    merge them — matching the behavior of `map2`. The `DirectStyle[ValDefs]` implicit is available globally.

### `ValDefBuilder`

If your use case looks similar to [`ValDefs`](#valdefs) but you cannot provide the initial value immediately,
or your `def` has an arity larger than 0, you may need to use a builder to construct the `ValDefs` before you
can use it.

`ValDefBuilder` allows building definitions (`val`, `var`, `lazy val`, `def`) programmatically with
a support for error aggregation and recursive definitions:

!!! example "How `ValDefBuilder` is used"

    ```scala
    // file: src/main/scala/example/ValDefBuilderMacro.scala - part of ValDefBuilder example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import hearth.fp.syntax.*

    trait ValDefBuilderMacro { this: hearth.MacroCommons =>

      private val IntType = Type.of[Int]

      def buildDefinitions: Expr[Int] = {
        implicit val intType: Type[Int] = IntType

        // Build a val: val x = 1
        val valDef = ValDefBuilder.ofVal[Int]("x").map(_ => Expr.quote(1)).build.close

        // Build a var: var x = 2
        val varDef = ValDefBuilder.ofVar[Int]("x").map(_ => Expr.quote(2)).build.close

        // Build a lazy val: lazy val x = 3
        val lazyDef = ValDefBuilder.ofLazy[Int]("x").map(_ => Expr.quote(3)).build.close

        // Build a def with no parameters: def x() = 0
        val def0 = ValDefBuilder.ofDef0[Int]("x").buildWith(_ => Expr.quote(0)).close

        // Build a def with one parameter: def x(a: Int) = a * 10
        val def1 = ValDefBuilder
          .ofDef1[Int, Int]("x", "a")
          .buildWith { case (_, a) =>
            Expr.quote(Expr.splice(a) * 10)
          }
          .use(_(Expr.quote(1)))

        // Build a def with two parameters: def x(a: Int, b: Int) = (a + b) * 10
        val def2 = ValDefBuilder
          .ofDef2[Int, Int, Int]("x", "a", "b")
          .buildWith { case (_, (a, b)) =>
            Expr.quote((Expr.splice(a) + Expr.splice(b)) * 10)
          }
          .use(_(Expr.quote(1), Expr.quote(2)))

        Expr.quote {
          Expr.splice(valDef) + Expr.splice(varDef) + Expr.splice(lazyDef) +
          Expr.splice(def0) + Expr.splice(def1) + Expr.splice(def2)
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/ValDefBuilderMacroImpl.scala - part of ValDefBuilder example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def buildDefinitions: Int = macro ValDefBuilderMacroImpl.buildDefinitionsImpl
    }

    // Scala 2 adapter
    class ValDefBuilderMacroImpl(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with ValDefBuilderMacro {

      def buildDefinitionsImpl: c.Expr[Int] = buildDefinitions
    }
    ```

    ```scala
    // file: src/main/scala-3/example/ValDefBuilderMacroImpl.scala - part of ValDefBuilder example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def buildDefinitions: Int = ${ ValDefBuilderMacroImpl.buildDefinitionsImpl }
    }

    // Scala 3 adapter
    class ValDefBuilderMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          ValDefBuilderMacro
    object ValDefBuilderMacroImpl {

      def buildDefinitionsImpl(using q: Quotes): Expr[Int] =
        new ValDefBuilderMacroImpl(q).buildDefinitions
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of ValDefBuilder example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.buildDefinitions should work") {
        val result = Example.buildDefinitions
        assertEquals(result, 1 + 2 + 3 + 0 + 10 + 30)
      }
    }
    ```

`def`s are supported up to 22 parameters (`ofDef0` through `ofDef22`).

!!! note "What the builders do to the bodies on Scala 2"

    Since Hearth 0.4.8, on Scala 2 the body of a `def` built by `ValDefBuilder` (or a [`LambdaBuilder`](#lambdabuilder)
    lambda) starts with `val _ = param` for every parameter it does not use, so that `-Wunused:params` does not report
    the generated parameters (your users could not silence those warnings with `@nowarn`). Scala 3 does not report them.

    A typed tree - an argument of your macro (e.g. a lambda written by your user) or a tree returned by an implicit
    search (which may contain definitions created by another macro, e.g. a `lazy val` of the summoned instance's own
    derivation) - has its definitions owned by the place where it was typed. Moved into the body of a lambda, a `def`
    or a `lazy val`, they crashed the Scala 2 backend (`key not found: value out`,
    `key not found: lazy value ...$lzy`). Since Hearth 0.4.8 `ValDefBuilder`, `ValDefsCache`, `LambdaBuilder`,
    `ValDefs.createLazy`/`createDef` and `Expr.splice` inside a lambda, `def`, `lazy val` or class written in
    `Expr.quote` untypecheck the typed parts that contain such definitions, to be typed again in their new place
    against the type they had (so e.g. a user's lambda gets its parameter types again). The same tree can be spliced
    into several places. You no longer need to `c.untypecheck` the whole expansion to work around it.

#### Implicit definitions

`asImplicit` (since Hearth 0.4.8) makes the definition of a builder created by `ofVal`, `ofLazy` or `ofDef0` an
`implicit val`/`implicit lazy val`/`implicit def` (on Scala 3 too), so implicit searches in the code that sees it find
it - also the ones done by macros expanded in that code (a `summonInline`, `JsonCodecMaker.make` of jsoniter-scala, a
derivation of another library). It is how a derivation can generate an instance for each nested type next to each
other, as siblings visible to each other:

```scala
var cache = ValDefsCache.empty
cache = ValDefBuilder
  .ofLazy[Show[Int]]("showInt")
  .asImplicit
  .buildCachedWith(cache, "showInt")(_ => Expr.quote(new Show[Int] { def show(a: Int): String = s"int:$a" }))

cache.toValDefs.use { _ =>
  // on Scala 3: scala.compiletime.summonInline (an implicitly in the quote would be resolved when the macro is compiled)
  Expr.quote(implicitly[Show[Int]].show(42)) // on Scala 2: resolved where the expansion is typed, finds showInt
}
```

Without a cache, build it as any other definition: `ValDefBuilder.ofLazy[Show[Int]]("showInt").asImplicit.buildWith(_
=> expr)` gives `ValDefs[Expr[Show[Int]]]`.

Only the code that the definition is visible from can find it: the code given to `use` of its `ValDefs`, or of
`ValDefsCache.toValDefs`. An implicit `lazy val` is never moved to the holder objects that keep a large number of
cached `lazy val`s (see `-Xmacro-settings:hearth.lazyValHolderThreshold`), where implicit searches would not see it.

Call `asImplicit` right after `ofVal`/`ofLazy`/`ofDef0`: it throws a `HearthRequirementError` for a builder that was
already mapped or traversed (its body may have used the non-implicit definition), for `ofVar` (a `var` cannot be
implicit) and for `ofDef1`...`ofDef22` (a `def` with a non-implicit parameter list would be an implicit conversion).

A derivation that generates instances for its sibling types sometimes needs a generic instance built from other
instances - an `implicit def` with type parameters and an implicit parameter list. `ValDefBuilder.ofImplicitDef`
starts one (on Scala 3 too): its `signature` gives the types of the implicit parameters and the result type for the
type parameters, the body given to `buildWith` gives the body for the type parameters and the implicit parameters.
The type parameters are given as `UntypedType`s: `.as_??` for a proper type, `applyTypeArgs` (or
`Type.CtorN.fromUntyped`) for a type constructor:

```scala
// implicit def showList[A](implicit a: Show[A]): Show[List[A]] = ...
val showList: ValDefs[Unit] = ValDefBuilder
  .ofImplicitDef("showList", List(ValDefs.TypeParameterDefinition("A"))) { typeParameters =>
    val a = typeParameters.head.as_??
    import a.Underlying as A
    (List(Type.of[Show[A]].as_??), Type.of[Show[List[A]]].as_??)
  }
  .buildWith { (typeParameters, parameters) =>
    val a = typeParameters.head.as_??
    import a.Underlying as A
    val showA = parameters.head.value.asInstanceOf[Expr[Show[A]]]
    Expr
      .quote(new Show[List[A]] { def show(as: List[A]): String = as.map(Expr.splice(showA).show).mkString(", ") })
      .as_??(using Type.of[Show[List[A]]])
  }
showList.use(_ => ...) // implicit searches here find showList (and the instances it needs)
```

`ValDefs.TypeParameterDefinition(name)` is an unbounded proper type; `withTypeParameters` makes it a type
constructor, `withLowerBound` and `withUpperBound` bound it. A bound is computed from all the type parameters of the
`def`, so it may mention them:

```scala
import ValDefs.TypeParameterDefinition
TypeParameterDefinition("F").withTypeParameters(List(TypeParameterDefinition("X")))                  // F[_]
TypeParameterDefinition("Alg")
  .withTypeParameters(List(TypeParameterDefinition("F").withTypeParameters(List(TypeParameterDefinition("X"))))) // Alg[_[_]]
TypeParameterDefinition("A").withUpperBound(_ => UntypedType.fromTyped[AnyVal])                      // A <: AnyVal
TypeParameterDefinition("A").withLowerBound(_ => UntypedType.fromTyped[Null])                        // A >: Null
TypeParameterDefinition("B").withUpperBound(typeParameters => typeParameters.head)                   // B <: A (the first one)
// F[X] <: Iterable[X] - a type constructor parameter is bounded by a type constructor of the same kind
TypeParameterDefinition("F")
  .withTypeParameters(List(TypeParameterDefinition("X")))
  .withUpperBound(_ => UntypedType.typeConstructor(UntypedType.fromTyped[Iterable[Int]]))
```

so e.g. `implicit def functor[F[_]](implicit F: Functor[F]): Functor[Nested[F, *]]` is
`TypeParameterDefinition("F").withTypeParameters(List(TypeParameterDefinition("X")))` with a `signature` applying
`Functor` to `F` and to the type lambda. The type parameters of a type constructor parameter can be bounded too
(`F[X <: AnyVal]` is `TypeParameterDefinition("F").withTypeParameters(List(TypeParameterDefinition("X").withUpperBound(_
=> UntypedType.fromTyped[AnyVal])))`).

The parameters are always implicit: a `def` with a non-implicit parameter list would be an implicit conversion, which
`ofImplicitDef` cannot create (nor can `asImplicit` mark an `ofDefN` builder as implicit). The body has to conform to
the result type: Scala 3 reports it when the macro builds it, Scala 2 when the expansion is typed. The body is
computed synchronously, when the definition is built (on Scala 3 the type parameters exist only then), so compute
anything that can fail before.

The builder returned by `ofImplicitDef` has the same lifecycle as `ValDefBuilder`: `buildWith` creates `ValDefs`,
`forwardDeclare(cache, key)`, `buildCachedWith(cache, key)(body)` and `isBuilt(cache, key)` store it in a
`ValDefsCache`, so `toValDefs` emits it with the other cached definitions. It is not called by name (implicit searches
find it), so there is no `getNAry` for it - `isDeclared(cache, key)` tells whether it was forward-declared or built,
e.g. for a recursive derivation not to build it twice:

```scala
val showList = ValDefBuilder.ofImplicitDef("showList", typeParameters)(signature)
var cache = ValDefsCache.empty
if (!showList.isDeclared(cache, "showList")) {
  cache = showList.forwardDeclare(cache, "showList") // optional: marks it as in progress
  cache = showList.buildCachedWith(cache, "showList")(body)
}
showList.isBuilt(cache, "showList") // true
cache.toValDefs.use(_ => ...)

// with a shared cache, as for ValDefBuilder: cacheLocal.forwardDeclare(key, showList),
// cacheLocal.buildCachedWith(key, showList)(body): MIO[Unit]
```

`buildCachedWith` fails with a `HearthRequirementError` when the key was already built, and `toValDefs` when it
was forward-declared but not built, as for the other cached definitions.

!!! tip "`ValDefBuilder` is useful when you need to build definitions programmatically, especially when you need recursive definitions or error aggregation with effects like `MIO`."

!!! warning "`DirectStyle[ValDefBuilder[S, R, *]]` requires an explicit import"

    `ValDefBuilder` wraps exactly one build strategy alongside the value. This means `runSafe` **must** be called
    exactly once inside `scoped` — calling it zero times will throw an error, and calling it more than once will
    silently discard metadata from earlier calls. Because of these constraints, the `DirectStyle[ValDefBuilder[S, R, *]]`
    implicit requires an explicit import:

    ```scala
    import ValDefBuilder.unsafe.*

    val result: ValDefBuilder[Expr[B], B, Expr[B]] =
      DirectStyle[ValDefBuilder[Expr[B], B, *]].scoped { runSafe =>
      runSafe(ValDefBuilder.ofDef0[B]("x").map(_ => expr))
      // ...
    }
    ```

### `ValDefsCache`

Let's say you need to construct a lot of definitions in the same scope. They might also call each other,
e.g. if you are deriving a type class and want to reuse some subroutines.

It would be handy to:

 * create some storage of all definitions created in this scope to pass around only 1 value
 * tracking which of them are still constructed and which are already done
 * but allowing us e.g. to call the `def`s whose bodies we are still computing
   but whose signature is already known (we could just "forward declare them")

`ValDefsCache` is exactly such an utility:

!!! example "How `ValDefsCache` is used"

    ```scala
    // file: src/main/scala/example/ValDefsCacheMacro.scala - part of ValDefsCache example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait ValDefsCacheMacro { this: hearth.MacroCommons =>

      private val IntType = Type.of[Int]

      def buildCached: Expr[Int] = {
        implicit val intType: Type[Int] = IntType
        var cache = ValDefsCache.empty

        // Build and cache a val
        val valBuilder = ValDefBuilder.ofVal[Int]("x")
        cache = valBuilder.buildCachedWith(cache, "valKey")(_ => Expr.quote(1))
        val valValue = cache.get0Ary[Int]("valKey").fold(Expr.quote(0))(identity)

        // Build and cache a def with one parameter
        val defBuilder = ValDefBuilder.ofDef1[Int, Int]("x", "a")
        cache = defBuilder.buildCachedWith(cache, "defKey") { case (_, a) =>
          Expr.quote(Expr.splice(a) * 10)
        }
        val defValue = cache.get1Ary[Int, Int]("defKey").fold(Expr.quote(0))(_(Expr.quote(2)))

        // Convert cache to ValDefs and use it
        cache.toValDefs.use { _ =>
          Expr.quote {
            Expr.splice(valValue) + Expr.splice(defValue)
          }
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/ValDefsCacheMacroImpl.scala - part of ValDefsCache example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def buildCached: Int = macro ValDefsCacheMacroImpl.buildCachedImpl
    }

    // Scala 2 adapter
    class ValDefsCacheMacroImpl(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with ValDefsCacheMacro {

      def buildCachedImpl: c.Expr[Int] = buildCached
    }
    ```

    ```scala
    // file: src/main/scala-3/example/ValDefsCacheMacroImpl.scala - part of ValDefsCache example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def buildCached: Int = ${ ValDefsCacheMacroImpl.buildCachedImpl }
    }

    // Scala 3 adapter
    class ValDefsCacheMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          ValDefsCacheMacro
    object ValDefsCacheMacroImpl {

      def buildCachedImpl(using q: Quotes): Expr[Int] =
        new ValDefsCacheMacroImpl(q).buildCached
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of ValDefsCache example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.buildCached should work") {
        val result = Example.buildCached
        assertEquals(result, 1 + 20)
      }
    }
    ```

!!! example "Using `ValDefsCache` with `MIO` for forward declarations"

    ```scala
    // file: src/main/scala/example/ValDefsCacheMioMacro.scala - part of ValDefsCache MIO example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import hearth.fp.syntax.*
    import hearth.fp.instances.*

    trait ValDefsCacheMioMacro { this: hearth.MacroCommons =>

      private val IntType = Type.of[Int]

      def buildWithForwardDeclare: Expr[Int] = {
        implicit val intType: Type[Int] = IntType
        val cacheLocal = ValDefsCache.mlocal

        val defBuilder = ValDefBuilder.ofDef1[Int, Int]("x", "a")
        
        val result = for {
          // Forward declare a def before building it
          _ <- cacheLocal.forwardDeclare("defKey", defBuilder)
          
          // Now we can use it before it's built (e.g., in recursive calls)
          _ <- cacheLocal.buildCachedWith("defKey", defBuilder) { case (_, a) =>
            Expr.quote(Expr.splice(a) * 10)
          }
          
          defValue <- cacheLocal.get1Ary[Int, Int]("defKey")
            .map(_.fold(Expr.quote(0))(_(Expr.quote(2))))
          cache <- cacheLocal.get
        } yield cache.toValDefs.use { _ =>
          defValue
        }

        result.runToExprOrFail("buildWithForwardDeclare")((_, _) => "")
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/ValDefsCacheMioMacroImpl.scala - part of ValDefsCache MIO example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def buildWithForwardDeclare: Int =
        macro ValDefsCacheMioMacroImpl.buildWithForwardDeclareImpl
    }

    // Scala 2 adapter
    class ValDefsCacheMioMacroImpl(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with ValDefsCacheMioMacro {

      def buildWithForwardDeclareImpl: c.Expr[Int] = buildWithForwardDeclare
    }
    ```

    ```scala
    // file: src/main/scala-3/example/ValDefsCacheMioMacroImpl.scala - part of ValDefsCache MIO example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def buildWithForwardDeclare: Int =
        ${ ValDefsCacheMioMacroImpl.buildWithForwardDeclareImpl }
    }

    // Scala 3 adapter
    class ValDefsCacheMioMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          ValDefsCacheMioMacro
    object ValDefsCacheMioMacroImpl {

      def buildWithForwardDeclareImpl(using q: Quotes): Expr[Int] =
        new ValDefsCacheMioMacroImpl(q).buildWithForwardDeclare
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of ValDefsCache MIO example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.buildWithForwardDeclare should work") {
        val result = Example.buildWithForwardDeclare
        assertEquals(result, 20)
      }
    }
    ```

!!! tip "`ValDefsCache` is essential when building recursive definitions or when you need to reference definitions before they're fully constructed. Use `ValDefsCache.mlocal` with `MIO` for effectful computations."

**Definitions nothing refers to** (since 0.4.8): when a scope is closed (`toValDefs.use`, or any `ValDefs.use`), the
`def`s and `lazy val`s that neither the resulting expression nor the definitions it uses refer to are left out - e.g. a
cached `def` built for a type that the derivation ended up handling in another way. Emitted, they would be reported by
`-Wunused` in the code of the macro's users (as local methods/values that are never used), without a way for them to
silence it. `val`s and `var`s are emitted anyway (their right-hand sides are evaluated whether they are used or not),
as are implicit definitions (the compiler uses them without a reference), so build those only when they are used (or
make them `lazy val`s/`def`s).

### `LambdaBuilder`

If you know the types and number of parameters upfront, things are simple:

```scala
Expr.quote {
  val lambda1 = (a: Int) => Expr.splice { ... }
  val lambda2 = (a: Int, b: String) => Expr.splice { ... }
  ... // the code that uses the lambdas defined above
}
```

But what if:

 - the types are only resolved during the macro expansion?
 - you don't know how many parameters you will need?
 - maybe you have to compute them with some error handling (`Either[Error, Expr[Result]]`), and you would like to aggregate them (then direct style won't be enough)?

Then we would have to create these lambdas programmatically using `LambdaBuilder`:

!!! example "How `LambdaBuilder` is used"

    ```scala
    // file: src/main/scala/example/LambdaBuilderMacro.scala - part of LambdaBuilder example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import hearth.fp.syntax.*

    trait LambdaBuilderMacro { this: hearth.MacroCommons =>

      private val IntType = Type.of[Int]

      def buildLambdas: Expr[Int] = {
        implicit val intType: Type[Int] = IntType

        // Build a lambda with one parameter: (a: Int) => a + 1
        val lambda1 = LambdaBuilder
          .of1[Int]("a")
          .map { case (a) =>
            Expr.quote(Expr.splice(a) + 1)
          }
          .build

        // Build a lambda with two parameters: (a: Int, b: Int) => a * b + 1
        val lambda2 = LambdaBuilder
          .of2[Int, Int]("a", "b")
          .map { case ((a, b)) =>
            Expr.quote(Expr.splice(a) * Expr.splice(b) + 1)
          }
          .build

        // Build a lambda using buildWith: (a: Int) => a + 1
        val lambda3 = LambdaBuilder
          .of1[Int]("a")
          .buildWith { case (a) =>
            Expr.quote(Expr.splice(a) + 1)
          }

        Expr.quote {
          Expr.splice(lambda1)(2) + Expr.splice(lambda2)(2, 3) + Expr.splice(lambda3)(2)
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/LambdaBuilderMacroImpl.scala - part of LambdaBuilder example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def buildLambdas: Int = macro LambdaBuilderMacroImpl.buildLambdasImpl
    }

    // Scala 2 adapter
    class LambdaBuilderMacroImpl(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with LambdaBuilderMacro {

      def buildLambdasImpl: c.Expr[Int] = buildLambdas
    }
    ```

    ```scala
    // file: src/main/scala-3/example/LambdaBuilderMacroImpl.scala - part of LambdaBuilder example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def buildLambdas: Int = ${ LambdaBuilderMacroImpl.buildLambdasImpl }
    }

    // Scala 3 adapter
    class LambdaBuilderMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          LambdaBuilderMacro
    object LambdaBuilderMacroImpl {

      def buildLambdasImpl(using q: Quotes): Expr[Int] =
        new LambdaBuilderMacroImpl(q).buildLambdas
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of LambdaBuilder example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.buildLambdas should work") {
        val result = Example.buildLambdas
        // lambda1(2) = 2 + 1 = 3
        // lambda2(2, 3) = 2 * 3 + 1 = 7
        // lambda3(2) = 2 + 1 = 3
        assertEquals(result, 3 + 7 + 3)
      }
    }
    ```

Supports up to 22 parameters (`of1` through `of22`).

On Scala 2 the lambda's body marks the parameters that it does not use as used, and the typed trees with definitions
of their own (arguments of the macro, summoned instances) are typed again inside it - see
[what the builders do to the bodies on Scala 2](#valdefbuilder).

!!! tip "`LambdaBuilder`s are not needed if you can make the lambda inside (cross) quotes. Only if the types and/or number of the arguments is unknown during the compilation of the macro and have to be resolved, you need to use a lambda builder to stay flexible."

!!! warning "`DirectStyle[LambdaBuilder[From, *]]` requires an explicit import"

    `LambdaBuilder` wraps exactly one build strategy alongside the value. This means `runSafe` **must** be called
    exactly once inside `scoped` — calling it zero times will throw an error, and calling it more than once will
    silently discard metadata from earlier calls. Because of these constraints, the `DirectStyle[LambdaBuilder[From, *]]`
    implicit requires an explicit import:

    ```scala
    import LambdaBuilder.unsafe.*

    val result: LambdaBuilder[Int => *, Expr[Int]] =
      DirectStyle[LambdaBuilder[Int => *, *]].scoped { runSafe =>
      runSafe(LambdaBuilder.of1[Int]("a"))
      // ...
    }
    ```

## `Method`

If you know the method name and its signature upfront, things are simple:

```scala
Expr.quote {
  instance.someMethod(arg1, arg2)
  Companion.staticMethod(arg)
  new MyClass(arg1, arg2)
}
```

But what if:

 - you need to find a method by name dynamically (e.g., from a string literal)?
 - you need to introspect method parameters, annotations, or other metadata?
 - you need to handle different method types (instance methods vs static methods vs constructors)?
 - you need to validate arguments and handle errors before calling?

Then we would have to work with `Method` representations that provide introspection and programmatic method invocation.

`Method` represents a method that can be called. Methods come in different flavors depending on how they're invoked:

 * `Method.OnInstance` - instance methods: needs an instance expression, call `apply(instance)` to advance the chain
 * `Method.ApplyTypes` - type-parametric methods: needs type arguments, call `apply(typeArgs)` to advance
 * `Method.ApplyValues` - methods needing value arguments: call `apply(arguments)` to advance
 * `Method.Result[Out]` - terminal step: call `build()` to validate and produce `Either[String, Expr[Out]]`

A Scala 3 extension method (`extension (v: Vec) def copy(x: Double = v.x)`) takes its receiver as its first parameter
list - `def copy(v: Vec)(x: Double = <default>)` - so the receiver is passed as an argument, like any other parameter
(and a default value reading the receiver gets it).

Each method is a builder chain — pattern match to determine the next step, apply arguments, and eventually reach `Result`.

Every `Method` carries:

 * `expectations: List[MethodExpectation]` — the pre-parsed step structure showing what each step needs
 * `knownReturning: Option[??]` — the terminal return type (if known without applying type args first)
 * `totalParameters: Parameters` — all value parameters across the full chain (for a generic method their types
   mention the method's own type parameters, e.g. `a: A`; the `ApplyValues` step after `ApplyTypes` has them
   substituted)
 * `toString` — renders the full method signature: `TypeName: def methodName[TypeParams](params): ReturnType`

`MethodExpectation` is a sealed trait with three cases:

 * `MethodExpectation.NeedsInstance` — the method needs an instance expression
 * `MethodExpectation.NeedsTypes(typeParameters)` — the method needs type arguments
 * `MethodExpectation.NeedsValues(parameters)` — the method needs value arguments

The expectations list preserves clause interleaving order (Scala 3.6+): a method `def f[A](a: A)[B](b: B)` produces
`List(NeedsInstance, NeedsTypes([A]), NeedsValues((a: A)), NeedsTypes([B]), NeedsValues((b: B)))`.

Consecutive value parameter lists are merged into one `NeedsValues` entry (`def add(a: Int)(b: Int)` needs one
`ApplyValues` step with both `a` and `b`), except that:

 * an `implicit`/`using` parameter list is always a separate `NeedsValues` entry,
 * a parameter list whose types refer to an earlier parameter (`def unbox(b: Box)(t: b.T)`) starts a new
   `NeedsValues` entry, so that the earlier arguments are applied before the types it expects can be resolved.

So code walking the builder chain must not assume that `Result` follows the first `ApplyValues`: keep applying
arguments while the step is an `ApplyValues` (e.g. once for the explicit arguments and once for the `implicit`/`using`
ones).

### Obtaining `Method`

We should just call one of the methods on `Method` or `Type[A]`, depending on which kind of method we need.

| Companion method                               | Extension method                             | Result type      | Description                                  |
|------------------------------------------------|----------------------------------------------|------------------|----------------------------------------------|
| `Method.primaryConstructorOf[MyClass]`         | `Type[MyClass].primaryConstructor`           | `Option[Method]` | primary constructor                          |
| —                                              | `Type[MyClass].defaultConstructor`           | `Option[Method]` | nullary constructor                          |
| `Method.constructorsOf[MyClass]`               | `Type[MyClass].constructors`                 | `List[Method]`   | all constructors                             |
| `Method.methodsOf[MyClass]`                    | `Type[MyClass].methods`                      | `List[Method]`   | instance and companion methods, stable order |
| `Method.unsortedMethodsOf[MyClass]`            | `Type[MyClass].unsortedMethods`              | `List[Method]`   | the same, unspecified order (since 0.4.1)    |
| `Method.unsortedMethodsNamed[MyClass]("name")` | `Type[MyClass].unsortedMethodsNamed("name")` | `List[Method]`   | only methods with that name (since 0.4.1)    |

`methods` lists declared, inherited and synthetic methods in a deterministic order (constructor arguments first, then
declared methods by their position in the source, then the rest by name). Computing that order is relatively
expensive, so if you only search the list (`find`, `filter`, `collectFirst`...) prefer `unsortedMethods`, and when
you look methods up by name, `unsortedMethodsNamed` - it converts only the matching methods. If you need the stable
order of a few methods, filter the unsorted list first and sort the rest with `Method.sort(methods)` (or
`Method.sortBy(values)(toMethod)` for e.g. name-method pairs) - the result is the same as filtering `methods`.

The untyped listings behind them are on `UntypedType` (`UntypedType.fromTyped[MyClass]`): `methods`, `unsortedMethods`,
and (since 0.4.8) `implicitMethods` and `unsortedMethodsNamed(name)`, which give the same methods as filtering
`unsortedMethods` by `isImplicit` / by name without describing the other members. Use them when you only need
`UntypedMethod`s, e.g. for `Expr.summonImplicitIgnoring`.

The `apply` the compiler generates in a case class's companion is not listed among the methods of the class (it only
forwards to the constructor), but it is listed among the methods of the companion object's own type
(`Type[MyCaseClass.type].methods`) on both Scala 2 and Scala 3 (on Scala 3 since 0.4.6).

### `Method` Operations

**Metadata**:

| Method                            | Result type               | Description                                         |
|-----------------------------------|---------------------------|-----------------------------------------------------|
| `method.name`                     | `String`                  | method name                                         |
| `method.position`                 | `Option[Position]`        | source location                                     |
| `method.annotations`              | `List[Expr_??]`           | method annotations                                  |
| `method.annotationsOfType[Ann]`   | `List[Expr[Ann]]`         | method annotations that are `<:< Ann`               |
| `method.hasAnnotationOfType[Ann]` | `Boolean`                 | whether there is an annotation `<:< Ann`            |
| `method.totalParameters`          | `Parameters`              | all value parameters across the full chain          |
| `method.parameters`               | `Parameters`              | this step's value parameters only                   |
| `method.expectations`             | `List[MethodExpectation]` | pre-parsed step structure                           |
| `method.knownReturning`           | `Option[??]`              | terminal return type (if known)                     |
| `method.plainPrint`               | `String`                  | full method signature (no ANSI)                     |
| `method.prettyPrint`              | `String`                  | full method signature (ANSI-colored)                |
| `method.toString`                 | `String`                  | `plainPrint` + applied state (if partially applied) |

**Predicates**:

| Method                           | Description                                          |
|----------------------------------|------------------------------------------------------|
|                                  | **Kind checks**                                      |
| `method.isConstructor`           | `true` for constructors                              |
| `method.isVal`                   | `true` for `val` member                              |
| `method.isVar`                   | `true` for `var` member                              |
| `method.isLazy`                  | `true` for `lazy val`                                |
| `method.isDef`                   | `true` for `def` method                              |
| `method.isImplicit`              | `true` for `implicit` `def`/`val`                    |
|                                  | **Source info**                                      |
| `method.isDeclared`              | `true` if declared in this `class`                   |
| `method.isSynthetic`             | `true` if compiler-generated                         |
| `method.isInherited`             | `true` if inherited from parent                      |
| `method.isCaseField`             | `true` if `case class` field                         |
| `method.isConstructorArgument`   | `true` if constructor parameter                      |
|                                  | **Modifiers**                                        |
| `method.isFinal`                 | `true` for `final` methods                           |
| `method.isAbstract`              | `true` for abstract/deferred methods                 |
| `method.isOverride`              | `true` for methods with `override`                   |
|                                  | **Visibility**                                       |
| `method.isPrivate`               | `true` if strictly private (not `private[pkg]`)      |
| `method.isProtected`             | `true` if strictly protected (not `protected[pkg]`)  |
| `method.privateWithin`           | `Some("pkg")` for `private[pkg]`, `None` otherwise   |
| `method.protectedWithin`         | `Some("pkg")` for `protected[pkg]`, `None` otherwise |
| `method.visibilityString`        | `"private[pkg]"` etc. as written, or `"public"`      |
| `method.isAvailable(Everywhere)` | `true` for public methods                            |
| `method.isAvailable(AtCallSite)` | `true` if accessible from call site                  |

`isAvailable(AtCallSite)` uses the same rules as `Type.isAvailable` (see "Visibility checks" of `Type`).

`visibilityString` (since 0.4.7) is the modifier as written in the source - `private`, `protected`, `private[X]` or
`protected[X]` - or `public`, e.g. for an error message saying where a member is accessible. A non-public case field
reports its declared visibility on both platforms (on Scala 2 it is read through a public synthetic accessor).

**Arity**:

| Method             | Result type | Description                    |
|--------------------|-------------|--------------------------------|
| `method.arity`     | `Int`       | total parameter count          |
| `method.isNullary` | `Boolean`   | `true` if no parameters        |
| `method.isUnary`   | `Boolean`   | `true` if one parameter        |
| `method.isBinary`  | `Boolean`   | `true` if two parameters       |
| `method.isNAry(n)` | `Boolean`   | `true` if exactly n parameters |

**Accessors (getters/setters)**:

| Method                     | Result type      | Description                                      |
|----------------------------|------------------|--------------------------------------------------|
|                            |                  | **Scala-style accessors**                        |
| `method.isScalaGetter`     | `Boolean`        | `true` for val, var, lazy val (without `_=`)     |
| `method.isScalaSetter`     | `Boolean`        | `true` for var setter (`name_=`)                 |
| `method.isScalaAccessor`   | `Boolean`        | `isScalaGetter \|\| isScalaSetter`               |
| `method.scalaAccessorName` | `Option[String]` | field name if Scala accessor                     |
|                            |                  | **Java Bean accessors**                          |
| `method.isJavaGetter`      | `Boolean`        | `true` for `getX()` → X, `isX()` → Boolean       |
| `method.isJavaSetter`      | `Boolean`        | `true` for `setX(v)` → Unit                      |
| `method.isJavaAccessor`    | `Boolean`        | `isJavaGetter \|\| isJavaSetter`                 |
| `method.javaAccessorName`  | `Option[String]` | property name if Java Bean accessor              |
|                            |                  | **Combined**                                     |
| `method.isAccessor`        | `Boolean`        | `true` for any accessor (Scala or Java)          |
| `method.accessorName`      | `Option[String]` | property name (tries both Scala and Java styles) |

### Pattern Matching on `Method`s

The recommended way to handle methods is through pattern matching:

!!! example "How to handle a `Method`"

    ```scala
    // file: src/main/scala/example/MethodPatternMatchingMacro.scala - part of Method matching example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait MethodPatternMatchingMacro { this: hearth.MacroCommons =>

      private val IntType = Type.of[Int]

      def handleMethod[A: Type](methodName: Expr[String]): Expr[String] = {
        implicit val intType: Type[Int] = IntType
        val name = Expr
          .unapply(methodName)
          .getOrElse(
            Environment.reportErrorAndAbort(
              s"Method name must be a string literal, got ${methodName.prettyPrint}"
            )
          )

        val method: Method =
          Type[A].methods.filter(_.name == name) match {
            case Nil => Environment.reportErrorAndAbort(
              s"Method $name not found"
            )
            case method :: Nil =>
              method.knownReturning match {
                case Some(rt) if rt.Underlying <:< Type.of[Int] => method
                case _ => Environment.reportErrorAndAbort(
                  s"Method $name does not return Int"
                )
              }
            case _ => Environment.reportErrorAndAbort(
              s"Method $name is not unique"
            )
          }

        method match {
          case _: Method.OnInstance =>
            val tpeName = Expr(Type[A].plainPrint)
            Expr.quote(
              s"Found instance method ${Expr.splice(methodName)}" +
              s" on ${Expr.splice(tpeName)}"
            )

          case _: Method.ApplyValues | _: Method.Result[?] =>
            Expr.quote(
              s"Found non-instance method ${Expr.splice(methodName)}"
            )

          case _: Method.ApplyTypes =>
            Expr.quote(
              s"Found type-parametric method ${Expr.splice(methodName)}"
            )
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/MethodPatternMatchingMacroImpl.scala - part of Method matching example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def handleMethod[A](methodName: String): String =
        macro MethodPatternMatchingMacroImpl.handleMethodImpl[A]
    }

    // Scala 2 adapter
    class MethodPatternMatchingMacroImpl(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with MethodPatternMatchingMacro {

      def handleMethodImpl[A: c.WeakTypeTag](methodName: c.Expr[String]): c.Expr[String] =
        handleMethod[A](methodName)
    }
    ```

    ```scala
    // file: src/main/scala-3/example/MethodPatternMatchingMacroImpl.scala - part of Method matching example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def handleMethod[A](
        inline methodName: String
      ): String =
        ${ MethodPatternMatchingMacroImpl
          .handleMethodImpl[A]('{ methodName }) }
    }

    // Scala 3 adapter
    class MethodPatternMatchingMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          MethodPatternMatchingMacro
    object MethodPatternMatchingMacroImpl {

      def handleMethodImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[String] =
        new MethodPatternMatchingMacroImpl(q).handleMethod[A](methodName)
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of Method matching example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.handleMethod should identify method types") {
        class TestClass {
          def instanceMethod(x: Int): Int = x + 1
        }
        object TestClass {
          def staticMethod(x: Int): Int = x + 2
        }
        
        assertEquals(
          Example.handleMethod[TestClass]("instanceMethod"),
          "Found instance method instanceMethod" +
          " on ExampleSpec.TestClass"
        )
        assertEquals(
          Example.handleMethod[TestClass]("staticMethod"),
          "Found non-instance method staticMethod"
        )
      }
    }
    ```

### Method Signature Rendering

Three rendering methods are available:

 * `method.plainPrint` — full signature without ANSI escape codes
 * `method.prettyPrint` — full signature with ANSI coloring (keywords in yellow, types in magenta, parameter names in cyan)
 * `method.toString` — `plainPrint` when nothing has been applied; includes applied state when the builder chain has been partially consumed

**`plainPrint` / `prettyPrint` examples:**

```
hearth.examples.MyClass: def method[A <: Comparable[A]](arg: A): List[A]
hearth.examples.MyClass: private def secret: Int
hearth.examples.MyClass: private[examples] def packagePrivate: Int
new hearth.examples.MyClass(a: Int, b: String = <default>)
hearth.examples.GenericClass[Int, String]: def swap: GenericClass[String, Int]
```

 * Instance methods: `TypeName: def methodName[TypeParams](params): ReturnType`
 * Constructors: `new TypeName(params)` (no `<init>`, no return type)
 * Modifiers rendered: `private`, `protected`, `private[scope]`, `protected[scope]`, `implicit`, `final`, `override`, `abstract override`
 * Type bounds rendered: `[A <: Upper]`, `[A >: Lower]`
 * Default values shown: `(param: Type = <default>)`
 * Clause interleaving preserved: `[A](a: A)[B](b: B)`
 * Type parameter references rendered as short names: `A` not `hearth.examples.MyClass.A`
 * Inner class types rendered with `#`: `Outer#Inner`

**Applied-state `toString`:**

After calling `apply` on builder chain steps, `toString` shows what has been consumed:

```
hearth.examples.MyClass: def method(a: Int): String (on myInstance, applied (a = 42), returning java.lang.String)
```

The format is `$signature (on $expr, applied [...](...)..., returning $type)` where:

 * `on $expr` — shown after applying an instance
 * `applied [A = Type](param = expr)` — shown after applying type and/or value arguments
 * `returning $type` — shown only if the return type was not known from the start (e.g., resolved after applying type arguments)

### Parameters and Arguments

**Parameter** - represents a method's parameter:

| Property                         | Result type        | Description                                         |
|----------------------------------|--------------------|-----------------------------------------------------|
| `param.name`                     | `String`           | parameter name                                      |
| `param.index`                    | `Int`              | parameter position                                  |
| `param.position`                 | `Option[Position]` | source location                                     |
| `param.tpe`                      | `??`               | the parameter type                                  |
| `param.hasDefault`               | `Boolean`          | has default value?                                  |
| `param.defaultValue`             | `Option[Method]`   | default value's getter                              |
| `param.annotations`              | `List[Expr_??]`    | parameter annotations                               |
| `param.annotationsOfType[Ann]`   | `List[Expr[Ann]]`  | parameter annotations that are `<:< Ann`            |
| `param.hasAnnotationOfType[Ann]` | `Boolean`          | has an annotation `<:< Ann`?                        |
| `param.isByName`                 | `Boolean`          | by-name parameter?                                  |
| `param.byNameUnderlying`         | `Option[??]`       | `A` of a by-name `=> A` parameter, `None` otherwise |
| `param.isVararg`                 | `Boolean`          | vararg (`A*`) parameter? `tpe` is then `Seq[A]` (1) |
| `param.isImplicit`               | `Boolean`          | implicit parameter?                                 |

1. For a vararg parameter pass an `Expr[Seq[A]]` as its argument - it will be spliced into the call as `seq*`.

**The default value as an expression**: `param.defaultValue` is the compiler-synthesized method computing the
default (`apply$default$2`, `<init>$default$2`), as a [`Method`](#calling-methods-with-fold) - call it to get the
expression. For a parameter of a constructor (or of the first parameter list of a method of an `object`) it needs no
arguments, and the type arguments of a generic class are already applied:

```scala
val defaultExpr: Option[Expr_??] = param.defaultValue.flatMap(
  _.fold(
    onInstance = _ => instance.as_??, // only for a default of a method called on an instance
    onTypes = _ => Map.empty,
    onValues = _ => Map.empty // the default of a parameter in a later list takes the earlier lists' arguments
  ).toOption
)
```

You do not need it to construct a value: `CaseClass.construct` and `Method` calls use the default of every
parameter that you leave out of the arguments. The arguments of an annotation have it as `defaultExpr` (see
[Reading annotation arguments](#reading-annotation-arguments)).

**Parameters** - all parameters of a method, grouped by its parameter lists:

!!! example "`Parameters` are ordered"

    ```scala
    type Parameters = List[ListMap[String, Parameter]]

    // Example: def foo(a: Int, b: String)(implicit c: Boolean)
    // Parameters = List(
    //   ListMap("a" -> paramA, "b" -> paramB),
    //   ListMap("c" -> paramC)
    // )
    ```

**Arguments** - values to pass to a method, order does not matter but names have to match!
(we can skip arguments for params for which `param.hasDefault` is `true`):

!!! example "Building `Arguments`' `Map`"

    ```scala
    type Arguments = Map[String, Expr_??]

    // Build arguments
    val args: Arguments = Map(
      "a" -> Expr(42).as_??,
      "b" -> Expr("hello").as_??
    )
    ```

### Calling `Method`s

We should pattern-match the `Method` to determine the next step in the builder chain.
For instance methods (`Method.OnInstance`), we first apply the instance, then proceed
through `ApplyValues` and `Result`:

!!! example "Calling constructors and instance methods"

    ```scala
    // file: src/main/scala/example/CallingMethodsMacro.scala - part of calling Methods example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait CallingMethodsMacro { this: hearth.MacroCommons =>

      private val IntType = Type.of[Int]

      private def buildArguments(
        method: Method,
        providedParams: Vector[Expr[Int]]
      ): Map[String, Expr_??] = {
        implicit val intType: Type[Int] = IntType
        method.totalParameters.flatten
          .zipWithIndex
          .flatMap { case ((name, param), index) =>
            providedParams.lift(index) match {
              case _ if !(param.tpe.Underlying <:< Type.of[Int]) =>
                Environment.reportErrorAndAbort(
                  s"Parameter $name has wrong type:" +
                  s" ${param.tpe.plainPrint} is not an Int"
                )
              case Some(value) =>
                Some(name -> value.as_??)
              case None if param.hasDefault => None
              case _ =>
                Environment.reportErrorAndAbort(
                  s"Missing parameter for $name" +
                  " (not default value as well)"
                )
            }
          }.toMap
      }

      private def applyArgsAndBuild(
        method: Method,
        name: String,
        providedParams: Vector[Expr[Int]]
      ): Expr[Int] = {
        val arguments = buildArguments(
          method, providedParams
        )
        method match {
          case av: Method.ApplyValues =>
            av.apply(arguments) match {
              case r: Method.Result[?] =>
                import r.Returned
                r.build() match {
                  case Right(result) =>
                    result.asInstanceOf[Expr[Int]]
                  case Left(error) =>
                    Environment.reportErrorAndAbort(
                      s"Failed to call method" +
                      s" $name: $error"
                    )
                }
              case _ =>
                Environment.reportErrorAndAbort(
                  s"Method $name has unexpected" +
                  " structure after applying values"
                )
            }
          case r: Method.Result[?] =>
            import r.Returned
            r.build() match {
              case Right(result) =>
                result.asInstanceOf[Expr[Int]]
              case Left(error) =>
                Environment.reportErrorAndAbort(
                  s"Failed to call method" +
                  s" $name: $error"
                )
            }
          case _ =>
            Environment.reportErrorAndAbort(
              s"Method $name has unexpected" +
              " structure"
            )
        }
      }

      // Call a non-instance method (constructor or companion method)
      def callNoInstanceMethod[A: Type](
        methodName: Expr[String]
      )(params: VarArgs[Int]): Expr[Int] = {
        implicit val intType: Type[Int] = IntType
        val name = Expr
          .unapply(methodName)
          .getOrElse(
            Environment.reportErrorAndAbort(
              "Method name must be a string literal," +
              s" got ${methodName.prettyPrint}"
            )
          )
        val method: Method =
          Type[A].methods
            .filter(_.name == name) match {
            case Nil =>
              Environment.reportErrorAndAbort(
                s"Method $name not found"
              )
            case method :: Nil =>
              method.knownReturning match {
                case Some(rt)
                    if rt.Underlying <:< Type.of[Int] =>
                  method
                case _ =>
                  Environment.reportErrorAndAbort(
                    s"Method $name does not return Int"
                  )
              }
            case _ =>
              Environment.reportErrorAndAbort(
                s"Method $name is not unique"
              )
          }
        method match {
          case oi: Method.OnInstance =>
            Environment.reportErrorAndAbort(
              s"Method $name is an instance method"
            )
          case _: Method.ApplyTypes =>
            Environment.reportErrorAndAbort(
              s"Method $name is type-parametric," +
              " provide type arguments first"
            )
          case _ =>
            applyArgsAndBuild(
              method, name, params.toVector
            )
        }
      }

      // Call an instance method
      def callInstanceMethod[A: Type](
        instance: Expr[A]
      )(methodName: Expr[String])(
        params: VarArgs[Int]
      ): Expr[Int] = {
        implicit val intType: Type[Int] = IntType
        val name = Expr
          .unapply(methodName)
          .getOrElse(
            Environment.reportErrorAndAbort(
              "Method name must be a string literal," +
              s" got ${methodName.prettyPrint}"
            )
          )
        val method: Method =
          Type[A].methods
            .filter(_.name == name) match {
            case Nil =>
              Environment.reportErrorAndAbort(
                s"Method $name not found"
              )
            case method :: Nil =>
              method.knownReturning match {
                case Some(rt)
                    if rt.Underlying <:< Type.of[Int] =>
                  method
                case _ =>
                  Environment.reportErrorAndAbort(
                    s"Method $name does not return Int"
                  )
              }
            case _ =>
              Environment.reportErrorAndAbort(
                s"Method $name is not unique"
              )
          }
        method match {
          case oi: Method.OnInstance =>
            val next =
              oi.applyUntyped(instance.asUntyped)
            applyArgsAndBuild(
              next, name, params.toVector
            )
          case _: Method.ApplyTypes =>
            Environment.reportErrorAndAbort(
              s"Method $name is type-parametric," +
              " provide type arguments first"
            )
          case _ =>
            Environment.reportErrorAndAbort(
              s"Method $name is not an" +
              " instance method"
            )
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/CallingMethodsMacroImpl.scala - part of calling Methods example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def callNoInstanceMethod[A](
        methodName: String
      )(params: Int*): Int =
        macro CallingMethodsMacroImpl
          .callNoInstanceMethodImpl[A]
      def callInstanceMethod[A](instance: A)(
        methodName: String
      )(params: Int*): Int =
        macro CallingMethodsMacroImpl
          .callInstanceMethodImpl[A]
    }

    // Scala 2 adapter
    class CallingMethodsMacroImpl(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with CallingMethodsMacro {

      def callNoInstanceMethodImpl[A: c.WeakTypeTag](
        methodName: c.Expr[String]
      )(params: c.Expr[Int]*): c.Expr[Int] =
        callNoInstanceMethod[A](methodName)(params)

      def callInstanceMethodImpl[A: c.WeakTypeTag](
        instance: c.Expr[A]
      )(methodName: c.Expr[String])(
        params: c.Expr[Int]*
      ): c.Expr[Int] =
        callInstanceMethod[A](instance)(methodName)(params)
    }
    ```

    ```scala
    // file: src/main/scala-3/example/CallingMethodsMacroImpl.scala - part of calling Methods example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def callNoInstanceMethod[A](
        inline methodName: String
      )(inline params: Int*): Int =
        ${ CallingMethodsMacroImpl
          .callNoInstanceMethodImpl[A](
            '{ methodName }, '{ params }
          ) }
      inline def callInstanceMethod[A](
        inline instance: A
      )(inline methodName: String)(
        inline params: Int*
      ): Int =
        ${ CallingMethodsMacroImpl
          .callInstanceMethodImpl[A](
            '{ instance }, '{ methodName }, '{ params }
          ) }
    }

    // Scala 3 adapter
    class CallingMethodsMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          CallingMethodsMacro
    object CallingMethodsMacroImpl {

      def callNoInstanceMethodImpl[A: Type](
        methodName: Expr[String],
        params: Expr[Seq[Int]]
      )(using q: Quotes): Expr[Int] =
        new CallingMethodsMacroImpl(q)
          .callNoInstanceMethod[A](methodName)(params)

      def callInstanceMethodImpl[A: Type](
        instance: Expr[A],
        methodName: Expr[String],
        params: Expr[Seq[Int]]
      )(using q: Quotes): Expr[Int] =
        new CallingMethodsMacroImpl(q)
          .callInstanceMethod[A](instance)(
            methodName
          )(params)
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of calling Methods example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.callNoInstanceMethod should call companion methods") {
        class TestClass(val value: Int) {
          def add(x: Int): Int = value + x
        }
        object TestClass {
          def create(x: Int, y: Int): Int = x + y
        }
        
        assertEquals(Example.callNoInstanceMethod[TestClass]("create")(1, 2), 3)
      }

      test("Example.callInstanceMethod should call instance methods") {
        class TestClass(val value: Int) {
          def add(x: Int): Int = value + x
        }
        
        val instance = new TestClass(10)
        assertEquals(Example.callInstanceMethod(instance)("add")(5), 15)
      }
    }
    ```

The `Result.build()` step validates that:

- All required parameters were provided (it uses default values for arguments that aren't provided if they exist)
- Argument types match parameter types

and returns `Right(expr)` on success or `Left(error)` on failure.

### Calling `Method`s with `fold`

Instead of manually pattern-matching each builder chain step, use `method.fold` for declarative traversal:

```scala
val result: Either[String, Expr_??] = method.fold(
  onInstance = oi => instance.as_??,
  onTypes    = at => Map.empty,  // empty = let the compiler infer
  onValues   = av => {
    av.parameters.flatten.map { case (name, param) =>
      name -> someExpr.as_??
    }.toMap
  }
)
```

Each callback receives the full `Method` variant (`OnInstance`, `ApplyTypes`, or `ApplyValues`) so you can inspect
`oi.Instance`, `at.typeParams`, `av.parameters`, etc. to decide what to provide.

A method with *dependent types* - a parameter or result type that mentions an earlier parameter, like
`def m[A](f: DepFn[A])(out: f.Out): List[A => f.Out]` - gets a separate `ApplyValues` step for each clause such a type
depends on. Once the earlier clause is applied, the parameters of the following steps and the result type are resolved
against the arguments, as the compiler does: a stable argument (a path such as `f` or `Instances.intToString`) is
substituted for its parameter (`out: f.Out` becomes `out: Instances.intToString.Out`), any other argument is replaced
by its type (`out: DepFn[Int]#Out` on Scala 2, an approximation of it on Scala 3). So an override built with
`AnonymousInstance` can forward its own parameters to another instance's method with `fold`: an override parameter
that a later type refers to is typed `f.type` on both Scala 2 and Scala 3, so the forwarded call expects `out: f.Out`
and returns `List[A => f.Out]`.

For effectful traversal, use `foldF` with any effect that has a `DirectStyle` instance (`Either`, `Option`, `Try`, `MIO`, etc.):

```scala
import hearth.fp.DirectStyle

val result: MIO[Either[String, Expr_??]] = method.foldF[MIO](
  onInstance = oi => MIO.pure(instance.as_??),
  onTypes    = at => MIO.pure(Map.empty),
  onValues   = av => for {
    args <- resolveArguments(av.parameters)
  } yield args
)
```

### Reading annotation arguments

`Type`, `Method` and `Parameter` expose their annotations as `annotations: List[Expr_??]`, and
`annotationsOfType[Ann]`/`hasAnnotationOfType[Ann]` filter them by type (with `<:<`, so a base type selects a whole
annotation hierarchy).

Since 0.4.8, on both Scala versions:

- the annotations come in declaration order (`@First @Second` gives `First, Second`; Scala 3 used to give them reversed),
  without the compiler's own `scala.annotation.internal.*` annotations (Scala 3 adds e.g. `SourceFile` to top-level
  classes and `Child` to sealed ones);
- the `annotations` of a constructor parameter that is a `val` (e.g. a case class field) include the ones the compiler
  moves to its underlying field or accessor because of their meta-annotations: `@transient` (meta-annotated `@field`),
  `@(MyAnnotation @field)`, `@(MyAnnotation @getter)`;
- `Method.inheritedAnnotations` and `Parameter.inheritedAnnotations` give the annotations of the members they override,
  nearest first: the methods a method overrides (or implements), the parameter at the same position of those methods,
  and for a constructor parameter the members its field overrides. They are not included in `annotations`, so that a
  library decides whether they apply. `inheritedAnnotationsOfType[Ann]` filters them by type, like `annotationsOfType`
  does with `annotations`:

```scala
trait Animal { @description("The name") def name: String }
final case class Dog(name: String) extends Animal
// for Dog's primary constructor parameter `name`:
param.annotations          // Nil
param.inheritedAnnotations // List(@description("The name"))
param.inheritedAnnotationsOfType[description] // List(@description("The name")): List[Expr[description]]
```

`Annotations.parse(annotation)` (since 0.4.7) turns an annotation into its exact type and the arguments of **every**
parameter of the constructor it calls, keyed by the parameter names, in declaration order. A parameter left to its
default is still there: it has no written value, but it has its default. So the code reading an annotation does not
depend on which arguments were written, in which order, or whether by name:

```scala
// given: final class fieldName(val name: String, val ignoreCase: Boolean = false) extends StaticAnnotation
param.annotationsOfType[fieldName].headOption.map(Annotations.parse(_)) match {
  case Some(Right(parsed)) =>
    val name: Either[String, String] = parsed.argument[String]("name").flatMap(_.valueOrDefault)
    val ignoreCase: Either[String, Boolean] = parsed.argument[Boolean]("ignoreCase").flatMap(_.valueOrDefault)
    // ...
  case Some(Left(error)) => // not a constructor call, e.g. a Java annotation
  case None              => // no @fieldName on this parameter
}
```

| Member of `Annotations.ParsedAnnotation` | Result type                                                  | Description                                                    |
|------------------------------------------|--------------------------------------------------------------|----------------------------------------------------------------|
| `tpe`                                    | `??`                                                         | the exact type of the annotation, with its type arguments      |
| `isOfType[Ann]`                          | `Boolean`                                                    | whether the annotation is a subtype of `Ann`                   |
| `arguments`                              | `ListMap[String, Existential[ParsedAnnotationArgument]]`     | an argument for every parameter, in declaration order          |
| `argument[A](name)`                      | `Either[String, ParsedAnnotationArgument[A]]`                | `Left` if there is no such parameter or its type is not an `A` |
| `constructor`                            | `Method`                                                     | the constructor the annotation calls                           |

| Member of `Annotations.ParsedAnnotationArgument[A]` | Result type                 | Description                                                   |
|-----------------------------------------------------|-----------------------------|---------------------------------------------------------------|
| `valueExpr`                                         | `Option[Expr[A]]`           | the argument as written, `None` if it was left to its default |
| `defaultExpr`                                       | `Option[Expr[A]]`           | the default value of the parameter, `None` if it has none     |
| `valueOrDefaultExpr`                                | `Option[Expr[A]]`           | `valueExpr`, or `defaultExpr` if the argument was not written |
| `value` / `default`                                 | `Either[String, Option[A]]` | `valueExpr` / `defaultExpr` evaluated with `semiEval`         |
| `valueOrDefault`                                    | `Either[String, A]`         | `valueOrDefaultExpr` evaluated with `semiEval`                |
| `parameter` / `name`                                | `Parameter` / `String`      | the constructor parameter the argument is passed to           |

A vararg parameter is typed as `Seq[A]`, and its argument always has a `valueExpr` (an empty `Seq` if no element was
passed). An annotation matched by its supertype (`annotationsOfType[BaseAnnotation]`) is parsed as the annotation it
is, with the parameters of its own constructor. Evaluating an argument needs what it refers to on the macro's
classpath, as [`semiEval`](#exprsemieval) does: the expressions themselves are always available.

!!! warning "Scala 2 loses some annotation arguments"
    The Scala 2 compiler itself drops some arguments of an annotation, and warns about every annotation it does it to:

     - the arguments of the parameter lists after the first one,
     - when an annotation has named arguments, its defaults and every named argument that is not a literal - they are
       replaced with references to local values, which the annotation does not keep.

    `Annotations.parse` sees such an argument as left to its default. Scala 3 keeps all arguments.

The lower-level helpers (since 0.4.0) return the arguments as they appear in the annotation's tree, which on Scala 3
includes calls to the default getters of the parameters that were not written. They use
[`DestructuredExpr`](#destructuredexpr):

| Method                                                | Result type                         | Description                                         |
|-------------------------------------------------------|-------------------------------------|-----------------------------------------------------|
| `Annotations.filterOfType[Ann](annotations)`          | `List[Expr[Ann]]`                   | what `annotationsOfType` does on a `List[Expr_??]`  |
| `Annotations.constructorArguments(annotation)`        | `Option[List[Expr_??]]`             | arguments of all parameter lists, in order          |
| `Annotations.decodedConstructorArguments(annotation)` | `Option[List[Either[String, Any]]]` | the same, evaluated at compile time with `semiEval` |

Both accept `Expr_??` as well as `Expr[A]`, and return `None` if the expression is not a constructor call.
`decodedConstructorArguments` returns a `Left` (with the reason) for each argument it cannot evaluate, e.g. a
reference to something that is not on the macro's classpath.

## `DestructuredExpr`

Many macro-based libraries (Chimney, Ducktape, Quicklens, Monocle) need to decompose user-provided expressions like
`_.address.street` or `_.items.each` at compile time to implement DSLs. `DestructuredExpr` provides a cross-platform
representation where the primary concept is a **resolved method call** — a `Method` from Hearth's API plus an ordered
list of what was applied (instance, type args, value args).

### Parsing Expressions

```scala
val parsed: DestructuredExpr = DestructuredExpr.parse(expr)     // from Expr[A]
val parsed: DestructuredExpr = DestructuredExpr.parseUntyped(t) // from UntypedExpr
```

Parsing is total and maximal: every sub-expression is recursively destructured. Only the smallest unresolvable
leaf becomes `NonDestructurable`. Compiler noise (Scala 3 `Inlined` wrappers, `Typed` ascriptions) is stripped
automatically - except for the bindings an `Inlined` wrapper introduces, which are kept as a `Block` (their scope is the
inlined body). Constructor calls (`new Foo(args)`) are parsed as `MethodCall` with the constructor as the method.

### Node Types

| Node                | Description                                             | Key fields                                                       |
|---------------------|---------------------------------------------------------|------------------------------------------------------------------|
| `MethodCall`        | A resolved method/field call                            | `method: Method`, `applied: List[Applied]`                       |
| `Lambda`            | A lambda expression (also a polymorphic one)            | `params: List[Lambda.Param]`, `body: DestructuredExpr`           |
| `Lambda.ParamRef`   | Reference to a lambda parameter                         | `param: Lambda.Param`                                            |
| `Literal`           | A constant value: `42`, `"hello"`, `true`, `null`       | `value: Any`                                                     |
| `Singleton`         | A module/companion reference: `None`, `Nil`             | `name: String`                                                   |
| `Block`             | A block: `{ stmt1; stmt2; result }`                     | `statements: List[DestructuredExpr]`, `result: DestructuredExpr` |
| `ValDefinition`     | A `val`/`var`/`lazy val` statement of a block           | `binding: LocalBinding`, `rhs: DestructuredExpr`                 |
| `LocalReference`    | Reference to a local `val`/`var`/`lazy val`             | `binding: LocalBinding`                                          |
| `Import`            | An `import` statement of a block                        | `qualifier: DestructuredExpr`, `selectors: List[String]`         |
| `LocalDefinition`   | A local `def`/`class`/`trait`/`object`/`type` statement | `kind: String`, `name: String`                                   |
| `Varargs`           | Individual elements passed to a vararg parameter        | `elements: List[DestructuredExpr]`                               |
| `NonDestructurable` | Smallest unresolvable sub-expression                    | `raw: UntypedExpr`, `description: String`                        |

Every node carries `tpe: ??` (existential type), `toUntypedExpr: UntypedExpr` for reconstruction of the
original tree, and `position: Option[Position]` for reporting errors at the offending sub-expression. A node is used in
generated code as a typed expression with `node.toUntypedExpr.asTyped[A]` (e.g. an argument of a `MethodCall`, after
checking `arg.tpe.Underlying <:< Type[A]`), or with `node.toUntypedExpr.as_??` when only its own type is needed.

A part of a parsed lambda's body that does not use the lambda's parameters (e.g. the predicate in
`_.items.eachWhere(_.name.startsWith(prefix))`) can be spliced outside of the lambda: into a quote, a `ValDefs` `val`
or `var`, or a generated lambda or `def`. On Scala 2 the definitions inside such a part (here: the predicate's own
lambda) are owned by the parsed lambda, so since 0.4.8 Hearth types them again where they are spliced - without it a
part capturing a local value crashed the compiler ("Could not find proxy for val prefix"), and macros called
`c.internal.changeOwner` on it. Scala 3 changes the owners when splicing.

### `MethodCall` and `Applied`

The `MethodCall` node holds a resolved `Method` and its `applied` list mirrors `method.expectations` — each entry
maps to one step of the builder chain, so `calc.add(1)(2)` has one `AppliedValues(1, 2)`, while an implicit argument
list is a separate `AppliedValues`:

| Applied variant   | Maps to              | Contains                                 |
|-------------------|----------------------|------------------------------------------|
| `AppliedInstance` | `Method.OnInstance`  | `value: DestructuredExpr` (the receiver) |
| `AppliedTypes`    | `Method.ApplyTypes`  | `typeArgs: List[??]`                     |
| `AppliedValues`   | `Method.ApplyValues` | `args: List[DestructuredExpr]`           |

For `_.address.street`, the tree is:

```
MethodCall(method=<street>, applied=[
  AppliedInstance(
    MethodCall(method=<address>, applied=[
      AppliedInstance(ParamRef(p))
    ])
  )
])
```

To reconstruct the expression, walk `method.fold` feeding each `Applied` entry.

### DSL Patterns with Implicit Evidence

Extensions like `.each` (Quicklens, Ducktape) or `.when[Subtype]` that use implicit evidence or context
functions are fully supported. The implicit arguments appear as `AppliedValues` entries, and type arguments
as `AppliedTypes`:

```
// _.items.each  (where each requires implicit PathEvidence)
MethodCall(method=<each>, applied=[
  AppliedInstance(MethodCall(method=<items>, ...)),
  AppliedValues([<implicit evidence>])
])
```

Scala 3 context function extensions (`extension ... (using Evidence) { def eachCF }`) are also handled — the
receiver is extracted from the first argument of the extension method call.

The same DSL is often written with an `implicit class` (Scala 2 and 3) and with `extension` methods (Scala 3), and
those desugar differently: `x.each` is `EachOps(x).each` for an implicit class. `MethodCall.receiver` normalizes
both - it returns `x` in either case - so the DSL can be read with one piece of code. The same holds for a plain
implicit conversion (`implicit def toEachOps[A](a: A): EachOps[A]`), also when the object it is imported from inherits
it from a trait (`object syntax extends EachSyntax`, since 0.4.8), and for an implicit class created explicitly
(`new EachOps(x).each`, since 0.4.8; constructors of other classes are not seen through):

```scala
def path(node: DestructuredExpr): List[String] = node match {
  case mc: DestructuredExpr.MethodCall => mc.receiver.fold(List.empty[String])(path) :+ mc.method.name
  case _                               => Nil
}
```

### Context Functions

When a DSL takes a context function (`inline selector: Ctx ?=> A => B`), Scala 3 wraps the user's lambda in a
contextual lambda (`Lambda.isContextual`) or in a block binding the resolved `given` to a synthetic `val`.
`DestructuredExpr.skipContextualWrappers(node)` peels both (and is a no-op for anything else, including all of
Scala 2), leaving the lambda the user actually wrote.

### Polymorphic Lambdas

A Scala 3 polymorphic lambda `[A, B <: AnyVal] => (a: A, b: B) => body` is a `Lambda` too, whose `typeParams` are
not empty (`isPolymorphic`). Each `Lambda.TypeParam` has a `name`, `lowerBound`/`upperBound` (`Nothing`/`Any` unless
declared) and `tpe` - the type parameter as the body refers to it, so e.g. the type argument of `List.apply[A]` in
`[A] => (a: A) => List(a)` is `=:=` to it (it is only valid within the lambda). The lambda's `tpe` is the polymorphic
function type, `params` are its value parameters and `body` its body.

A call of a polymorphic function value (`f[Int](1)`, or `f(1)` with inferred type arguments) is a `MethodCall` of its
`apply` with the receiver `f`, `AppliedTypes` and `AppliedValues`.

The compiler represents both differently before Scala 3.10 (an anonymous `PolyFunction` subclass, `f.apply[Int](1)`)
and since (a closure returning a closure, `f.apply[Int].apply(1)`): Hearth parses all of them into the same nodes.

### Block-shaped DSLs: Local Bindings

DSLs such as parser generators read a whole block of declarations:

```scala
grammar { g =>
  import g.*
  val expr = nonTerminal[Int]
  val num = terminal("[0-9]+")
  expr ::= num
  expr
}
```

Inside a `Block`, `val`s become `ValDefinition`s, references to them become `LocalReference`s, and `import`s become
`Import`s (the compiler has already resolved the imported names, so `nonTerminal[Int]` is a `MethodCall` on `g`).
Bindings have **identity**: a `ValDefinition` and every `LocalReference` to it share the same `LocalBinding`
instance (likewise a `Lambda.Param` and its `ParamRef`s), so a DSL can associate uses with declarations by `eq` -
never by name, which could be shadowed:

```scala
val nonTerminals = block.statements.collect {
  case vd: DestructuredExpr.ValDefinition if isNonTerminalDeclaration(vd.rhs) => vd.binding
}
block.result match {
  case ref: DestructuredExpr.LocalReference if nonTerminals.exists(_ eq ref.binding) => // the start symbol
  case other => Environment.reportErrorAndAbort("expected a non-terminal", other.position.get)
}
```

A reference to a local value defined *outside* of the parsed expression (e.g. a local `val` of the method calling the
macro) is a `LocalReference` whose `binding.isExternal` is `true`. Local `def`s, classes, objects and type aliases
become `LocalDefinition`s, so a DSL can reject them at their own position.

`binding.rhs` (since 0.4.8) is the destructured right-hand side the binding was initialized with - the
`ValDefinition`'s `rhs` for a binding of the parsed expression, and for an external one the right-hand side of the local
`val`/`var`/`lazy val` of the enclosing method (`None` for parameters). It matters on Scala 3 for a macro called from an
`inline def`: inlining binds `this` and the arguments of the `inline def` to proxies (`val Builder_this = new
Builder(...)`) defined outside of the expression the macro receives, which is then only a reference to the proxy.
`binding.isInlineProxy` tells such a proxy apart from a `val` the user wrote (whose right-hand side the program has
already evaluated, so splicing it again would evaluate it twice). A fluent DSL can follow the chain the user wrote
through the proxies:

```scala
def chainOf(node: DestructuredExpr): List[DestructuredExpr.MethodCall] = node match {
  case call: DestructuredExpr.MethodCall =>
    call :: call.receiver.fold(List.empty[DestructuredExpr.MethodCall])(chainOf)
  case ref: DestructuredExpr.LocalReference if ref.binding.isInlineProxy =>
    ref.binding.rhs.fold(List.empty[DestructuredExpr.MethodCall])(chainOf)
  case _ => Nil
}
```

### Finding References

`collect` follows the semantic `children` and stops at `NonDestructurable` leaves. To answer "is this binding used
anywhere in this user-provided function?" use `findReferences`, which walks the *complete* compiler tree (pattern
matches, `if`s, `try`s, nested lambdas...) and matches by symbol identity:

```scala
// reject references to DSL-only bindings inside a user-supplied action
action.findReferences(grammarBindings).headOption.foreach { ref =>
  Environment.reportErrorAndAbort(s"${ref.binding.name} cannot be used here", ref.position.get)
}

// parameters the body never uses (e.g. to skip computing their arguments)
lambda.unusedParams
```

### Finding Calls

`DestructuredExpr.findCalls(expr, methods*)` (since 0.4.8) returns every call of one of `methods` (`UntypedMethod`s,
matched by identity, never by name) anywhere in an expression, as `DestructuredExpr.MethodCall`s, in tree order. Like
`findReferences` it walks the complete tree - also lambdas, pattern matches, local definitions, and code that macros
generated, e.g. in an instance returned by `Expr.summonImplicit` - and then destructures each call it found, so you get
the typed `method`, the type arguments (also the inferred ones) and value arguments in `applied`, the `receiver` and
the `position`. Calls nested in the receiver or the arguments of a found call are found too.

```scala
// which types was `placeholder[A]` of MyLib called with in the summoned instance?
val placeholders = Type.of[MyLib.type].asUntyped.unsortedMethodsNamed("placeholder")
val types: List[??] = DestructuredExpr.findCalls(summoned, placeholders*).flatMap(_.applied).collect {
  case types: DestructuredExpr.MethodCall.AppliedTypes => types.typeArgs.head
}
```

### Convenience Extractors

**Field path extraction** walks `MethodCall` chains where each call has only an `AppliedInstance`:

```scala
DestructuredExpr.extractFieldPath[Person, String](lambda) match {
  case Right(fieldPath) =>
    fieldPath.fieldNames   // List("address", "street")
    fieldPath.depth        // 2
    fieldPath.segments.foreach { seg =>
      // seg.name, seg.sourceType, seg.resultType, seg.method
    }
  case Left(error) => Environment.reportErrorAndAbort(error)
}
```

Each `FieldPathSegment` carries a resolved `Method` with full metadata (annotations, visibility, etc.).

**Lambda extraction**:

```scala
DestructuredExpr.extractLambda(expr) match {
  case Right(info) =>
    info.params  // List[Lambda.Param] with name and type
    info.body    // DestructuredExpr
  case Left(error) => Environment.reportErrorAndAbort(error)
}
```

### Constructor Calls and Annotations

Constructor calls (`new Foo(arg1, arg2)`) are destructured as `MethodCall` where the `method` is the primary
constructor and constructor arguments appear as `AppliedValues`. This lets you inspect the structure of annotation
arguments without platform-specific code (to read their values, prefer
[`Annotations.parse`](#reading-annotation-arguments), which also resolves defaults and named arguments):

```scala
// Check annotation type and extract constructor args
param.annotations.foreach { ann =>
  import ann.Underlying
  if (ann.Underlying =:= Type.of[MyAnnotation]) {
    DestructuredExpr.parseUntyped(ann.value.asUntyped) match {
      case mc: DestructuredExpr.MethodCall =>
        mc.applied.foreach {
          case av: DestructuredExpr.MethodCall.AppliedValues =>
            av.args.foreach {
              case lit: DestructuredExpr.Literal =>
                // lit.value contains the annotation argument value
              case other =>
                // non-literal argument, recursively destructured
            }
          case _ => ()
        }
      case _ => ()
    }
  }
}
```

!!! note "Annotation type matching on Scala 2"
    `ann.Underlying =:= Type.of[MyAnnotation]` works reliably on both platforms because `annotationTypes`
    captures the type from the symbol before `c.untypecheck` strips it on Scala 2.

### Tuples

A tuple literal is sugar for a call of the `TupleN` companion's `apply`, so `(a, b)`, `Tuple2(a, b)`,
`Tuple2.apply(a, b)` and `Tuple2.apply[A, B](a, b)` all parse to the same node on Scala 2 and Scala 3 (on Scala 3
since 0.4.6 - before, it was `NonDestructurable`):

```
// (a, "x")
MethodCall(method=<apply>, applied=[
  AppliedInstance(Singleton(Tuple2)),
  AppliedTypes([Int, String]),
  AppliedValues([ParamRef(a), Literal("x")])
])
```

The same holds for the `apply` of any case class companion (`Address(street, city)`). The other forms:

| Form                                           | Parsed as                                                                                           |
|------------------------------------------------|-----------------------------------------------------------------------------------------------------|
| `new Tuple2(a, b)`                             | `MethodCall` of the constructor, like any `new`                                                     |
| `t._1`                                         | `MethodCall` of the accessor - `extractFieldPath` reads it as a field                               |
| `a -> b`                                       | `MethodCall` of `->` on `Predef.ArrowAssoc(a)` (`receiver` is `a`); on Scala 3.10+, where both are inlined, the same as `(a, b)` |
| `EmptyTuple` (Scala 3)                         | `Singleton`                                                                                         |
| a tuple of more than 22 elements (Scala 3)     | `MethodCall` of `scala.runtime.TupleXXL.apply` with all elements as one `Varargs`, typed as the tuple |
| `a *: t`, `t(0)`, `t.head` (Scala 3)           | these are `inline` methods, so their inlined bodies are parsed (`Block`s calling `scala.runtime.Tuples`) |
| `(x = a, y = b)` (Scala 3.7+ named tuple)      | the inlined `NamedTuple.build`: a `Block` whose last `val` is the plain tuple `(a, b)`                |

### Traversal

```scala
// Collect all method names in the tree
val names = parsed.collect { case mc: DestructuredExpr.MethodCall => mc.method.name }

// Get direct children of a node
val kids = parsed.children
```

## `Class`

If you know the type structure upfront, things are simple:

```scala
Expr.quote {
  new MyClass(arg1, arg2)
  instance.someMethod()
  caseClass.field
}
```

But what if:

 - you need to introspect a type to find its constructors or methods?
 - you need to work with specialized views (case classes, enums, Java Beans)?
 - you need to discover available methods or constructors dynamically?
 - you need to aggregate type information for code generation?

Then we would have to work with `Class[A]`, a convenient utility that aggregates information about a type:

| Method              | Result type    | Description               |
|---------------------|----------------|---------------------------|
| `cls.constructors`  | `List[Method]` | all constructors          |
| `cls.methods`       | `List[Method]` | all methods               |
| `cls.method("foo")` | `List[Method]` | all overloads named "foo" |

`Class` also provides specialized views when applicable:

| Method             | Result type                       | Description                    |
|--------------------|-----------------------------------|--------------------------------|
| `cls.asSingleton`  | `Option[SingletonValue[MyClass]]` | singleton view if applicable   |
| `cls.asNamedTuple` | `Option[NamedTuple[MyClass]]`     | named tuple view if applicable |
| `cls.asCaseClass`  | `Option[CaseClass[MyClass]]`      | case class view if applicable  |
| `cls.asEnum`       | `Option[Enum[MyClass]]`           | enum view if applicable        |
| `cls.asJavaBean`   | `Option[JavaBean[MyClass]]`       | Java Bean view if applicable   |

These utilities are built on top of `Type` and `Method` - you could implement similar functionality yourself, but they provide convenient shortcuts.

### `SingletonValue[A]`

Specialized view for singleton types: case objects, parameterless Scala 3 enum cases, normal objects, Java enum values,
or Scala Enumeration values:

| Method             | Result type           | Description                          |
|--------------------|-----------------------|--------------------------------------|
| `sv.singletonExpr` | `Expr[MyObject.type]` | expression referencing the singleton |

!!! example "Detecting singleton types"

    ```scala
    // file: src/main/scala/example/SingletonMacro.scala - part of Singleton detect example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait SingletonMacro { this: hearth.MacroCommons =>

      def getSingleton[A: Type]: Expr[String] = Expr {
        SingletonValue.parse[A].toOption.fold("<not a singleton>") { singleton =>
          s"singleton: ${singleton.singletonExpr.plainPrint}"
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/SingletonMacroImpl.scala - part of Singleton detect example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def getSingleton[A]: String = macro SingletonMacroImpl.getSingletonImpl[A]
    }

    // Scala 2 adapter
    class SingletonMacroImpl(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with SingletonMacro {

      def getSingletonImpl[A: c.WeakTypeTag]: c.Expr[String] =
        getSingleton[A]
    }
    ```

    ```scala
    // file: src/main/scala-3/example/SingletonMacroImpl.scala - part of Singleton detect example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def getSingleton[A]: String = ${ SingletonMacroImpl.getSingletonImpl[A] }
    }

    // Scala 3 adapter
    class SingletonMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          SingletonMacro
    object SingletonMacroImpl {

      def getSingletonImpl[A: Type](using q: Quotes): Expr[String] =
        new SingletonMacroImpl(q).getSingleton[A]
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of Singleton detect example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    sealed trait Color
    object Color {
      case class Red(value: Int) extends Color
      case object Blue extends Color
    }

    final class ExampleSpec extends munit.FunSuite {

      test("Example.getSingleton should detect case objects") {
        val result = Example.getSingleton[Color.Blue.type]
        assert(result.startsWith("singleton: "), s"Expected 'singleton: ...' but got: $result")
        assert(result.contains("Blue"), s"Expected Blue reference but got: $result")
      }

      test("Example.getSingleton should not detect case classes") {
        val result = Example.getSingleton[Color.Red]
        assert(result == "<not a singleton>", s"Expected '<not a singleton>' but got: $result")
      }
    }
    ```

### `NamedTuple[A]`

Specialized view for named tuples (Scala 3.7+ only), providing access to fields and construction:

| Method                  | Result type          | Description           |
|-------------------------|----------------------|-----------------------|
| `nt.primaryConstructor` | `Method`             | primary constructor   |
| `nt.fields`             | `List[(String, ??)]` | field names and types |

!!! example "Inspecting named tuple fields"

    ```scala
    // file: src/main/scala/example/NamedTupleMacro.scala - part of NamedTuple inspect example
    //> using scala {{ scala.newest_3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import scala.quoted.*

    class NamedTupleMacro(q: Quotes) extends hearth.MacroCommonsScala3(using q) {

      def inspectNamedTuple[A: Type]: Expr[String] = Expr {
        NamedTuple.parse[A].toOption.fold("<not a named tuple>") { nt =>
          val fields = nt.fields
            .map { case (name, tpe) =>
              s"$name: ${tpe.plainPrint}"
            }
            .mkString(", ")
          s"fields: ($fields)"
        }
      }
    }
    object NamedTupleMacro {

      def inspectNamedTupleImpl[A: Type](using q: Quotes): Expr[String] =
        new NamedTupleMacro(q).inspectNamedTuple[A]
    }

    object Example {
      inline def inspectNamedTuple[A]: String = ${ NamedTupleMacro.inspectNamedTupleImpl[A] }
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of NamedTuple inspect example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("named tuple fields are detected") {
        val result = Example.inspectNamedTuple[(name: String, age: Int)]
        assert(result.contains("name"), s"Expected 'name' but got: $result")
        assert(result.contains("age"), s"Expected 'age' but got: $result")
      }

      test("non-named-tuple is not detected") {
        val result = Example.inspectNamedTuple[String]
        assert(
          result == "<not a named tuple>",
          s"Expected '<not a named tuple>'" +
          s" but got: $result"
        )
      }
    }
    ```

### `CaseClass[A]`

Specialized view for case classes, providing access to primary constructor and case fields:

| Method                      | Result type                       | Description             |
|-----------------------------|-----------------------------------|-------------------------|
| `cc.primaryConstructor`     | `Method`                          | primary constructor     |
| `cc.nonPrimaryConstructors` | `List[Method]`                    | other constructors      |
| `cc.caseFields`             | `List[Method]`                    | case class fields       |
| `cc.copyMethod()`           | `Option[Method.OnInstance.Of[A]]` | canonical `copy` method |

!!! note "Tuples are case classes"

    `TupleN` (`(A, B)`, `Tuple1[A]` .. `Tuple22[...]`) is a case class on both Scala versions. Since 0.4.6, on Scala 3
    so are generic tuples: `*:` chains ending in `EmptyTuple` or in a `TupleN` (`Int *: String *: EmptyTuple`,
    `Int *: (String, Boolean)`), which is also how tuples of more than 22 elements are typed. Their elements are
    flattened, in order, into a synthetic primary constructor with parameters `_1`..`_N` and synthetic case fields
    `_1`..`_N`, as on `TupleN`:

    - `construct` builds a `TupleN` for up to 22 elements and a `TupleXXL` (through `Tuple.fromArray`) above that,
      cast to the tuple's type,
    - `caseFieldValuesAt` reads each element with `productElement(index)` cast to the element type (a `TupleXXL` has
      no `_23` accessor), so element 23 and above can be read too,
    - `copyMethod()` is `None` (generic tuples have no `copy`).

    `EmptyTuple` is a `SingletonValue`, not a case class (`CaseClass.parse` tells you to use `SingletonValue`). A `*:`
    chain with an abstract tail (`Int *: Tuple`) has no known arity and is not a case class. Named tuples have their own
    view, `NamedTuple[A]` (above).

    A recursive type alias of a tuple (Scala 3) is the tuple it stands for: `type Tree = (Int, Option[Tree])` is a
    case class with fields `_1: Int` and `_2: Option[Tree]` (the recursive mention stays the alias), and so is a
    recursive alias of a `*:` chain; `type Node = (value: Int, next: Option[Node])` is a `NamedTuple`. `Type[Tree]`
    keeps printing as `Tree`, and `Type[Tree] =:= Type[(Int, Option[Tree])]` holds.

!!! warning "Private constructors and smart constructors"

    `construct` respects the visibility of the primary constructor: with the default `visibility = Everywhere` it gives
    `None` for `final case class Email private (value: String)`, and so does `AtCallSite` - unless the macro expands
    where Scala itself allows `new Email(...)`, e.g. inside the companion object. Only `Anywhere` builds it anyway, so
    do not pass `Anywhere` when constructing: a type with a private constructor usually has a smart constructor
    (`Email.from(value)`) that validates or normalizes the value, and building it directly would skip that.

    Scala 3's `Mirror.ProductOf[A].fromProduct` does not respect it: `summon[Mirror.ProductOf[Email]]
    .fromProduct(Tuple1("X@Y"))` builds an `Email` anywhere, bypassing `Email.from`. The Scala team recognized it as a
    bug to be fixed in a future version
    ([discussion](https://contributors.scala-lang.org/t/smart-constructors-bypassed-by-fromproduct-method-when-combined-with-mirrors/7586/32),
    [core team meeting notes](https://contributors.scala-lang.org/t/core-team-meeting-notes/7529/18)), but until then a
    Mirror-based derivation (e.g. a JSON decoder) can produce values that the type's own API would reject. A
    Hearth-based macro does not have this problem as long as it uses `construct` with `Everywhere` or `AtCallSite`: when
    the result is `None`, report an error (or call the smart constructor, e.g. through a configured or discovered
    companion method) instead of building the value.

    The visibility check is done by `construct`/`parConstruct`. A macro that calls `cc.primaryConstructor` itself
    (through `Method.fold` or the builder chain) gets no such check - a `Method` only describes what can be called - so
    it has to check `cc.primaryConstructor.isAvailable(AtCallSite)` first; otherwise the compiler rejects the generated
    code with a raw "constructor ... cannot be accessed" error instead of the macro's own message.

!!! tip "`cc.copyMethod()` for updating case class instances"

    `copyMethod` returns the compiler-synthesized `copy` — the instance method whose value-parameter clauses mirror the
    primary constructor (so it handles multiple parameter lists like `case class Boo(i: Int)(s: Int)` and generic case
    classes). It returns `None` when no such method is accessible — e.g. a `sealed abstract case class` (no `copy` is
    generated), or when `copy` is not visible under the requested scope.

    The optional `visibility: Accessible` parameter defaults to `AtCallSite`, the safe default for derivation: the
    method is returned only if `instance.copy(...)` would compile at the macro-expansion point. Pass `Everywhere` to
    require it to be public, or `Anywhere` to ignore accessibility. Because it is a builder chain, drive it as
    `copy.apply(instance)` → (type args, for generics) → `.apply(args)` → `.build()`; arguments you omit fall back to
    `copy`'s defaults (the original field values), so you only supply the fields you want to change.

!!! example "Constructing case class instances"

    ```scala
    // file: src/main/scala/example/CaseClassConstructMacro.scala - part of CaseClass ctor example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import hearth.fp.effect.MIO
    import hearth.fp.instances.*
    import hearth.fp.syntax.*

    trait CaseClassConstructMacro { this: hearth.MacroCommons =>

      private val IntType = Type.of[Int]
      private val StringType = Type.of[String]

      def constructCaseClass[A: Type]: Expr[String] = Expr {
        CaseClass.parse[A].toOption.fold("<no case class>") { caseClass =>
          val makeArgument: Parameter => MIO[Expr_??] = field => {
            import field.tpe.Underlying as FieldType
            implicit val IntType: Type[Int] = this.IntType
            implicit val StringType: Type[String] = this.StringType
            if (FieldType <:< Type[Int]) MIO.pure(Expr(0).as_??)
            else if (FieldType <:< Type[String]) MIO.pure(Expr(field.name).as_??)
            else MIO.fail(new Exception(
              s"Field ${field.name} has wrong type:" +
              s" ${field.tpe.plainPrint}"
            ))
          }
          val sequential = caseClass.construct(makeArgument).map { result =>
            result.fold("<failed to construct sequential>")(_.plainPrint)
          }
          val parallel = caseClass.parConstruct(makeArgument).map { result =>
            result.fold("<failed to construct parallel>")(_.plainPrint)
          }
          sequential
            .parMap2(parallel) { (sequential, parallel) =>
              s"sequential: $sequential, parallel: $parallel"
            }
            .unsafe
            .runSync
            ._2
            .fold(errors => s"<failed to construct: ${errors.mkString(", ")}>", identity)
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/CaseClassConstructMacroImpl.scala - part of CaseClass ctor example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def constructCaseClass[A]: String =
        macro CaseClassConstructMacroImpl
          .constructCaseClassImpl[A]
    }

    // Scala 2 adapter
    class CaseClassConstructMacroImpl(
        val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with CaseClassConstructMacro {

      def constructCaseClassImpl[A: c.WeakTypeTag]: c.Expr[String] =
        constructCaseClass[A]
    }
    ```

    ```scala
    // file: src/main/scala-3/example/CaseClassConstructMacroImpl.scala - part of CaseClass ctor example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def constructCaseClass[A]: String =
        ${ CaseClassConstructMacroImpl
          .constructCaseClassImpl[A] }
    }

    // Scala 3 adapter
    class CaseClassConstructMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          CaseClassConstructMacro
    object CaseClassConstructMacroImpl {

      def constructCaseClassImpl[A: Type](using q: Quotes): Expr[String] =
        new CaseClassConstructMacroImpl(q).constructCaseClass[A]
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of CaseClass ctor example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.constructCaseClass should construct case class instances") {
        case class Person(name: String, age: Int)

        val result = Example.constructCaseClass[Person]
        assert(result.contains("sequential: new Person(\"name\", 0)"))
        assert(result.contains("parallel: new Person(\"name\", 0)"))
      }
    }
    ```

!!! example "Extracting case class field values"

    ```scala
    // file: src/main/scala/example/CaseClassDeconstructMacro.scala - part of CaseClass deconstruct example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait CaseClassDeconstructMacro { this: hearth.MacroCommons =>

      def extractFields[A: Type](expr: Expr[A]): Expr[String] = Expr {
        CaseClass.parse[A].toOption.fold("<no case class>") { caseClass =>
          caseClass
            .caseFieldValuesAt(expr)
            .toList
            .sortBy(_._1)
            .map { case (name, value) =>
              s"$name: ${value.plainPrint}"
            }
            .mkString("(", ", ", ")")
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/CaseClassDeconstructMacroImpl.scala - part of CaseClass deconstruct example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def extractFields[A](expr: A): String =
        macro CaseClassDeconstructMacroImpl
          .extractFieldsImpl[A]
    }

    // Scala 2 adapter
    class CaseClassDeconstructMacroImpl(
        val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with CaseClassDeconstructMacro {

      def extractFieldsImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
        extractFields[A](expr)
    }
    ```

    ```scala
    // file: src/main/scala-3/example/CaseClassDeconstructMacroImpl.scala - part of CaseClass deconstruct example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def extractFields[A](
          inline expr: A
      ): String =
        ${ CaseClassDeconstructMacroImpl
          .extractFieldsImpl[A]('{ expr }) }
    }

    // Scala 3 adapter
    class CaseClassDeconstructMacroImpl(
        q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          CaseClassDeconstructMacro
    object CaseClassDeconstructMacroImpl {

      def extractFieldsImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[String] =
        new CaseClassDeconstructMacroImpl(q).extractFields[A](expr)
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of CaseClass deconstruct example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.extractFields should extract case class fields") {
        case class Person(name: String, age: Int)
        
        val person = Person("Alice", 30)
        val result = Example.extractFields(person)
        assert(result.contains("age:"))
        assert(result.contains("name:"))
      }
    }
    ```

### `Enum[A]`

Specialized view for sealed traits, Scala 3 enums, Java enums, or disjoint union types (Scala 3 only):

| Method                     | Result type                                | Description        |
|----------------------------|--------------------------------------------|--------------------|
| `enumm.directChildren`     | `ListMap[String, ??<:[Color]]`             | immediate subtypes |
| `enumm.exhaustiveChildren` | `Option[NonEmptyMap[String, ??<:[Color]]]` | all subtypes       |

!!! example "Pattern matching on sealed trait/enum values"

    ```scala
    // file: src/main/scala/example/EnumMatchMacro.scala - part of Enum match example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import hearth.fp.effect.MIO
    import hearth.fp.instances.*
    import hearth.fp.syntax.*

    trait EnumMatchMacro { this: hearth.MacroCommons =>

      private val StringType = Type.of[String]

      def matchEnum[A: Type](expr: Expr[A]): Expr[String] =
        Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
          implicit val StringType: Type[String] = this.StringType
          val handle: Expr_??<:[A] => MIO[Expr[String]] = matched => {
            import matched.{Underlying as Subtype, value as matchedExpr}
            MIO.pure(Expr(
              s"subtype name: " +
              s"${Subtype.plainPrint}, " +
              s"expr: ${matchedExpr.plainPrint}"
            ))
          }
          val sequential = enumm
            .matchOn(expr)(handle)
            .map(_.getOrElse(Expr("<failed to perform exhaustive match>")))
          val parallel = enumm
            .parMatchOn(expr)(handle)
            .map(_.getOrElse(Expr("<failed to perform exhaustive match>")))
          sequential
            .parMap2(parallel) { (sequential, parallel) =>
              Expr.quote {
                s"sequential: ${Expr.splice(sequential)}, parallel: ${Expr.splice(parallel)}"
              }
            }
            .unsafe
            .runSync
            ._2
            .fold(errors => Expr(s"<failed to construct: ${errors.mkString(", ")}>"), identity)
        }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/EnumMatchMacroImpl.scala - part of Enum match example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def matchEnum[A](expr: A): String = macro EnumMatchMacroImpl.matchEnumImpl[A]
    }

    // Scala 2 adapter
    class EnumMatchMacroImpl(
        val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with EnumMatchMacro {

      def matchEnumImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
        matchEnum[A](expr)
    }
    ```

    ```scala
    // file: src/main/scala-3/example/EnumMatchMacroImpl.scala - part of Enum match example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def matchEnum[A](
          inline expr: A
      ): String =
        ${ EnumMatchMacroImpl
          .matchEnumImpl[A]('{ expr }) }
    }

    // Scala 3 adapter
    class EnumMatchMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          EnumMatchMacro
    object EnumMatchMacroImpl {

      def matchEnumImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[String] =
        new EnumMatchMacroImpl(q).matchEnum[A](expr)
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of Enum match example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    sealed trait Color
    object Color {
      case class Red(value: Int) extends Color
      case object Blue extends Color
    }

    final class ExampleSpec extends munit.FunSuite {

      test("Example.matchEnum should match on sealed trait values") {
        
        val red: Color = Color.Red(42)
        val result = Example.matchEnum(red)
        assert(result.contains("subtype name:"))
        assert(result.contains("Red"))
      }
    }
    ```

This generates pattern matching over all direct children:

```scala
// Generated code:
colorExpr match {
  case red: Red.type => handleColor(red)
  case Green(value) => handleColor(Green(value))
  case Blue => handleColor(Blue)
}
```

#### Which `matchOn` to use?

There are two versions of `matchOn` (and of `parMatchOn`). **Start with `matchOn(value)`**, and move to
`matchOn(value, cases)` when you need something from the table below.

`matchOn(value)(handle)` is the simplified one: every direct child gets its own `case`, and `handle` generates the code
for each of them. There is nothing to configure. A sealed trait nested in `A` is one of these children. If `handle`
derives the code recursively, then the nested trait's own instance is used when there is one, and otherwise the nested
trait gets a `match` of its own inside that `case`. For many macros (`Show`, `Eq`, `Hash`...) that is all they need.

`matchOn(value, cases)(handle)` (since 0.4.7) lets the macro decide what the cases are before any code is generated.
`enumm.cases` is the same starting point - one case per direct child - and every method called on it changes one thing:

| Your macro needs to...                                                                                        | Use                                            |
|---------------------------------------------------------------------------------------------------------------|------------------------------------------------|
| generate different code for each direct child                                                                 | `matchOn(value)`                               |
| treat the subtypes of a nested sealed trait like direct children, e.g. write them under their own names       | `cases.expandAll`                              |
| as above, but keep a nested sealed trait as one case if there is an instance for it                           | `cases.expandWhere(nested => !hasInstance(nested))` |
| use code provided by users for some types, also for intermediate ones                                         | `cases.withCasesFor(types)`                    |
| generate one piece of code for several subtypes                                                               | `cases.groupWhere(subtype => Option("name"))`  |
| make the same decisions where there is no value to match on: in a decoder, a schema, a generator              | `cases.toList`                                 |
| choose the result type after seeing the results for all the cases                                             | `matchCases(cases)`                            |
| support several subtypes with the same simple name                                                            | `matchOn(value, enumm.cases)`                  |
| support a [non-abstract sealed class](#non-abstract-sealed-classes) as `A`                                    | `cases.withRemainders(policy)`                 |

The last two rows are limitations of the simplified version: only one of the subtypes with the same simple name gets a
`case`, and the instances of `A` itself have none, so the other ones are a `MatchError` at runtime.

Until you configure something, moving from one to the other changes the generated cases only for the hierarchies from the
last two rows, and for a child that is also a subtype of another child (`case class X() extends A with Nested`): it is left to
the case of that other child. The handler receives the same typed value:

```scala
enumm.parMatchOn[MIO, String](value) { matched =>
  import matched.{Underlying as Subtype, value as subtypeValue}
  derive[Subtype](subtypeValue)
} // MIO[Option[Expr[String]]]

enumm.parMatchOn[MIO, String](value, enumm.cases) {
  case Enum.Matched.Subtype(_, matched) =>
    import matched.{Underlying as Subtype, value as subtypeValue}
    derive[Subtype](subtypeValue)
  case Enum.Matched.Group(_, _) => ??? // only if groupWhere was used
} // MIO[Either[String, Expr[String]]], with the reason when there is no match
```

### Nested sealed types and grouped cases

`directChildren` lists one level: a sealed trait nested in another one is a child itself. A macro might have to decide
whether such a trait should be handled as a whole or split into its subtypes - and to make the same decision where there
is no value to match on (decoders, schemas). `Enum.Cases` (since 0.4.7) is that decision as a value:

| Method                                              | Description                                                                                          |
|-----------------------------------------------------|------------------------------------------------------------------------------------------------------|
| `enumm.cases`                                       | one case per direct child                                                                            |
| `enumm.casesInOrder(ChildrenOrder.ByName)`          | as above, in an order that is the same in every build, also for nested sealed types                  |
| `cases.expandWhere(subtype => Boolean)`             | replaces the accepted nested sealed types with their children, recursively                           |
| `cases.expandAll`                                   | leaves only                                                                                          |
| `cases.withCasesFor(types)`                         | gives each type its own case and removes the cases it covers (e.g. for overrides provided by a user) |
| `cases.groupWhere(subtype => Option[String])`       | merges the subtypes with the same name of a group into one case                                      |
| `cases.toList`                                      | `List[Enum.Case[A]]` in the order of children, each with a `name` and its `subtypes`                 |
| `cases.subtypes`                                    | all the subtypes of all the cases                                                                    |
| `cases.unsupportedReason`                           | why there would be no `match`, for decoders, schemas etc. (see non-abstract sealed classes below)    |
| `cases.caseOf[B]`                                   | the case that handles `B`                                                                            |
| `enumm.matchOn(value, cases)(handle)`/`parMatchOn`  | `match` with these cases                                                                             |
| `enumm.matchCases(cases)(handle)`/`parMatchCases`   | only the `MatchCase`s, for when the type of the whole `match` depends on the results of all of them  |

Every value has a case and no case is unreachable, whichever methods were used:

 - a narrower type is matched before a wider one,
 - a child that is also a subtype of another case (`case class X() extends Root with Nested`) has no case of its own,
   unless it is passed to `withCasesFor`,
 - a non-abstract sealed class - a nested one when it is expanded, or `A` itself - has a case for its own instances (see
   [below](#non-abstract-sealed-classes)),
 - subtypes that are impossible for known type arguments (`IntLit extends Expr[Int]` in `Expr[String]`) have no case.
   In macros for type classes of `F[_]` use `F[A]` with the type parameter `A` of the generated method rather than a
   placeholder like `F[Any]`, for which `IntLit` is impossible,
 - subtypes sharing a simple name are all present (`directChildren` contains only one of them, so `matchOn(value)`
   without `cases` misses the other ones).

The result is `F[Either[String, Expr[B]]]`: `Left` is the reason why there is no `match` (there are no cases, or a class is
[not supported](#non-abstract-sealed-classes)). Hearth does not report it, so the macro stays in control: it can recover
from it, or pass it to e.g. `MIO.fail`, to be reported together with other errors.

`handle` receives one of:

 - `Enum.Matched.Subtype(matchedCase, value)`, where `value: Expr_??<:[A]` is typed as the subtype,
 - `Enum.Matched.Group(matchedCase, value)`, where `value: Expr[A]`, because it might be any of the grouped subtypes.
   `valueAs[B]` returns it typed as `B` if all of them are subtypes of `B`, and `valueAsUnion` returns it typed as their
   union (Scala 3 only, always `None` on Scala 2). Names cannot be bound inside of pattern alternatives, so there is no
   way to have a separate value for each subtype.

#### Non-abstract sealed classes

A `sealed class` which is not `abstract` can have instances that are none of its children. By default `matchOn` and
`matchCases` do not generate a `match` for such a class, they return `Left` with the reason. A macro that can support it
decides with `cases.withRemainders`:

| `Enum.RemainderPolicy` | Result                                                                                           |
|------------------------|--------------------------------------------------------------------------------------------------|
| `Fail` (default)       | `Left(reason)`, which tells to make the class abstract; `handle` is not called                   |
| `Handle`               | `handle` receives it as `Enum.Matched.Subtype` with `matchedCase.isRemainder`                    |
| `Skip`                 | no case is generated, so such an instance is a `MatchError` at runtime                           |

```scala
cases.withRemainders { tpe =>
  import tpe.Underlying as SealedClass
  // sealed case class Base(value: Int)
  if (CaseClass.parse[SealedClass].toOption.isDefined) Enum.RemainderPolicy.Handle
  else if (config.allowMatchErrors) Enum.RemainderPolicy.Skip
  else Enum.RemainderPolicy.Fail
}
```

In `handle` use the code for classes that are not sealed (a case class, a Java bean, ...). Do not use the full recursive
derivation: the type is still sealed, so it would never end. To report the error together with the ones from other
subtypes, use `Handle` and fail in `handle`.

#### Instances of nested sealed types in type class derivation

When `sealed trait Bird extends Animal` has its own instance of the derived type class, users expect it to be used for
every `Bird`, also when the instance for `Animal` is derived. So for each nested sealed type:

 1. only **summon** an instance. If there is one, it handles the whole nested type, and its subtypes need no cases,
 2. if there is none, expand the nested type, and use the full recursive derivation for its subtypes.

Do not ask the full derivation whether it can handle the nested type: it can, so nothing would ever be expanded. If the
type class has an automatic derivation available as an implicit, exclude it from the summoning with
`summonExprIgnoring` for the same reason - otherwise your own macro is found as an "instance" of every nested type.

Use the same `cases` in the encoder, the decoder and the schema, or they will not agree about the names of the subtypes.

!!! example "Using an instance of a nested sealed trait, when there is one"

    ```scala
    // file: src/main/scala/example/DescribeMacro.scala - part of nested instances example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    package example

    import hearth.fp.effect.MIO
    import hearth.fp.instances.*
    import hearth.fp.syntax.*

    trait Describe[A] {
      def describe(value: A): String
    }

    trait DescribeMacro { this: hearth.MacroCommons =>

      private val StringType = Type.of[String]
      private def DescribeType[A: Type]: Type[Describe[A]] = Type.of[Describe[A]]

      private def summonDescribe[A: Type]: Option[Expr[Describe[A]]] =
        // an implicit macro deriving Describe would have to be excluded here, with summonExprIgnoring
        DescribeType[A].summonExpr.toOption

      def describeValue[A: Type](value: Expr[A]): Expr[String] =
        describeRecursively[A](value).unsafe.runSync._2
          .fold(errors => Environment.reportErrorAndAbort(errors.toList.mkString(", ")), identity)

      private def describeRecursively[A: Type](value: Expr[A]): MIO[Expr[String]] = {
        implicit val StringType: Type[String] = this.StringType
        summonDescribe[A] match {
          case Some(instance) => MIO.pure(callDescribe[A](instance, value))
          case None           =>
            Enum.parse[A].toOption match {
              case Some(enumm) =>
                val cases = enumm.cases.expandWhere { nested =>
                  import nested.Underlying as Nested
                  summonDescribe[Nested].isEmpty
                }
                enumm
                  .parMatchOn[MIO, String](value, cases) {
                    case Enum.Matched.Subtype(_, matched) =>
                      import matched.{Underlying as Subtype, value as subtypeValue}
                      describeRecursively[Subtype](subtypeValue)
                    case Enum.Matched.Group(_, _) =>
                      MIO.fail(new Exception("groupWhere was not used"))
                  }
                  .flatMap {
                    case Right(result) => MIO.pure(result)
                    case Left(reason)  => MIO.fail(new Exception(reason))
                  }
              case None => MIO.pure(derivedName[A])
            }
        }
      }

      private def callDescribe[A: Type](
          instance: Expr[Describe[A]],
          value: Expr[A]
      ): Expr[String] = Expr.quote {
        Expr.splice(instance).describe(Expr.splice(value))
      }

      private def derivedName[A: Type]: Expr[String] =
        Expr("derived " + Type[A].shortName)
    }
    ```

    ```scala
    // file: src/main/scala-2/example/DescribeMacroImpl.scala - part of nested instances example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    package example

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def describe[A](value: A): String = macro DescribeMacroImpl.describeImpl[A]
    }

    // Scala 2 adapter
    class DescribeMacroImpl(val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with DescribeMacro {

      def describeImpl[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[String] =
        describeValue[A](value)
    }
    ```

    ```scala
    // file: src/main/scala-3/example/DescribeMacroImpl.scala - part of nested instances example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    package example

    import scala.quoted.*

    object Example {
      inline def describe[A](inline value: A): String =
        ${ DescribeMacroImpl.describeImpl[A]('{ value }) }
    }

    // Scala 3 adapter
    class DescribeMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          DescribeMacro
    object DescribeMacroImpl {

      def describeImpl[A: Type](value: Expr[A])(using q: Quotes): Expr[String] =
        new DescribeMacroImpl(q).describeValue[A](value)
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of nested instances example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    package example

    sealed trait Animal
    case class Dog(name: String) extends Animal

    sealed trait Bird extends Animal
    object Bird {
      implicit val describeBird: Describe[Bird] = new Describe[Bird] {
        def describe(value: Bird): String = s"bird: $value"
      }
    }
    case class Parrot(words: Int) extends Bird
    case object Kiwi extends Bird

    sealed trait Fish extends Animal
    case class Salmon(length: Int) extends Fish

    final class ExampleSpec extends munit.FunSuite {

      test("the instance of a nested sealed trait handles all its subtypes") {
        def describe(animal: Animal): String = Example.describe(animal)

        assertEquals(describe(Parrot(3)), "bird: Parrot(3)")
        assertEquals(describe(Kiwi), "bird: Kiwi")
        // no instance for Fish, so its subtypes are handled one by one
        assertEquals(describe(Salmon(70)), "derived Salmon")
        assertEquals(describe(Dog("Rex")), "derived Dog")
      }
    }
    ```

### Union types (Scala 3 only)

On Scala 3, union types (`A | B`) are supported through the same `directChildren`/`exhaustiveChildren`
pipeline used by sealed traits and enums. Use `Type.isUnionType` to detect them. Disjoint unions are also
recognized by `Enum.parse`, so `matchOn`/`parMatchOn` work on them just like on sealed traits and enums.

`directChildren` returns `Some` for **disjoint** unions — those whose members can be reliably
distinguished at runtime via pattern matching. Class-tested members must have unrelated runtime classes
(primitives are compared after boxing, since union values are boxed), while stable singleton members
(literal types, case objects, parameterless Scala 3 enum cases) are matched by value and are exempt
from the runtime-class requirement:

| Union type                          | `directChildren`             | Reason                                              |
|-------------------------------------|------------------------------|-----------------------------------------------------|
| `String \| Int`                     | `Some(String, Int)`          | unrelated runtime classes                           |
| `Boolean \| Double`                 | `Some(Boolean, Double)`      | unrelated runtime classes                           |
| `String \| Int \| Boolean`          | `Some(String, Int, Boolean)` | nested unions are flattened                         |
| `Color.Red.type \| Color.Blue.type` | `Some(Red, Blue)`            | singletons are matched by value                     |
| `Color.Red.type \| String`          | `Some(Red, String)`          | singleton + unrelated class                         |
| `String \| AnyRef`                  | `None`                       | subtype overlap (`String <:< AnyRef`)               |
| `List[Int] \| List[String]`         | `None`                       | same runtime class (both are `List`)                |
| `List[Int] \| Seq[String]`          | `None`                       | related runtime classes (`List <: Seq`)             |
| `Int \| java.lang.Integer`          | `None`                       | same runtime class after boxing                     |
| `Nothing \| String`                 | `None`                       | `Nothing` filtered out, leaving 1 member            |
| `String \| String`                  | `None`                       | duplicate, leaving 1 member                         |
| `OpaqueId \| String`                | `Some(OpaqueId, String)`     | opaque type tested by its underlying `Long`         |
| `OpaqueId \| Long`                  | `None`                       | same runtime class after unwrapping the opaque type |

Members that a runtime class test cannot tell apart (`List[Int] | List[String]`, abstract types, type parameters)
are still accepted when the user provides an implicit `scala.reflect.TypeTest[Union, Member]` for each of them at
the macro call site - it acts as the runtime discriminator. Two methods help to handle such unions (since 0.4.0):

| Companion method                         | Extension method                         | Result type      | Description                                                            |
|------------------------------------------|------------------------------------------|------------------|------------------------------------------------------------------------|
| `Type.unionMemberRequiresTypeTest[A, B]` | `Type[A].unionMemberRequiresTypeTest[B]` | `Boolean`        | whether member `B` of union `A` has to be matched with a `TypeTest`    |
| `Type.unionRefusalReason[A]`             | `Type[A].unionRefusalReason`             | `Option[String]` | why `directChildren` refused union `A`, naming the missing `TypeTest`s |

`unionRefusalReason` is meant for error messages: when `directChildren` returns `None` for a union, it tells the user
which `TypeTest` instances to provide (it is `None` when there is no such fix, e.g. for `String | AnyRef`).
`Enum.parse`/`matchOn` use `TypeTest`s automatically. If you build a `match` yourself with
[`MatchCase`](#matchcase), use `MatchCase.typeTestMatch[A, B]` (instead of `MatchCase.typeMatch[B]`) for the members
where `unionMemberRequiresTypeTest` is `true` - it generates `case b @ tt(_) =>` using the summoned
`TypeTest[A, B]`, and fails if there is none.

On Scala 2, `isUnionType` always returns `false`, `directChildren` is not affected, `unionMemberRequiresTypeTest` is
always `false` and `unionRefusalReason` is always `None`.

!!! example "Inspecting union types in a macro"

    ```scala
    // file: src/main/scala/example/UnionInspectMacro.scala - part of Union type inspection example
    //> using scala {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import scala.quoted.*

    class UnionInspectMacro(q: Quotes) extends hearth.MacroCommonsScala3(using q) {

      def inspectUnion[A: Type]: Expr[String] = {
        val isUnion = Type[A].isUnionType
        val children = Type[A].directChildren
          .map(_.keys.mkString(", "))
          .getOrElse("<none>")
        Expr(s"isUnionType=${isUnion}, directChildren=${children}")
      }
    }
    object UnionInspectMacro {

      def inspectUnionImpl[A: Type](using q: Quotes): Expr[String] =
        new UnionInspectMacro(q).inspectUnion[A]
    }

    object Example {
      inline def inspectUnion[A]: String = ${ UnionInspectMacro.inspectUnionImpl[A] }
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of Union type inspection example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("disjoint union type String | Int is recognized") {
        val result = Example.inspectUnion[String | Int]
        assert(result.contains("isUnionType=true"))
        assert(result.contains("java.lang.String"))
        assert(result.contains("scala.Int"))
      }

      test("non-disjoint union List[Int] | List[String] returns no children") {
        val result = Example.inspectUnion[List[Int] | List[String]]
        assert(result.contains("isUnionType=true"))
        assert(result.contains("directChildren=<none>"))
      }

      test("non-union type is not recognized as union") {
        val result = Example.inspectUnion[String]
        assert(result.contains("isUnionType=false"))
      }
    }
    ```

### `JavaBean[A]`

Specialized view for Java Beans (POJOs with default constructor and setters):

| Method                    | Result type    | Description         |
|---------------------------|----------------|---------------------|
| `bean.defaultConstructor` | `Method`       | nullary constructor |
| `bean.beanGetters`        | `List[Method]` | getter methods      |
| `bean.beanSetters`        | `List[Method]` | setter methods      |

!!! example "Constructing JavaBean without setters"

    ```scala
    // file: src/main/scala/example/JavaBeanConstructMacro.scala - part of JavaBean ctor example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait JavaBeanConstructMacro { this: hearth.MacroCommons =>

      def constructJavaBean[A: Type]: Expr[String] = Expr {
        JavaBean.parse[A].toOption.fold("<no java bean>") { javaBean =>
          javaBean.constructWithoutSetters()
            .fold("<failed to construct>")(_.plainPrint)
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/JavaBeanConstructMacroImpl.scala - part of JavaBean ctor example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def constructJavaBean[A]: String =
        macro JavaBeanConstructMacroImpl
          .constructJavaBeanImpl[A]
    }

    // Scala 2 adapter
    class JavaBeanConstructMacroImpl(
        val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with JavaBeanConstructMacro {

      def constructJavaBeanImpl[A: c.WeakTypeTag]: c.Expr[String] =
        constructJavaBean[A]
    }
    ```

    ```scala
    // file: src/main/scala-3/example/JavaBeanConstructMacroImpl.scala - part of JavaBean ctor example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def constructJavaBean[A]: String =
        ${ JavaBeanConstructMacroImpl
          .constructJavaBeanImpl[A] }
    }

    // Scala 3 adapter
    class JavaBeanConstructMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          JavaBeanConstructMacro
    object JavaBeanConstructMacroImpl {

      def constructJavaBeanImpl[A: Type](using q: Quotes): Expr[String] =
        new JavaBeanConstructMacroImpl(q).constructJavaBean[A]
    }
    ```

    ```java
    // file: src/test/java/example/PersonBean.java - part of JavaBean ctor example
    //> using target.scope test

    class PersonBean {
      public PersonBean() { }
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of JavaBean ctor example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.constructJavaBean should construct JavaBean without setters") {
        val result = Example.constructJavaBean[PersonBean]
        assert(result.contains("new"))
      }
    }
    ```

!!! example "Constructing JavaBean with setters"

    ```scala
    // file: src/main/scala/example/JavaBeanSettersMacro.scala - part of JavaBean setters example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    import hearth.fp.effect.MIO
    import hearth.fp.instances.*
    import hearth.fp.syntax.*

    trait JavaBeanSettersMacro { this: hearth.MacroCommons =>

      private val booleanType: Type[Boolean] = Type.of[Boolean]
      private val intType: Type[Int] = Type.of[Int]
      private val stringType: Type[String] = Type.of[String]

      def constructWithSetters[A: Type]: Expr[String] = Expr {
        JavaBean.parse[A].toOption.fold("<no java bean>") { javaBean =>
          val setField: (String, Parameter) => MIO[Expr_??] = (name, input) => {
            import input.tpe.Underlying as FieldType
            implicit val BooleanType: Type[Boolean] = booleanType
            implicit val IntType: Type[Int] = intType
            implicit val StringType: Type[String] = stringType
            if (FieldType <:< Type[Boolean]) MIO.pure(Expr(true).as_??)
            else if (FieldType <:< Type[Int]) MIO.pure(Expr(0).as_??)
            else if (FieldType <:< Type[String]) MIO.pure(Expr(name).as_??)
            else MIO.fail(new Exception(
              s"Field $name has wrong type:" +
              s" ${input.tpe.plainPrint}"
            ))
          }
          val sequential = javaBean.constructWithSetters(setField).map { result =>
            result.fold("<failed to construct with setters>")(_.plainPrint)
          }
          val parallel = javaBean.parConstructWithSetters(setField).map { result =>
            result.fold("<failed to construct with setters>")(_.plainPrint)
          }
          sequential
            .parMap2(parallel) { (sequential, parallel) =>
              s"sequential:\n$sequential\nparallel:\n$parallel"
            }
            .unsafe
            .runSync
            ._2
            .fold(errors => s"<failed to construct: ${errors.mkString(", ")}>", identity)
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/JavaBeanSettersMacroImpl.scala - part of JavaBean setters example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def constructWithSetters[A]: String =
        macro JavaBeanSettersMacroImpl
          .constructWithSettersImpl[A]
    }

    // Scala 2 adapter
    class JavaBeanSettersMacroImpl(
        val c: blackbox.Context)
        extends hearth.MacroCommonsScala2
        with JavaBeanSettersMacro {

      def constructWithSettersImpl[A: c.WeakTypeTag]: c.Expr[String] =
        constructWithSetters[A]
    }
    ```

    ```scala
    // file: src/main/scala-3/example/JavaBeanSettersMacroImpl.scala - part of JavaBean setters example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    object Example {
      inline def constructWithSetters[A]: String =
        ${ JavaBeanSettersMacroImpl
          .constructWithSettersImpl[A] }
    }

    // Scala 3 adapter
    class JavaBeanSettersMacroImpl(q: Quotes)
        extends hearth.MacroCommonsScala3(using q),
          JavaBeanSettersMacro
    object JavaBeanSettersMacroImpl {

      def constructWithSettersImpl[A: Type](using q: Quotes): Expr[String] =
        new JavaBeanSettersMacroImpl(q).constructWithSetters[A]
    }
    ```

    ```java
    // file: src/test/java/example/PersonBean.java - part of JavaBean setters example
    //> using target.scope test

    class PersonBean {
      public PersonBean() { }

      private String name;
      public void setName(String name) { this.name = name; }

      private int age;
      public void setAge(int age) { this.age = age; }
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of JavaBean setters example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {

      test("Example.constructWithSetters should construct JavaBean with setters") {
        val result = Example.constructWithSetters[PersonBean]
        assert(result.contains("setName"))
        assert(result.contains("setAge"))
      }
    }
    ```

This generates code like:

```scala
{
  val bean = new PersonBean()
  bean.setName(nameValue)
  bean.setAge(ageValue)
  bean
}
```

### `AnonymousInstance[A]`

Specialized view for creating anonymous subtypes at compile time — `new Foo with Bar { override def ... }`.
Use cases include mockito-style mocking and compile-time proxy generation.

**Parsing:**

| Method                                         | Result type                             | Description                  |
|------------------------------------------------|-----------------------------------------|------------------------------|
| `AnonymousInstance.parse[A]`                   | `ClassViewResult[AnonymousInstance[A]]` | single parent type           |
| `AnonymousInstance.parseWithMixins[A](mixins)` | `ClassViewResult[AnonymousInstance[A]]` | with additional trait mixins |

Rejects: `final` types, `sealed` types, inaccessible types, types with inaccessible constructors,
more than one class parent.

**Method classification:**

| Field                 | Type                         | Description                                 |
|-----------------------|------------------------------|---------------------------------------------|
| `ai.mustOverride`     | `List[ClassifiedMethod]`     | abstract methods (must be overridden)       |
| `ai.mayOverride`      | `List[ClassifiedMethod]`     | concrete non-final methods (can override)   |
| `ai.cannotOverride`   | `List[ClassifiedMethod]`     | `final` methods (cannot override)           |
| `ai.diamondConflicts` | `List[ClassifiedMethod]`     | conflicting implementations from parents    |
| `ai.classParent`      | `Option[(??, List[Method])]` | class parent type + accessible constructors |
| `ai.traitParents`     | `List[??]`                   | trait parent types                          |

**Construction:**

```scala
ai.construct(
  constructor = Some(ctor),      // which constructor (if class parent)
  constructorArgs = Map(...),    // constructor arguments
  overrides = Map(               // keyed by UntypedMethod, not name
    method1.asUntyped -> new OverrideBody {
      def apply(ctx: OverrideContext): Expr_?? = {
        // ctx.self      — this reference (Expr_?? with novel anonymous type)
        // ctx.method    — the method being overridden
        // ctx.parameters — parameter values as expressions
        // ctx.returnType — resolved return type
        Expr(42).as_??
      }
    }
  )
): Either[NonEmptyVector[String], Expr[A]]
```

Errors are accumulated (multiple missing overrides, conflicting methods) and returned as `NonEmptyVector[String]`.

An abstract `var` can be implemented only on Scala 2, where its getter and setter (`name_=`) are overridden like any
other methods. Scala 3 accepts only a concrete `var` as an implementation of an abstract `var`, and a macro cannot
synthesize one together with its setter, so `construct` returns an error naming the `var` instead.

**Refined types and abstract type members** (since 0.4.6):

`A` can be a refinement (`Alg[F] { type T = String }`, also through an alias like
`type Aux[F[_], T0] = Alg[F] { type T = T0 }`) or an intersection: the anonymous class extends its parts, and every type
member that the refinement fixes to an alias is defined in it (`type T = String`, `type TC[X] = Ordering[X]`).

`ai.abstractTypeMembers: List[AnonymousInstance.TypeMember]` lists the abstract type members of the parents (`name`,
`declaredIn`, `isFixed` - fixed by the refinement of `A`, `isTypeConstructor` - takes type parameters). A member that
the refinement does not fix needs a definition, passed to the 4-argument `construct`:

```scala
// trait Alg[F[_]] { type T; def get: F[T] } - wrapping `source: Expr[Alg[G]]` (a stable reference: a val/parameter)
ai.construct(
  constructor = None,
  constructorArgs = Map.empty,
  overrides = overrides,
  typeMemberDefinitions = ai.abstractTypeMembers.filterNot(_.isFixed).map { member =>
    member.name -> AnonymousInstance.TypeMemberDefinition.SameAsIn(source.as_??) // type T = source.T
  }.toMap
)
```

| Definition                                             | Generates                                 | Works for                                    |
|--------------------------------------------------------|-------------------------------------------|----------------------------------------------|
| `AnonymousInstance.TypeMemberDefinition.Alias(tpe)`    | `type T = tpe`                            | members without type parameters              |
| `AnonymousInstance.TypeMemberDefinition.SameAsIn(src)` | `type T = src.T` (`type F[X] = src.F[X]`) | any member; `src` must be a stable reference |

A missing definition (`Missing definition of abstract type member: T ...`), a definition of a member that the refinement
already fixes, or of a name that is not an abstract type member is reported in the `Left`. Inside an override the member
is referred to through the new instance (`F[this.T]`), so a body returning `source.get: F[source.T]` (or, for a fixed
member, `F[String]`) conforms to it; on Scala 2 Hearth casts the body to the member's type, so the body can also be
typed with the parent's projection (`F[Alg[F]#T]`) that `ctx.returnType` gives for a member that is not fixed.

## `Position`

Represents a source code location (corresponds to `c.universe.Position` on Scala 2, `quotes.reflect.Position` on Scala 3):

| Property / Method     | Result type                  | Example result                       | Description                                       |
|-----------------------|------------------------------|--------------------------------------|---------------------------------------------------|
| `pos.file`            | `Option[java.nio.file.Path]` |                                      | source file path                                  |
| `pos.fileName`        | `Option[String]`             |                                      | file name only (no path)                          |
| `pos.line`            | `Int`                        |                                      | line number                                       |
| `pos.column`          | `Int`                        |                                      | column number                                     |
| `pos.offset`          | `Int`                        |                                      | character offset from file start                  |
| `pos.prettyPrint`     | `String`                     | `"MyFile.scala:42:10"`               | short format with filename                        |
| `pos.prettyPrintLong` | `String`                     | `"/full/path/to/MyFile.scala:42:10"` | full path format                                  |
| `pos.sourceCode`      | `Option[String]`             | `"a + b"`                            | source text spanned by the position (since 0.4.0) |

Positions can be compared and sorted:

```scala
positions.sorted  // sorts by file path, then offset
```

!!! tip

    When returning `line` or `column`, Hearth adjusts the values because:

     - Scala 2 macro positions are 1-indexed while
     - Scala 3 macro positions are 0-indexed
    
    but when pointing to an actual file location the Scala 3 error printer already adjusts them.

    However, another adjustment is needed for `Environment.currentPosition` since:

     - Scala 2 points to the beginning of the `macroMethod` name
       ```scala
       someInstance.someMacroMethod
       //           ^ position of macro expansion on Scala 2
       ```
     - but on Scala 3 it depends on the arity of the method!
       ```scala
       someInstance.someMacroMethod
       //           ^ position of macro expansion on Scala 3 when nullary
       someInstance.someMacroMethodWithArgs(argument)
       //                                   ^
       // Scala 3 macro position (non-nullary)
       ```

    Hearth aligns `.line` and `.column` to point to the first letter of the macro method name for calls on an
    instance or imported methods, so `Environment.isExpandedAt` behaves the same on both versions. For a call through
    a prefix such as `MyObject.macroMethod(...)` Scala 3 still reports the column of `MyObject`, so prefer
    `"File.scala:line"` (without a column) when selecting an expansion.

## Versions

Sometimes it helps to be able tell what kind of Scala or JDK version are we using, and display/compare it in the runtime:
e.g. for some feature discoverability. Hearth offers several utilities for that.

### `JDKVersion`

`runtimeJDKVersion` is the JDK running the code (JVM only - on Scala.js/Native it fails at link time),
`compiletimeJDKVersion` the JDK running the compiler. The major version is always `1` (JDK 21 is `JDKVersion(1, 21)`).

!!! example

    ```scala
    hearth.JDKVersion.runtimeJDKVersion // e.g. JDKVersion(major = 1, minor = 21)
    hearth.JDKVersion.compiletimeJDKVersion
    ```

For obvious reasons, we do not recommend using it for production code in multiplatform projects.

### `ScalaVersion`

`byJVMRuntime` is the Scala version of the standard library on the runtime classpath (JVM only - on Scala.js/Native
it fails at link time), `byCompileTime` the version of the compiler that compiled the call site.

On Scala 3 `byJVMRuntime` reads the version from the name of the Scala 3 library's jar, or from the Scala 3 compiler
(`dotty.tools.dotc.config.Properties`) when it is on the classpath. It never answers with
`scala.util.Properties.versionNumberString` there, because before Scala 3.8 that is the version of the Scala 2.13
standard library Scala 3 uses ([Scala FAQ](https://docs.scala-lang.org/tutorials/FAQ/index.html#i-want-scala-3-why-does-versionnumberstring-say-im-on-213)):
when neither is available (e.g. the library was repackaged into a fat JAR) it throws.

Inside a macro, use `Environment.currentScalaVersion` - on Scala 3 it is read from the compiler expanding the macro.

!!! example

    ```scala
    hearth.ScalaVersion.byJVMRuntime // ScalaVersion(major = 2, minor = 13, patch = 16)
    hearth.ScalaVersion.byCompileTime
    ```

### `LanguageVersion`

Determines whether we have Scala 2.13 or Scala 3 in the current macro expansion.

!!! example

    ```scala
    // LanguageVersion.Scala2_13
    // or LanguageVersion.Scala3
    hearth.ScalaVersion.byJVMRuntime
      .toLanguageVersion
    hearth.LanguageVersion.byHearth
    ```

It's convenient to have a dedicated enum for that instead of comparing numbers of `ScalaVersion` by hand.

### `Platform`

Determines whether we have Scala/Scala.js/Scala Native during the macro expansion.

!!! example

    ```scala
    hearth.Platform.byHearth
    ```

While we can use separare sources for each of them, sometimes it's good enough to make a check in the runtime.

### `HearthVersion`

Determines Hearth's version number, [`LanguageVersion`](#languageversion) and [`Platform`](#platform) at once.

!!! example

    ```scala
    // HearthVersion(
    //   version = "{{ hearth_version() }}",
    //   languageVersion = ...,
    //   Platform.Jvm)
    HearthVersion.byHearthLibrary
    ```

Useful for e.g. error reporting.

## `data.Data`

Sometimes it's convenient to pass several values as one. It's useful to e.g. parse inputs into one value, or return
multiple values from a macro fixture to check several assumptions without extra macro-creation overhead.

`hearth.data.Data` is a JSON-like data structure that behaves like a `Map[String, Data] | List[Data] | Boolean | Int | Long | Float | Double | String | null`.

It has utilities:

 - for parsing `List[String]` into it (e.g. [`-Xmacro-settings`](#macro-settings)) - which is useful for introducing namespaces, and grouping settings together,
   because in the macro we can obtain them as `Map`s and `List`s of values
 - and turning `Data` into `Expr[Data]` in the macro (e.g. `Expr(Data.map("key" -> Data("value")))`) - which we heavily use to test macro utilities and return mutiple results for different edge cases as single values


## `Environment`

`Environment` provides utilities for introspecting the compilation environment and reporting messages:

### Current Compilation Context

| Property / Method                    | Result type       | Description                      |
|--------------------------------------|-------------------|----------------------------------|
| `Environment.currentPosition`        | `Position`        | where macro is expanded          |
| `Environment.currentScalaVersion`    | `ScalaVersion`    | e.g. `2.13.10`, `3.3.0`          |
| `Environment.currentLanguageVersion` | `LanguageVersion` | `Scala2_13` or `Scala3`          |
| `Environment.isScala2_13`            | `Boolean`         | whether running under Scala 2.13 |
| `Environment.isScala3`               | `Boolean`         | whether running under Scala 3    |
| `Environment.currentJDKVersion`      | `JDKVersion`      | runtime JDK version              |
| `Environment.currentPlatform`        | `Platform`        | `JVM`, `JS`, or `Native`         |
| `Environment.isJvm`                  | `Boolean`         | whether running on JVM           |
| `Environment.isJs`                   | `Boolean`         | whether running on Scala.js      |
| `Environment.isNative`               | `Boolean`         | whether running on Scala Native  |

#### Expansions nested in other macros' expansions

`Environment.enclosingMacroExpansions` (since 0.4.8) lists the expansions of other macros that are in progress and that
the current expansion is nested in, innermost first: the current one belongs to the code they generate, e.g. it is a
macro-provided implicit that another macro summons. Each `MacroExpansion` has the `macroFullName` of the macro method
(`com.example.Codec.derived`, the same on both Scala versions) and the `position` of its call.
`Environment.isNestedInMacroExpansion` tells whether there are any.

!!! example "Refusing to expand inside one's own derivation"

    ```scala
    if (Environment.enclosingMacroExpansions.exists(_.macroFullName.startsWith("com.example.mylib.")))
      Environment.reportErrorAndAbort("Not expanded inside another derivation of mylib, which derives the instance itself")
    ```

A macro the compiler expands only because another one needs its result type (on Scala 2: a `val` without a type
ascription defined elsewhere, whose type the other macro reads) is not nested, so it expands as usual. Plain
(non-macro) `inline` methods and the current expansion are not listed.

To tell whether the current expansion is nested in one particular expansion - the one you keep state for, e.g. your
macro that started an implicit search and records what that search found - keep the owner of that expansion (the
definition it is in) with `Environment.currentExpansionOwner` (since 0.4.8; an `ExpansionOwner` handle, equal for the
same definition, valid during the compilation run), and ask in the later expansion
`Environment.isExpandedInside(owner)`: true when the current expansion is in that definition or in one nested in it,
as the expansions caused by its implicit searches are. On Scala 2 only a whitebox implicit macro is expanded by the
search itself: a blackbox one is expanded after the search has chosen it, when the code using the result is
type-checked (and your state may be gone by then).

!!! example "Recognizing the expansions caused by one's own implicit search"

    ```scala
    // in the macro that searches
    MyLibState.searchingFrom = Some(Environment.currentExpansionOwner)
    val found = try Expr.summonImplicit[Codec[A]] finally MyLibState.searchingFrom = None
    // in a macro that the search may expand
    if (MyLibState.searchingFrom.exists(Environment.isExpandedInside)) ... // expanded by that search
    ```

### Enclosing scope

Some macros need to know where they are expanded - not only the file and line, but also the definitions around the
call site: e.g. a [MacWire](https://github.com/softwaremill/macwire)-style dependency-injection macro, that builds
`new Service(repository, config)` from the values available in the enclosing class. Hearth provides 2 utilities
for that:

| Method                                  | Result type                       | Description                                                     |
|-----------------------------------------|-----------------------------------|-----------------------------------------------------------------|
| `enclosingScope`                        | `NonEmptyVector[Enclosure]`       | definitions around the call site, innermost first (since 0.4.0) |
| `Environment.enclosingMethodParameters` | `List[List[Enclosure.Parameter]]` | parameters of the closest enclosing method (since 0.4.4)        |

`enclosingScope` (a member of `MacroCommons` itself, not of `Environment`) is the chain of definitions from the
innermost one (closest to the macro call) outwards, ending with the root package. Each `Enclosure` has a `name`, an
optional `fullName` and `position`, and a `kind`: `"method"`, `"value"`, `"class"`, `"object"` or `"package"`.
The variants carry more information:

| Variant             | Represents                          | Additional fields                                              |
|---------------------|-------------------------------------|----------------------------------------------------------------|
| `Enclosure.Method`  | an enclosing `def`                  | `tpe: Option[??]` (currently always `None`), `localValues`     |
| `Enclosure.Value`   | an enclosing `val`/`var`/`lazy val` | `tpe: ??` (see below)                                          |
| `Enclosure.Class`   | an enclosing `class`/`trait`        | `tpe: ??`, `members: List[Method]`, `thisRef: Option[Expr_??]` |
| `Enclosure.Object`  | an enclosing `object`               | `tpe: ??`, `members: List[Method]`, `thisRef: Expr_??`         |
| `Enclosure.Package` | an enclosing package                | —                                                              |

`members` are the methods and values of the class/object (declared, inherited, and coming from a self-type
`this: Other =>`) as [`Method`s](#method), and `thisRef` is the receiver to call them on: the `object` itself, or
`this` of the class. Synthetic definitions (lambdas, macro-expansion wrappers, the owner of the statements of a class
body, etc.) are skipped, so the chain is
the same on Scala 2 and Scala 3, with some limitations:

 - only the **closest** enclosing class has a `thisRef` - a `this` of an outer class cannot be referred to
   cross-platform. Objects always have it, since they have a stable path
 - `Enclosure.Method.localValues` - the `val`s defined in the method's body before the macro call - are only
   available on **Scala 2** and only for the closest method. On Scala 3 the method's body is not available yet while
   the macro inside it is being expanded, so the list is always empty there
 - on **Scala 2**, a `val`/`lazy val` without a type ascription whose right-hand side contains the macro call is being
   typed during the expansion, so its `Enclosure.Value.tpe` is `Any`, and it is not among the enclosing class's
   `members` (see [members wired from each other](#members-wired-from-each-other-scala-2)). On **Scala 3** the same
   happens inside a transparent inline macro, e.g. munit's `compileErrors` in `val errors = compileErrors(...)`: the
   `Enclosure.Value.tpe` of `errors` is `Any`
 - `Enclosure.Package`s are not listed the same way on Scala 2 and Scala 3 (e.g. how package segments are split
   into enclosures), so don't rely on them being identical between versions

`Environment.enclosingMethodParameters` returns the value parameters of the closest enclosing method, grouped by
parameter lists (including `implicit`/`using` ones), each with a `ref: Expr_??` that can be used in the generated
code. Each `Enclosure.Parameter` also has a `name`, `tpe`, `isImplicit` and `isByName` (for `x: => A`, `tpe` is `A`
and `ref` evaluates it; for `xs: A*`, `tpe` is `Seq[A]`). Lambdas between the macro call and the method are skipped,
but a class body ends the search: a macro used in a class body (also of a local class inside a method) sees `Nil`.
Type parameters are not included, and a method without parameter lists gives `Nil`, while `def f()` gives `List(Nil)`.
Unlike `localValues`, it works the same way on Scala 2 and Scala 3, also in a `def` without a result type (whose
signature is not known yet while the macro inside it expands).

!!! example "Inspecting the enclosing scope"

    ```scala
    // file: src/main/scala/example/ScopeMacro.scala - part of enclosing scope example
    //> using scala {{ scala.2_13 }} {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait ScopeMacro { this: hearth.MacroCommons =>

      // e.g. "method chain <- class Inner <- object Fixtures"
      def scopeChain: Expr[String] = {
        val chain = enclosingScope.toVector
          .filterNot(_.kind == "package")
          .map(enclosure => s"${enclosure.kind} ${enclosure.name}")
        Expr(chain.mkString(" <- "))
      }

      // sums all Int parameters of the enclosing method
      def sumIntParameters: Expr[Int] = {
        implicit val IntType: Type[Int] = Type.of[Int]
        val ints: List[Expr[Int]] = Environment.enclosingMethodParameters.flatten.collect {
          case param if param.tpe.Underlying =:= Type[Int] => param.ref.value.asInstanceOf[Expr[Int]]
        }
        ints.foldLeft(Expr(0)) { (sum, int) =>
          Expr.quote(Expr.splice(sum) + Expr.splice(int))
        }
      }
    }
    ```

    ```scala
    // file: src/main/scala-2/example/ScopeMacroImpl.scala - part of enclosing scope example
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import hearth.MacroCommonsScala2

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    object Example {
      def scopeChain: String = macro ScopeMacroImpl.scopeChainImpl
      def sumIntParameters: Int = macro ScopeMacroImpl.sumIntParametersImpl
    }

    // Scala 2 adapter
    class ScopeMacroImpl(val c: blackbox.Context) extends MacroCommonsScala2 with ScopeMacro {

      def scopeChainImpl: c.Expr[String] = scopeChain
      def sumIntParametersImpl: c.Expr[Int] = sumIntParameters
    }
    ```

    ```scala
    // file: src/main/scala-3/example/ScopeMacroImpl.scala - part of enclosing scope example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import hearth.MacroCommonsScala3

    import scala.quoted.*

    object Example {
      inline def scopeChain: String = ${ ScopeMacroImpl.scopeChainImpl }
      inline def sumIntParameters: Int = ${ ScopeMacroImpl.sumIntParametersImpl }
    }

    // Scala 3 adapter
    class ScopeMacroImpl(q: Quotes) extends MacroCommonsScala3(using q), ScopeMacro
    object ScopeMacroImpl {

      def scopeChainImpl(using q: Quotes): Expr[String] = new ScopeMacroImpl(q).scopeChain
      def sumIntParametersImpl(using q: Quotes): Expr[Int] = new ScopeMacroImpl(q).sumIntParameters
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of enclosing scope example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    object Fixtures {

      final class Inner {
        def chain: String = Example.scopeChain
      }

      def add(a: Int, label: String)(b: Int): Int = Example.sumIntParameters
    }

    final class ExampleSpec extends munit.FunSuite {

      test("Example.scopeChain lists the enclosing definitions") {
        assertEquals((new Fixtures.Inner).chain, "method chain <- class Inner <- object Fixtures")
      }

      test("Example.sumIntParameters uses the enclosing method's parameters") {
        assertEquals(Fixtures.add(1, "ignored")(2), 3)
      }
    }
    ```

To call a member of the enclosing class/object, find it among `members` and apply it to `thisRef`:

```scala
val dependency: Option[Expr_??] = enclosingScope.iterator.collectFirst {
  case enc: Enclosure.Class if enc.thisRef.isDefined => enc.thisRef.get -> enc.members
  case enc: Enclosure.Object                         => enc.thisRef -> enc.members
}.flatMap { case (receiver, members) =>
  members.collectFirst {
    case m: Method.OnInstance if m.isNullary && m.knownReturning.exists(_.Underlying =:= Type[Dependency]) =>
      import receiver.value as self
      m(self.asInstanceOf[Expr[m.Instance]]) match {
        case r: Method.Result[?] => r.build().toOption.map(_.as_??)
        case _                   => None
      }
  }.flatten
}
```

#### Members wired from each other (Scala 2)

On Scala 2 the compiler infers the type of a member without a type ascription by typing its right-hand side, which
expands the macros there - and a macro reading the enclosing scope can make it happen for another member. A
MacWire-style module shows the problem:

```scala
object Module {
  lazy val a = wire[A] // A()
  lazy val b = wire[B] // B(a: A)
}
```

Typing `a` expands `wire[A]`. If it reads the type of `b` (e.g. the `knownReturning` of `b` among `members`), the
compiler types `b`, expanding `wire[B]` while the type of `a` is still unknown - so `wire[B]` cannot use `a`. The
same happens for a `def` without a result type (`def make(b: B) = wire[C]`). Listing `members` does not infer the
types of members (the parameters of such a `def` are read from its definition; they have no default values until its
type is inferred); reading their types (`knownReturning`) or calling them does.

`Enclosure.Class.uninferredMembers` / `Enclosure.Object.uninferredMembers` (since 0.4.6) list the members declared
without a type ascription whose types are not inferred yet, so that a macro can decide whether it needs them before
inferring their types:

| `Enclosure.UninferredMember` | Description                                                                                           |
|------------------------------|-------------------------------------------------------------------------------------------------------|
| `name`                       | the name of the member, as among `members`                                                            |
| `position`                   | where it is defined                                                                                   |
| `isBeingTyped`               | its right-hand side is being typed now (it holds this macro call, or a call that led to this one): it is not among `members` and cannot be referred to |
| `unexpandedType`             | the type of its right-hand side typed with macros disabled (with the parameters of a `def` in scope): a macro call has the result type of the macro method's signature, e.g. `A` for `wire[A]` if `def wire[T]: T = macro ...` |

`unexpandedType` is computed on the first access, and the members the right-hand side refers to have their types
inferred as usual. It is `None` when the right-hand side cannot be typed this way (e.g. it refers to a member being
typed). Using a member that is not being typed (reading its `knownReturning`, calling it) makes the compiler infer its
type.

On Scala 3 `uninferredMembers` is always empty: a (non-transparent) inline macro expands only after the types of all
members are inferred - from the signatures of the methods called in their right-hand sides, the same types
`unexpandedType` gives on Scala 2.

```scala
// Is `member` a dependency of type `dependency`? Reads the type of the member only if its right-hand side could
// produce one.
def provides(enclosure: Enclosure.Object, member: Method, dependency: ??): Boolean =
  enclosure.uninferredMembers.find(_.name == member.name) match {
    case Some(uninferred) => uninferred.unexpandedType.exists(_.Underlying <:< dependency.Underlying)
    case None             => member.knownReturning.exists(_.Underlying <:< dependency.Underlying)
  }
```

### Macro Settings

Pass settings to macros via `-Xmacro-settings:key=value`:

!!! example

    ```scala
    // scalacOptions += "-Xmacro-settings:myMacro.debug=true"
    // scalacOptions += "-Xmacro-settings:myMacro.threshold=42"

    Environment.XMacroSettings  // List[String] - all settings as strings

    // Either[String, hearth.data.Data]
    // parsed as JSON-like structure
    Environment.typedSettingsFor("myMacro")                                  // Right({debug: true, threshold: 42})
    Environment.typedSettingsFor("myMacro").toOption.flatMap(_.get("debug")) // Some(Data(true))
    Environment.typedSettings // all settings of all libraries
    ```

`typedSettingsFor(namespace)` (since 0.4.8) parses only the settings under `namespace` (it can have several segments,
`"myMacro.codecs"`) and returns what is under it - an empty map when there is none. `typedSettings` parses the settings
of all the libraries together, so one malformed setting (e.g. 2 values for the same key, or a key with both a value and
nested keys) makes it a `Left` for everyone; read your own settings with `typedSettingsFor`. Hearth reads its own
settings (`hearth.*`) this way since 0.4.8.

Values are parsed like Scala literals: `42` is an `Int` (one too large for `Int` is an error), `42L` a `Long`, `1.5` and
`1.5d` a `Double`, `1.5f` a `Float`, `true`/`false` a `Boolean` and `"text"` a `String` - anything else is kept as a
`String`.

A duration, e.g. `-Xmacro-settings:myMacro.timeout=30s`, is such a `String`: `asFiniteDuration` (since 0.4.7) reads it
in the format of `scala.concurrent.duration.Duration` (`30s`, `500 millis`, `1.5s`, `2 minutes`, `1h`, ...). A number
without a unit is an `Int`, so it has no duration: decide which unit it means, if you accept it at all.

### Reporting

Report messages to the user during compilation:

| Method                                      | Result type | Description                                               |
|---------------------------------------------|-------------|-----------------------------------------------------------|
| `Environment.reportInfo(msg)`               | `Unit`      | report informational message                              |
| `Environment.reportWarn(msg)`               | `Unit`      | report warning message                                    |
| `Environment.reportError(msg)`              | `Unit`      | report error message                                      |
| `Environment.reportErrorAndAbort(msg)`      | `Nothing`   | report error and abort compilation (throws exception)     |
| `Environment.reportInfo(msg, pos)`          | `Unit`      | report informational message at `pos` (since 0.4.0)       |
| `Environment.reportWarn(msg, pos)`          | `Unit`      | report warning message at `pos` (since 0.4.0)             |
| `Environment.reportError(msg, pos)`         | `Unit`      | report error message at `pos` (since 0.4.0)               |
| `Environment.reportErrorAndAbort(msg, pos)` | `Nothing`   | report error at `pos` and abort compilation (since 0.4.0) |

The overloads taking a `Position` report at the given position instead of the macro call, e.g. at the field,
parameter or argument (`expr.position`) that made the derivation fail.

!!! note "Reporting Behavior"
    Hearth passes every call straight to the compiler's reporter and does not de-duplicate anything, but the compilers
    do: on both Scala 2 and Scala 3 only **the first** info reported at a position is shown. For errors they differ:
    Scala 2 shows only the first error at a position (later calls, including `reportErrorAndAbort`, are no-ops), while
    Scala 3 shows every error. Aggregate the messages and report them once to get the same result everywhere.

### Debug Helpers

**Selective macro expansion:**

Useful for debugging a specific macro invocation without seeing output from all expansions:

!!! example "Log only if macro is expanded at `MyFile.scala:42:10`"

    ```scala
    if (Environment.isExpandedAt("MyFile.scala:42:10")) {
      // Print debug info only for this specific expansion
      println(s"Debug: ${someValue}")
    }
    ```

Accepts formats:

- `"File.scala:12"` - matches line
- `"File.scala:12:34"` - matches line and column

### Macro Extensions

Allows you to extend macro functionality by adding dependencies that will be picked up during compilation
from the classpath.

!!! example

    The type of the macro's `trait`/`class` has to be referenced in the extension's type:

    ```scala
    package example

    // Define an extension for MyMacro
    trait MyMacroExtension extends MacroExtension[MyMacro] {

      // Will be able to call all the APIs exposed by MyMacro
      def extend(ctx: MyMacro): Unit
    }
    ```

    Similarly, in a macro `trait`/`class` we ask to load all implementations of a macro extension by its type:

    ```scala
    package example

    // `extends`, not a self-type (`this: MacroCommons =>`): an extension receives `ctx: MyMacro` and can use
    // `Type`, `Expr`, ... through `import ctx.*` only if they are members of `MyMacro`'s public type
    trait MyMacro extends MacroCommons {

      // Loads all extensions, and passes itself to their `extend` method.
      // ExtensionLoadingResult: also has .fold(...), .toOption and .toMIO(allowFailures = ...)
      Environment.loadMacroExtensions[MyMacroExtension].toEither match {
        case Right(loaded) => // all extensions loaded successfully
        case Left(errors)  => // handle errors (NonEmptyVector[Throwable])
      }
    }
    ```

    Matching on `ExtensionLoadingResult`'s case classes (`AllLoaded`, `SomeFailed`, `LoaderFailed`) works too (before
    0.4.8 it warned on Scala 2 that "The outer reference in this type test cannot be checked at run time").

    It requires `META-INF/services/example.MyMacroExtension` resource to list each extension's implementation
    on a separate line as a fully qualified class name, e.g.

    ```
    example.MyMacroExtensionFoo
    example.MyMacroExtensionBar
    ```

If only some of the extensions should be loaded, use (since 0.3.0):

 - `Environment.loadMacroExtensionsExcluding[MyMacroExtension]("example.MyMacroExtensionFoo", ...)` - skips
   the implementations with the given fully-qualified class names
 - `Environment.loadMacroExtensionsWhen[MyMacroExtension](clazz => ...)` - loads only the implementations whose
   `java.lang.Class` satisfies the condition

Extensions are discovered via Java's [ServiceLoader](https://docs.oracle.com/javase/8/docs/api/java/util/ServiceLoader.html) mechanism,
allowing functionality to be added just by having the right JAR on the classpath during compilation.

Extensions are loaded in **priority order** (descending). Override `def priority: Int` (default `0`) to control ordering:

  - Higher priority values load first — their providers are registered and matched before lower-priority ones.
  - Lower priority values act as fallbacks — e.g. `IsValueTypeProviderForOpaque` uses priority `-1000` so that
    library-specific opaque type handlers (like Iron's) at the default priority `0` take precedence.
  - Extensions with the same priority retain their ServiceLoader discovery order (the sort is stable).

### `MIO` Termination Handling

When using Hearth's `MIO` effect system, handle Ctrl+C interruptions with:

!!! tip "Only needed if you run `MIO` yourself"

    ```scala
    Environment.handleMioTerminationException {
      // Code that might be interrupted while running MIO
      someMioComputation.unsafe.runSync match ...
    }
    ```

Behavior can be configured via `-Xmacro-settings:hearth.mioTerminationShouldUseReportError=true|false`:

- `true` (default): Uses `reportErrorAndAbort` to show error and terminate current macro
- `false`: Prints to stderr and throws exception to terminate compilation

This is automatically handled when using [`mio.runToExprOrFail(...)(...)` extension](micro-fp.md#integration-with-macrocommons).

### `passQuotes` and `withQuotes` (Scala 3 only)

When writing **Scala 3-only macros** (without [Cross Quotes](cross-quotes.md)), Scala 3's native `'{ ... }` and `${ ... }` syntax
resolves `scala.quoted.Quotes` through normal implicit resolution. This works for simple macros, but **breaks when using Hearth's
builders** (like `LambdaBuilder` or `ValDefBuilder`) because they internally store closures that may execute in a different `Quotes`
context than the one captured from the lexical scope.

!!! note "Not needed with Cross Quotes"

    If you use `Expr.quote` / `Expr.splice` (Cross Quotes), the `Quotes` context is managed automatically — you do **not** need
    `passQuotes` or `withQuotes`. See [Cross Quotes](cross-quotes.md) for details.

To bridge native Scala 3 quotes with Hearth's internal context management, use:

- **`passQuotes`** — inside every `${ ... }` splice, captures the current `Quotes` context for Hearth utilities:

    ```scala
    ${ passQuotes { /* Hearth code here */ } }
    ```

- **`withQuotes`** — before every `'{ ... }` quote, restores the captured `Quotes` context:

    ```scala
    withQuotes { '{ /* quoted code here */ } }
    ```

The general pattern is:

```scala
withQuotes {      // restores current Quotes before quoting
  '{
    val x = ${ passQuotes {   // captures current Quotes inside splice
      // use Hearth builders here
    } }
    x
  }
}
```

!!! example "Scala 3-only macro using `passQuotes` and `withQuotes`"

    ```scala
    // file: src/main/scala/example/Example.scala - part of passQuotes/withQuotes example
    //> using scala {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    package example

    import hearth.MacroCommonsScala3

    import scala.quoted.*

    class YourMacro(q: Quotes) extends MacroCommonsScala3(using q) {

      def addOne(input: Expr[Int]): Expr[Int] = {
        // withQuotes: restores the current Quotes before creating a quoted expression
        withQuotes {
          '{
            // passQuotes: captures the Quotes context from this splice
            // so that Hearth utilities work correctly
            val x = ${ passQuotes { input } }
            x + 1
          }
        }
      }
    }
    object YourMacro {

      def addOne(input: Expr[Int])(using q: Quotes): Expr[Int] =
        new YourMacro(q).addOne(input)
    }

    object Example {
      inline def addOne(inline x: Int): Int = ${ YourMacro.addOne('x) }
    }
    ```

    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of passQuotes/withQuotes example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}
    package example

    final class ExampleSpec extends munit.FunSuite {

      test("Example.addOne increments value at compile time") {
        assertEquals(Example.addOne(2), 3)
      }
    }
    ```

!!! warning "What happens without `passQuotes`/`withQuotes`?"

    Without these utilities, you may get errors like:

    ```
    scala.quoted.runtime.impl.ScopeException:
      Cannot call `asTerm` on an `Expr` that was defined in a different `Quotes` context.
    ```

    See also the [FAQ entry](faq.md#how-to-fix-scopeexception-cannot-call-asterm-on-an-expr-that-was-defined-in-a-different-quotes-context) on this error.

### `withMacroEntryCtx` (Scala 3 only)

Each `${ ... }` (and each `Expr.splice`) runs with its own, nested `Quotes`, and the `Expr`s and `Type`s created
there belong to that splice. It matters when a whole derivation runs inside a splice (e.g.
`new Show[A] { def show(a: A) = ${ derive('a) } }`) and memoizes something - in a `lazy val` or a cache - that is
first computed during that splice: if a second instance is derived in the same expansion, reusing it fails with:

```
ScopeException: Expression created in a splice was used outside of that splice
```

(detected under `-Xcheck-macros`). `withMacroEntryCtx` (since 0.4.1) runs its argument with the `Quotes` the macro
was entered with, so the created values are valid in the whole expansion:

```scala
private lazy val cachedSuffix: Expr[String] = Expr.quote("!")

def body(a: Expr[Int]): Expr[String] = Expr.quote {
  Expr.splice(a).toString + Expr.splice(withMacroEntryCtx(cachedSuffix))
}
```

It is only available in `MacroCommonsScala3`. In cross-compiled code use [`Type.Lazy`](#typecache-and-typelazy)
for helper `Type`s (on Scala 2 there is no such problem).
