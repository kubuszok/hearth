# Architecture overview

Since this library should make it easier to work with macros, let us remember how to call a macro.

## How macros are usually called

Let's say you need:

```scala
def method[A, B](value: A): B = ??? // this should be implemented by a macro
```

When working with macros on Scala 2 you'd have to do:

```scala
// If the logic of macro is a single method (very rare case):

import scala.reflect.macros.blackbox

def methodImpl[A: c.WeakTypeTag, B: c.WeakTypeTag](c: blackbox.Context)(value: c.Expr[A]): c.Expr[B] = {
  import c.universe._
  // code that would create c.Expr[B]
  ???
}

import scala.language.experimental.macros

// 1. You need `macro` keyword.
// 2. You do not pass arguments, only types (optionally).
// 3. Names of method arguments and their grouping in parameter lists should be the same:
//    in the `method` signature and `methodImpl`
//    (plus extra `(c: blackbox.Context)` or `(c: whitebox.Context)`).
def method[A, B](value: A): B = macro methodImpl[A, B]
```

```scala
// If the logic of macro is a whole class with multiple methods (more probably),
// it's known as a "macro bundle":

import scala.reflect.macros.blackbox

// The sole argument of the constructor has to be `blackbox.Context` or `whitebox.Context`.
class ClassWithMacroImpl(val c: blackbox.Context) {

  import c.universe._

  def methodImpl[A: c.WeakTypeTag, B: c.WeakTypeTag](value: c.Expr[A]): c.Expr[B] = {
    // code that would create c.Expr[B]
    ???
  }
}

import scala.language.experimental.macros

// 1. You need `macro` keyword.
// 2. Again, you do not pass arguments, only types (optionally). And there is no `new`.
// 3. Names of method arguments and their grouping in parameter lists should be the same:
//    in the `method` signature and `methodImpl`.
def method[A, B](value: A): B = macro ClassWithMacroImpl.methodImpl[A, B]
```

meanwhile on Scala 3 you'd do:

```scala
import scala.quoted.*

object MacroImpl {
  
  // This code CANNOT be placed in a class, inline def can only unquote something
  // that is top-level definition or in an object.
  def methodImpl[A: Type, B: Type](using q: Quotes)(argument: Expr[A]): Expr[B] = {
    import q.reflect.*
    // code that would create c.Expr[B]
    ???
  }
}

// 1. You need to use `inline def` (or transparent `inline def`)
// 2. You need to unquote something that is top-level definition or method of top-level object.
// 3. You need to quote arguments yourself, but it allows them to be renamed and reordered.
inline def method[A, B](value: A): B = ${ MacroImpl.methodImpl[A, B]('{ value }) }
```

It seems that even at this level APIs seem incompatible, and sharing any logic would be out of question.

But it is.

## Sharing implementation between Scala 2 and Scala 3

There is a paper [C. Hofer et al., _Polymorphic Embedding of DSLs_, GPCE, 2008](https://www.informatik.uni-marburg.de/~rendel/hofer08polymorphic.pdf) which describes how we could define _algebras_ (interfaces) and then operate on them, deferring their implementation to the mixins.

For our case, it could look like this, for the shared part:

```scala
// Abstract types and definitions.
// Because it uses path-dependent types, the types and methods can refer each other.
trait MacroTypesAndOperations {

  // abstract types
  type Type[A]
  type Expr[A]

  // abstract operations
  def prettyPrintType[A](tpe: Type[A]): String
  def prettyPrintExpr[A](expr: Expr[A]): String

  def stringToExpr(str: String): Expr[String]
}


// Shared logic of some macro implementation using abstract types and operations.
trait ActualMacroLogic { this: MacroTypesAndOperations =>

  def printTypeAndExpr[A: Type](expr: Expr[A]): Expr[String] = {
    val typeName = prettyPrintType(implicitly[Type[A]])
    val exprCode = prettyPrintExpr(expr)
    stringToExpr(s"$exprCode: $typeName")
  }
}
```

(It would go into `src/main/scala` directory).

How could we implement it on Scala 2? Like that:

```scala
// Implements abstract types and operations for Scala 2.
trait MacroTypesAndOperationsScala2 extends MacroTypesAndOperations {

  val c: blackbox.Context

  type Type[A] = c.WeakTypeTag[A]
  type Expr[A] = c.Expr[A]

  def prettyPrintType[A](tpe: Type[A]): String = tpe.toString
  def prettyPrintExpr[A](expr: Expr[A]): String = showCode(expr)

  def stringToExpr(str: String): Expr[String] = c.Expr(q"$str")
}

// Wire everything together for Scala 2:

class MacroImpl(val c: blackbox.Context)
  extends MacroTypesAndOperationsScala2
  with ActualMacroLogic {

  // Unfortunately, macros aren't smart enough to notice that Type=c.WeakTypeTag and Expr=c.Expr
  // so we have to help them:
  def printTypeAndExprImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] = 
    printTypeAndExpr(expr)
}

def printTypeAndExpr[A](expr: A): String = macro MacroImpl.printTypeAndExprImpl[A]
```

(It would go into `src/main/scala-2` directory).

And on Scala 3? Like this:

```scala
// Implements abstract types and operations for Scala 3.
abstract class MacroTypesAndOperationsScala3(using q: Quotes) extends MacroTypesAndOperations {

  type Type[A] = scala.quoted.Type[A]
  type Expr[A] = scala.quoted.Expr[A]

  def prettyPrintType[A](tpe: Type[A]): String = tpe.show
  def prettyPrintExpr[A](expr: Expr[A]): String = expr.show

  def stringToExpr(str: String): Expr[String] = scala.quoted.Expr("str")
}

// Wire everything together for Scala 3:

class MacroImpl(q: Quotes)
  extends MacroTypesAndOperationsScala3(using q)
  with ActualMacroLogic

object MacroImpl {

  // Unfortunately, because this method has to be in an object, we need to manually
  // forward it to class construction and its method call.
  def printTypeAndExpr[A: Type](using q: Quotes)(expr: Expr[A]): Expr[String] =
    new MacroImpl(using q).printTypeAndExpr[A](expr)
}

inline def printTypeAndExpr[A](inline expr: A): String = ${ MacroImpl.printTypeAndExpr[A]('{ expr }) }
```

(It would go into `src/main/scala-3` directory).

While it (currently) looks like a lot of work:

 - if _someone else_ handle both the abstract API and its implementation then all overhead of this approach
   boils down to manual forwarding of methods on Scala 2 and Scala 3
 - in the future, we might be able to do something to decrease this overhead (macro annotations? compiler plugins?)
 - the more complicated the logic of the macro, that we would like to run on both Scala 2 and 3,
   the more shared code we would write, so that overhead quickly becomes negligible to the benefit of having
   virtually single codebase for all non-trivial macro logic.

So the whole codebase implements this approach:

 - `src/main/scala` contains the interfaces which should be implemented by both macro implementations
 - `src/main/scala-2` contains implementations for Scala 2 (and Scala 2-specific utilities)
 - `src/main/scala-3` contains implementations for Scala 3 (and Scala 3-specific utilities)

We should strive to implement tests for this logic in `src/test/scala` and doing as little as possible in `src/test/scala-2`
and `src/test/scala-3`, to ensure that behavior of both versions of Scala is aligned as much as possible.

## Cross-Quotes

Scala 2 has quasi-quotes - `String`-interpolation with a special handling by the compiler:

```scala
val expr: c.Expr[B] = ...
c.Expr[String](
  q"""
  ${ expr }.toString
  """
)
```

 - when we write quasi-quotes the compiler turns this `String` into an AST
 - interpolating in quasi-quotes tells the compiler to splice `c.Expr`/`c.universe.Tree` into the built AST

Scala 3 has proper quotes and splices:

```scala
val expr: Expr[B] = ...
'{
  ${ expr }.toString
}
```

These are rather incompatible, and would normally force us to define an abstract method for any expr-gluing,
and implementing it separately for Scala 2 and 3, which is why we developed experimental **cross-quotes**
(with macros on Scala 2 and a compiler plugin on Scala 3):

```scala
val expr: Expr[B] = ...
Expr.quote {
  Expr.splice { expr }.toString
}
```

This allows us to keep even more code shared.

On Scala 3 the plugin rewrites these calls after the typer, by symbol (the default since 0.4.8, see
[Typed Cross-Quotes on Scala 3](typed-cross-quotes-on-scala-3.md)); the old rewriting before the typer remains
available with `-P:hearth.cross-quotes:typed=false`.

On Scala 2 the arguments of a macro are typed before the macro runs, so `Expr.quote` alone could not stop the macros
called in its body from expanding while the macro library compiles (with `Expr.splice` placeholders as arguments, or
failing with `macro implementation not found` for a macro of the same module). That is why `Expr.quote` is a macro
returning a `QuoteBuilder` whose `apply` (another macro) takes the body: `Expr.quote` expands before the body is typed,
marks the body's trees, and installs a macro plugin (`hearth.cq.QuotedMacroCalls`) that leaves the marked macro calls
that fail to expand as they are. `Expr.quote` puts back the calls that expanded, so all of them expand again where the
quote is spliced.

`Type.of` in a method with type parameters builds its type in a workaround method and reifies it there. An existential
type (`F[A, ?]`) reified there would refer to the workaround method, whose signature mentions `scala.reflect` types,
which the compiler then has to load in the module calling the macro - usually without scala-reflect on its classpath.
So existential types are built at runtime from free types (`CrossQuotes.withExistentialTypes`). The
`hearth-tests-without-scala-reflect` module expands macros of `hearth-tests` without scala-reflect on its classpath
(the build fails if it gets there), and with unused parameters reported as errors.

## FP module

While not strictly required for writing macros it is very convenient to:

 * use some data type for storing derivation errors, and even better, to be able to aggregate them
 * be able to `.traverse` or `.parTraverse` while composing callable computations
 * be able to build-up some logs within a macro, so that, when needed, we could investigate how expansion works for some use case
 * reuse our intuitions and experience from libraries like Cats or ZIO (if it's your cup of tea)
 * without having a whole Cats/ZIO ecosystem inside the macro's classpath (it invites some evictions and version conflicts during compilation!)

The FP module does just that: provides a few type classes, `NonEmpty` collections, and `MIO` - macrio IO that let you reuse your
experience with Cats IO while developing macros.

Usage of FP module is mostly optional, (and certainly the usage of `MIO`). You can develop your code using direct-style, exceptions,
plain `Either`s or your own structures if that's your preference.

## Runtime and compile-time packages

Hearth is published as `hearth-runtime` (what applications need at runtime), `hearth-compiletime` (what runs only
inside the compiler, depending on `hearth-runtime`) and `hearth`, which has no code and depends on both, so that builds
depending on `hearth` keep working. Libraries built with Hearth usually depend on `hearth` in the `Compile` scope, so
all of Hearth ends up in their users' fat JARs. The FAQ entry
[Which parts of Hearth end up in my application at runtime?](../user-guide/faq.md#which-parts-of-hearth-end-up-in-my-application-at-runtime-can-i-remove-the-rest-from-a-fat-jar)
tells users how to depend only on `hearth-runtime` at runtime, which packages they can remove, and gives them an
sbt-assembly configuration that does it.

Each package of a published module belongs to one of the groups in its tables:

 * **used at runtime** - code generated by macros refers to it (e.g. `hearth.source`, `hearth.typename`), or users
   call it from their own code
 * **used at runtime, but probably only in tests** (e.g. `hearth.data`)
 * **used only during macro expansion** (e.g. `hearth.typed`, `hearth.untyped`)

Packages of the first two groups live in `hearth-runtime`, the others in `hearth-compiletime` (and the smaller modules
`hearth-micro-fp`, `hearth-better-printers`, `hearth-cross-quotes`). The only exception is `hearth.internal.runtime` - the
glue described below, which is in `hearth-runtime`, but used only during compilation. `hearth-runtime` depends on no
other Hearth module, and on Scala 2.13 on `scala-reflect` only as `Provided`.

Runtime packages contain only runtime code. Macro implementations - including the ones that materialize runtime values,
such as `TypeName.derived`, `Line` or `JDKVersion.compiletimeJDKVersion` - live in compile-time packages of
`hearth-compiletime` (`hearth.internal` for these). The root `hearth` package is the only one split between the two
artifacts: `HearthVersion`, `ScalaVersion`, `JDKVersion`, `LanguageVersion` and `Platform` (listed in
`rootPackageClassesNeededAtRuntime` in the script) are in `hearth-runtime`, everything else in `hearth-compiletime`.

### Macros of `hearth-runtime`

The companions in `hearth-runtime` cannot refer to their implementations in `hearth-compiletime`: that module depends
on `hearth-runtime`, and applications should be able to leave it out of their runtime classpath. So each group of macros
(`TypeName`, `hearth.source`, the version classes) is connected through `hearth.internal.runtime`:

 * an interface with the macro methods, which the Hearth bundle in `hearth-compiletime` implements (e.g.
   `TypeNameMacros`: on Scala 3 `def derived[A: Type]: Expr[TypeName[A]]`, on Scala 2 the shape of a bundle, with
   `val c: blackbox.Context` and `c.Expr`/`c.WeakTypeTag`);
 * a factory interface (`TypeNameMacrosFactory`), which `hearth-compiletime` implements (`TypeNameMacrosFactoryImpl`)
   and registers as a `java.util.ServiceLoader` service. The `META-INF/services` files are generated by
   `macroExtensionTraits` in `build.sbt`, like the ones of the standard extensions. The factory's `apply` is the only
   place that takes `Quotes`/`blackbox.Context` as a parameter;
 * on Scala 3 a public proxy object (`TypeNameMacrosProxy`) that the companion splices
   (`inline given derived[A]: TypeName[A] = ${ internal.runtime.TypeNameMacrosProxy.derived[A] }`); on Scala 2 a bundle
   (`TypeNameMacrosBundle`) that the macro definition points to. Both load the factory lazily, once per macro class
   loader, through `MacroImplementationLoader`, and forward to the implementation it creates.

`MacroImplementationLoader` looks the service up in the class loader of the factory interface (the macro class loader,
which sees the compile classpath), not in the thread's context class loader. When `hearth-compiletime` is missing, cannot
be loaded, or has a different version than `hearth-runtime` (told from the jar names), every expansion fails with an
explanation (tested by `RuntimeWithoutCompiletimeSpec`).

Things to keep in mind when adding a macro to `hearth-runtime`:

 * the Scala 3 proxy object has to be public: for a non-public one the compiler emits public accessors in the companion,
   whose signatures refer to the proxy (or to its package as a class), and reflection on the companion fails at runtime;
 * never name a package `macros`: on Scala 2 it shadows `scala.language.experimental.macros`;
 * `import scala.quoted.*` brings `scala.quoted.runtime` into scope, which shadows `hearth.internal.runtime` in code
   inside `package hearth.internal` - import its members explicitly;
 * Scala Native accepts only a `classOf` literal as the argument of `ServiceLoader.load`, so each proxy calls it itself;
 * macro definitions leave no reference in the bytecode, so the runtime classes of `hearth-runtime` never load
   `hearth.internal.runtime` - `hearth-runtime-only-tests` checks it;
 * zinc does not recompile call sites when only `hearth-compiletime` changes - clean the tests after changing a macro
   implementation, as after any macro change.

`hearth-runtime-only-tests` is an application that depends on `hearth-runtime` and on `hearth-compiletime` only as
`Provided`. Its `test` (part of `quick-test` and of the `ci-*` aliases) builds a fat JAR with sbt-assembly on the JVM,
checks that it contains no class of the compile-only dependencies or of the Scala compiler, runs it with `java -jar` and
checks that no class used only by macros was loaded; on Scala.js and Scala Native it links the application with only the
runtime classpath and runs it.

When you add a package to a published module, or move code between packages, update these tables. In particular:

 * a new subpackage of a listed package (other than the root `hearth` package) is covered by its parent's row - make sure
   it really belongs to the same group, and give it its own row if it does not
 * if a macro starts generating code that refers to a package listed as compile-time only, move that package to the
   runtime table, otherwise users who follow the FAQ will get a `NoClassDefFoundError`
 * classes needed at runtime that are added directly to the root `hearth` package go to `hearth-runtime` and to
   `rootPackageClassesNeededAtRuntime`; all other classes of the root package go to `hearth-compiletime`

`scripts/check-runtime-packages.scala` checks the tables in three ways:

 1. it fails when a package of a published module is not covered by the tables, when the tables list a package that no
    longer exists, or when a published module is not mentioned (the "Check that the FAQ classifies every published
    package as runtime or compile-time" CI job):

    ```bash
    scala-cli run scripts/check-runtime-packages.scala
    ```

 2. given compiled `hearth-tests` classes, it also fails when a test class refers to a class from a package that the
    tables do not list as needed at runtime (or in tests). `src/main` of `hearth-tests` holds the macro
    implementations, while `src/test` holds the call sites, so test classes contain the code that macros expanded into -
    the same code users' applications get. It runs in the JVM LTS rows of the CI build, after the tests:

    ```bash
    sbt --client "hearthTests/Test/compile ; hearthTests2/Test/compile"
    scala-cli run scripts/check-runtime-packages.scala -- \
      --test-classes hearth-tests/target/jvm-3/test-classes --own-classes hearth-tests/target/jvm-3/classes
    scala-cli run scripts/check-runtime-packages.scala -- \
      --test-classes hearth-tests/target/jvm-2/test-classes --own-classes hearth-tests/target/jvm-2/classes
    ```

    Some tests call compile-time APIs directly rather than through a macro, so the script skips their references:
    references to `hearth-micro-fp` and `hearth-munit` (whole artifacts meant for macro code and for tests), and the
    unit tests listed in `specsCallingCompileTimeApisDirectly`. Add a spec to that list only when it tests a
    compile-time API directly - never to silence a reference that comes from an expanded macro.

 3. given the compiled classes of the published modules, it also checks the other direction: every class in a package
    that the tables list as used at runtime (or in tests) may refer only to classes of such packages (a runtime class
    may not need a test-only one), to the standard library - the JDK, `scala-library` and `scala3-library`, which every
    Scala program has at runtime, unlike `scala-reflect` or `scala3-compiler` - and to the declared runtime dependencies
    of its module (`runtimeDependenciesOfModule`, e.g. MUnit for `hearth-munit`). It reads the same constant pool
    entries as check 2, so a class mentioned only in a signature counts too: reflection (or a framework that scans
    classes) would still fail to load it. It runs in the same CI step as check 2, after the classes were compiled with
    coverage instrumentation, so calls to scoverage's runtime are accepted:

    ```bash
    sbt --client "hearthCompiletime/compile ; hearthCompiletime2/compile ; hearthMunit/compile ; hearthMunit2/compile"
    scala-cli run scripts/check-runtime-packages.scala -- --published-target jvm-3 --published-target jvm-2
    ```

    When it fails, move the macro code out of the runtime package (into `hearth.internal` of `hearth-compiletime`, or
    another compile-time package, connected as described in [Macros of `hearth-runtime`](#macros-of-hearth-runtime))
    rather than reclassifying the runtime package - unless the package really is not needed at runtime.

The script cannot tell whether a package is in the right group on its own - that still needs a human (or agent)
decision; checks 2 and 3 only catch the cases where generated code, or a runtime class, needs a package the tables say
can be removed.
