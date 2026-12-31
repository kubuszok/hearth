# Best Practices

## How to make a macro more user-friendly?

I recommend working with a macro as if it were a server endpoint that you'd deploy to call remotely:

 - you'd either receive a successful result or an error; if it's an error, it should **provide enough information for the user
   to correct all the issues at once** (so inner errors should be aggregated when possible)
 - errors should be informative, so it's good to create a dedicated algebraic data type for them - it's easier to record all
   information that caused an issue into a `case class` and then, before exiting from a macro, combine a non-empty collection
   of errors, perhaps using their structure for grouping issues together, than to turn a bunch of strings into something decent
 - if you need to investigate, assume you can't always just add random `println`s - if there is some log of what **actually**
   **happened**, then you or your user **can investigate without having to edit and redeploy the code**
 - if you need to provide a config to a macro, the global configs should be provided via a dedicated `-Xmacro-settings` parameter
   (much more reliable than using some JVM `-D` option!), and local configs should be handled by the macro's DSL or, e.g., implicits
 - macros should not generate warnings that users of `-Xfatal-errors` would have to manually suppress
   
How does it translate to macros?

### Use sanely-automatic type class derivation

In traditional semi-automatic derivation, the macro generates a single type class instance and relies on implicit resolution to recurse into nested types. This means users must ensure that instances exist for every component type, and recursive types require manual intervention (e.g. `Lazy` wrappers or explicit definitions) to avoid divergent implicit search.

Sanely-automatic derivation flips this: the macro itself walks the type tree, generating all the necessary logic — including recursive calls — in a single expansion. From the user's perspective, a single `derived` call handles the entire type hierarchy. Error messages are better because the macro knows the full derivation context when it fails, and recursive types work out of the box without any special treatment.

This approach was pioneered by [jsoniter-scala](https://github.com/plokhotnyuk/jsoniter-scala) for codec generation, and refined by [Chimney](https://chimney.readthedocs.io/) for type transformations. Hearth's utilities (`CaseClass.parse`, `Enum.parse`, `SingletonValue.parse`, `parMatchOn`, etc.) are designed to make implementing this pattern straightforward.

For the full rationale, see [the blog post](https://kubuszok.com/2025/sanely-automatic-derivation/). For the ecosystem story behind this approach, see [Prior Art & Influences](prior-art.md). For a step-by-step implementation guide, see the [Derivation Checklist](derivation-checklist.md).

An example is shown on [the landing page](index.md).

Remember about sealed traits nested in other sealed traits: if a nested one has its own instance, use it for all its
subtypes, and only otherwise derive the code for each of them. See
[Instances of nested sealed types in type class derivation](basic-utilities.md#instances-of-nested-sealed-types-in-type-class-derivation).

### Aggregate errors instead of failing fast

While you can immediately fail with something like:

!!! example "Immediate abortion"

    ```scala
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    import hearth.MacroCommons

    trait YourMacros { this: MacroCommons =>

      def macroImpl: Expr[String] =
        Environment.reportErrorAndAbort("Error has happened")
    }
    ```

you might want instead to use something like:

!!! example "`NonEmptyVector` for error aggregation"

    ```scala
    //> using dep com.kubuszok::hearth-micro-fp:{{ hearth_version() }}
    import hearth.fp.data.NonEmptyVector

    val result: Either[NonEmptyVector[Throwable], String] =
      Left(NonEmptyVector(new Exception("your error")))
    ```

We could gather errors in a collection and only right before exiting from the macro we would
combine all the errors into a single `String`.

And we can always make:

!!! example "Helper `DerivationError` - a stackless `Exception`"

    ```scala
    //> using dep com.kubuszok::hearth-micro-fp:{{ hearth_version() }}
    import hearth.fp.data.NonEmptyVector

    sealed trait DerivationError
        extends scala.util.control.NoStackTrace
        with Product
        with Serializable
    object DerivationError {
      final case class NotSupported(msg: String) extends DerivationError
      final case class Private(arg: String) extends DerivationError
      // ...
    }

    val result: Either[NonEmptyVector[Throwable], String] =
      Left(NonEmptyVector(DerivationError.NotSupported("your msg")))
    ```

Micro FP provides methods like [`.parTraverse`](micro-fp.md#parallel) to map collections
and aggregate their fallible results. If you don't like the provided types, you can
[implement your own](micro-fp.md#creating-type-class-instances).

Results for each `case class` field/`enum` subtype are perfect candidates for such result aggregation.

### Store potentially large/recursive logic as defs

Instead of inlining the whole logic into a single, giant expression, consider splitting it into
several smaller `def`s. This approach:

 * allows reusing some logic you generated once in another place that needs the same logic (e.g. during a type class derivation)
    * it also allows generating recursive code without tricks that make the whole type class instance lazily initialized
 * prevents issues with a method's body exceeding the allowed size (compilation fails if bytecode would exceed 64kB)
 * helps the JVM compile and optimize the code, since smaller methods are easier to analyze and profile

!!! tip "Use [`ValDefs`](basic-utilities.md#valdefs) and combine them with `.map2`/`.traverse` (they have no `Parallel` instance) and/or use [`ValDefsCache`](basic-utilities.md#valdefscache) to define multiple `def`s in scope, use them, and prepend before the final expression."

### Keep generated code flat when it grows with the input

A fold that adds one level to the tree per subtype, field or element (`else` chains, `::` chains, `:::` chains) breaks
at a few hundred steps: the compiler's stack overflows, Scala 3.10 reports `Recursion limit exceeded`, and the method
is too large for the JIT. Dispatch on names with `MatchCase.matchOnValues` (a switch, split into chunks), split other
chains with `Expr.foldRightChunked`, and build collections with `List(VarArgs.from(items)*)` / `Expr.concatLists` - see
[Code for many cases or items](basic-utilities.md#code-for-many-cases-or-items-since-048). Test a derivation for a
type with a few hundred subtypes or fields on every Scala version you support, including the newest.

### Allow previewing macro logic

Macros allow us to show some information which is not an error:

!!! example "Hint from a macro"

    ```scala
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    import hearth.MacroCommons

    trait YourMacros { this: MacroCommons =>

      def macroImpl: Expr[String] = {
        // This will produce an info message during compilation/in IDE/in Scastie
        Environment.reportInfo("Some information")
        // This will produce a warning message during compilation/in IDE/in Scastie
        Environment.reportWarn("Some warning")

        Expr.quote { "result" }
      }
    }
    ```

It would be visible:

 - in the console during compilation
 - as a hint in IDE ([Metals](https://scalameta.org/metals/) with e.g. VS Code, IntelliJ)
 - as a hint in [Scastie](https://scastie.scala-lang.org/)

which isn't always true about `println`s (which would disappear if users compile using some compilation server).

To decide whether we want the logs shown, we could, e.g., provide a `scalac` option that would turn it on globally,
or an implicit which would enable these hints whenever it's imported into the scope:

!!! example "Dedicated type to enable showing logs"

    ```scala
    /** Import [[LogDerivation]] in the scope to preview how the derivation is done.
      *
      * Put outside of companion to prevent the implicit from being summoned automatically!
      */
    implicit val logDerivation: LogDerivation = LogDerivation()

    /** Special type - if its implicit is in scope then macros will log the derivation process.
      * 
      * Let's say it's in the `example` package.
      */
    sealed trait LogDerivation
    object LogDerivation {
      private object Instance extends LogDerivation
      def apply(): LogDerivation = Instance
    }
    ```

!!! example "Deciding whether or not to show log"

    ```scala
    // inside a trait with this: MacroCommons =>
    val LogDerivation: Type[example.LogDerivation] = Type.of[example.LogDerivation]

    /** Enables logging if we either:
      *   - import [[logDerivation]] in the scope
      *   - have set scalac option `-Xmacro-settings:show.logDerivation=true`
      */
    def shouldWeLogDerivation: Boolean = {
      implicit val LogDerivation: Type[example.LogDerivation] = LogDerivation
      def logDerivationImported = Expr.summonImplicit[example.LogDerivation].isDefined

      def logDerivationSetGlobally = (for {
        data <- Environment.typedSettings.toOption
        show <- data.get("show")
        shouldLog <- show.get("logDerivation").flatMap(_.asBoolean)
      // We don't want to fail the derivation
      // if we can't parse the settings.
      } yield shouldLog).getOrElse(false)

      logDerivationImported || logDerivationSetGlobally
    }

    if (shouldWeLogDerivation) {
      Environment.reportInfo("Some information")
    }
    ```

Unfortunately, on both Scala 2 and Scala 3, only the first such call provides a hint.
All the following will be no-ops, so we would have to aggregate the individual logs somehow.

Errors are handled differently: Hearth passes every `Environment.reportError` call to the compiler, and Scala 2 shows
only the first error reported at a position (so a later `reportErrorAndAbort` shows nothing new), while Scala 3 shows
all of them. Aggregating errors and reporting them once gives the same output on both.

One such approach would be to use a mutable collection to write to. Or passing around
an immutable collection, and have it updated (the `Writer` monad).

### Use namespaces in `Xmacro-settings`

`-Xmacro-settings` is a global Scalac option intended to pass information to macros - but all macros see all the settings.

To make sure that several projects won't accidentally use the same setting name for a different thing use some prefix
e.g. `name-of-your-library.` before the actual setting. Such prefixes will also be friendly to [parsing settings
as `hearth.data.Data` format](basic-utilities.md#macro-settings).

### Suppress warnings

It's bad UX if your users have to suppress the warnings for the code they haven't even written in the first place.

Consider generating code looking more or less like:

```scala
{
  @scala.annotation.nowarn // suppress the compiler's linters
  // suppress Wartremover and Scapegoat lints
  @SuppressWarnings("org.wartremover.warts.All", "all")
  val result = ...
  result
}
```

and testing your macros with a reasonably large number of compiler linters enabled.

## How to make a macro more maintainable?

I recommend working with a macro as if it were any other business logic that you would have to maintain for a while:

 - define an ADT for errors instead of passing around only raw `String`s - you can turn them into an error message
   at the end of the derivation
 - define helper methods and types, split large chunks of logic into smaller ones, give them high-level names
   that explain _what you are trying to achieve_
 - write tests for your macros - while they are unit tests (expand macro, check its results), since you cannot
   _mock_ inside of a macro, it might feel a bit like small integration tests
 - if you are used to conventions of Cats/Scalaz/ZIO, you might want to work with something like an IO monad
   to reuse your intuitions and habits
 - use `parTraverse` and `Parallel` when combining several independent results, e.g. results computed for
   each field of a `case class` or each subtype of an `enum`
 - cache intermediate results, by generating internally `def`s instead of multiple type class instances - a bunch
   of local `def`s do not require additional allocations, and might potentially allow your type class to be recursive
 - separate reusable runtime utilities from the code that has to be generated during compilation - and check the runtime
   utilities with [MiMa](https://github.com/lightbend-labs/mima)
   
How it translates to macros?

### Use the Macro `IO` monad

If you like to work with Cats/Scalaz/ZIO and would like to reuse your experience with these libraries,
then there is an optional `MIO` (Macro `IO`) monad.

The name only refers to how similar it is in usage to IO monads from established ecosystems, since there is little
need to use actual IO in macros. However:

 - it is lazy, non-memoized, and catches `NonFatal` exceptions

    !!! example "`MIO` type"

        ```scala
        import hearth.fp.effect.*

        val i: MIO[Int] = MIO {
          "this might throw".toInt
        }
        ```

 - it uses `hearth.fp.data.NonEmptyVector[Throwable]` as its error type already, allows both monadic composition
   (with fail-fast semantics) and `Parallel` (`.parMap2`, `.parTraverse`), which aggregates the errors from multiple
   `MIO`s

    !!! example "`.parTraverse` example"

        ```scala
        import hearth.fp.effect.*
        import hearth.fp.instances.*
        import hearth.fp.syntax.*

        list.parTraverse { (item: A) =>
          mioResult(item) // : MIO[B]
        } // : MIO[List[B]] aggregating errors from each `mioResult`!
        ```

 - it provides `MLocal` for controlled mutation

    !!! example "`MLocal` example"

        ```scala
        import hearth.fp.effect.*

        val counter = MLocal(initial = 0)(fork = i => i + 1)(join = (a, b) => a max b)
      
        // This is just a recipe for computation, it's not executed yet.
        // In this recipe we are reading the current value
        // of the counter, and logging it to 3 different levels.
        val printSth = for {
          i <- counter.get
          _ <- Log.info("Print info: counter is now $i")
          _ <- Log.warn("Print warning: counter is now $i")
          _ <- Log.error("Print error: counter is now $i")
        } yield 1
        ```

 - it provides `Log` utility for appending _scoped_ logs:

    !!! example "`Log` example"

        ```scala
        import hearth.fp.effect.*

        Log.namedScope("New nested scope") {
          Log.info("Started doing X") >>
            someMioOperation(args) *>
            Log.info("Done doing X")
        }
        ```

 - it provides direct-style `MIO.scoped { runSafe => ... }` for cases when monadic/parallel interfaces would be inconvenient or
   impossible to use, e.g.

    !!! example "Direct style (`MIO.scoped`) example"

        ```scala
        import hearth.fp.effect.*

        MIO.scoped { runSafe =>
          Expr.quote {
            new Show[A] {

              def show(a: A): String = Expr.splice {
                // good luck handling it with for-comprehension
                runSafe( errorReturningMethod(Expr.quote { a }) )
              }
            }
          }
        }
        ```

If the whole derivation was handled in `MIO`, and the result is some `MIO[Expr[A]]`, then you could, at once:

 - print its logs
 - return a successful `Expr[A]` or
 - combine failures into a single error message
 
with:

!!! example "Handle logging, showing errors and/or returning result at once"

    ```scala
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    //> using scala {{ scala.3 }}
    import hearth.MacroCommons
    import hearth.fp.effect.*

    trait YourMacros { this: MacroCommons =>

      /** Just an example, so we won't implement it */
      def computeMioResult[A: Type](expr: Expr[A]): MIO[Expr[String]]

      /** Converts the [[MIO]] results into an [[Expr]] or error message. */
      def deriveOrFail[A: Type](value: Expr[A]): Expr[String] =
        Log.namedScope(s"Derivation for ${Type.prettyPrint[A]}") {
          computeMioResult(value)
        }
        .runToExprOrFail("Our macro derivation") { (errorLogs, errors) =>
          val errorsStr = errors.toVector.map { error => error.getMessage  }.mkString("\n")

          s"""Failed to derive Show for ${Type.prettyPrint[A]}:
             |$errorsStr
             |Error logs:
             |$errorLogs
             |""".stripMargin
        }
    }
    ```

However, all of these are completely optional, if you are not fond of this style of programming,
then you can simply not use it.

### Use named scopes with `Log`s

If you are computing some smaller part of a whole expression returned by a macro, it's worth
wrapping it in its own named scope. When rendering the whole log the nesting will help
telling the story of what actually happened, and what is related to what.

!!! example "Nested logs with named scope"

    ```scala
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}
    //> using scala {{ scala.3 }}
    import hearth.fp.effect.*

    Log.namedScope("I want all logs here grouped and indented!") {
      Log.info("log 1") >>
        Log.info("log 2") >>
        Log.info("log 3") >>
        Log.info("log 4")
    }
    ```

### Use MiMa to check all your runtime code

...and make sure that macros are only calling these runtime utilities [that MiMa is checking](https://github.com/lightbend-labs/mima).

Then you can rewrite all your macro's internals and change what code is output by a macro - if the interfaces you call, and the type you instantiate haven't broken compatibility,
the generated code will keep working even if it is linked against a newer runtime version.

But to make sure that _the behavior of the code generated by a macro_ is the same (minus fixed bugs) you have to write tests.

To plan your API changes in advance, and check how you could evolve it without breaking changes for the user, try [Mimalyzer](https://mimalyzer.indoorvivants.com/).

For broader guidance on publishing and maintaining Scala libraries, see the [Library Author Guide](https://docs.scala-lang.org/overviews/contributors/index.html) and [Resources & Further Reading](resources.md).

## How to make a macro fast?

A macro has two costs: the code it **generates** runs in your users' programs, and the macro itself runs in their
**compiler**, once per expansion. Different people pay them at different times, so measure both. Measure before you
optimize, too: several obvious-looking optimizations turned out not to matter (they are listed at the end).

### Runtime: what the generated code costs

The [derivation checklist](derivation-checklist.md#generated-code-quality) lists the rules in short form. Here is why
they matter.

#### Build instances with a factory and lambdas, not an anonymous class per expansion

Every expansion of `new TC[A] { def ... }` compiles to its own `.class` file. Derive a few hundred instances, and that
is a few hundred classes to load, verify and keep in metaspace. Put one factory in your runtime code instead, and call
it with lambdas. A lambda compiles to `invokedynamic`, and no `.class` file is written for it:

```scala
// runtime code (public, checked with MiMa)
object ShowFactories {
  def instance[A](f: A => String): Show[A] = new Show[A] { def show(a: A): String = f(a) }
}

// macro
Expr.quote { ShowFactories.instance[A]((a: A) => Expr.splice(showBody(Expr.quote(a)))) }
```

Kindlings measured this switch with JMH: the instances run as fast as before (throughput within the error margin),
creating them is not slower (sometimes faster, sometimes the same), each derived instance no longer adds a class, and
each one adds about a third of the bytecode it used to. In test suites that derive instances at hundreds of call
sites, anonymous classes were most of the compiled classes (about 3 MB per Scala version in one library we checked).

If the type class is a SAM (a single abstract method, no constructor parameters, no fields), you do not even need a
factory: a lambda ascribed to the type class, `((a: A) => ...): Show[A]`, is an instance. On Scala 3 it never gets a
class of its own. Scala 2.13 writes an anonymous class for it when the trait also has concrete methods (checked with
both compilers), so keep SAM type classes you derive on Scala 2 free of concrete members, or use a factory.

Keep the anonymous class only when you must: a mock or a proxy has to subclass the user's type (see
`AnonymousInstance`), the type class has many methods with big bodies, or a framework serializes the instance and a
lambda would capture the wrong outer object.

Hearth follows the same rule in the code it emits itself (since 0.4.8): `isCollection.factory` refers to the
collection's own `Factory` (`List`, `Vector`, `Map`, ..., but also `Option`, `::`, `String` and `Iterator`) or, for
Java collections, creates `hearth.runtime.StatefulFactory` with lambdas, and `TypeName.derived` creates
`TypeName.Precomputed` (with `TypeName.Precomputed.of`, a factory with a fixed signature, so that the code already
generated in users' modules keeps working when `TypeName` grows). Earlier versions wrote an anonymous `Factory` and `Builder` at every use, and an anonymous
`TypeName` per expansion: 179 of the 320 anonymous classes in Hearth's own test classes, per Scala version.

#### Cache once per instance, not once per call

Wrap the **whole instance** in `cache.toValDefs.use { _ => ... }`. Then the summoned instances, regular expressions and
helper `def`s are created once, when the instance is. If you wrap only a method body instead, they are local values
created again on every call - Kindlings saw a 6x slowdown from that.

Hearth leaves out the cached `def`s and `lazy val`s that nothing refers to. Past 16 cached `lazy val`s in one scope it
moves them into a holder object (one extra class), because a local definition that captures hundreds of local
`lazy val`s would exceed the JVM limit of 254 method parameters. `hearth.lazyValHolderThreshold` and
`hearth.lazyValHolderSize` control this, see [`ValDefs`](basic-utilities.md#valdefs).

Do not emit a local `lazy val` in code that runs per call: each one allocates a holder and initializes through a
synchronized block.

#### Decide at compile time what is known at compile time

If the configuration can be evaluated with `Expr.semiEval`, branch in the macro and emit only the code that is needed:
precomputed field names, no `if (config.x)` per field. Keep the runtime path as a fallback, because `semiEval` refuses
some inputs (for example a configuration defined in the module being compiled), and test that path too.

Built-in types (`Int`, `String`, ...) can be written with direct calls instead of a summoned instance. Only do it when
the user has not provided an implicit for the type: check with `Expr.summoning` / `Expr.summonImplicitIgnoring`.

#### Do not assume that loops and typed locals beat a runtime helper taking a lambda

It is tempting to splice every per-element body into a `while` loop (`isCollection.foreach(expr)(item => body)`) and
to keep decoded fields in typed local `var`s (`ValDefs.createVar`) instead of an `Array[Any]` and closures, on the
grounds that this avoids a `Function1` call per element and boxing. Kindlings measured both with JMH, and neither was
faster:

- Collection encoders generated as a loop calling the item's encoder (circe, YAML, sconfig, PureConfig, UBJSON, XML)
  ran at 0.88-0.97x the speed of a runtime helper taking a `Function1` (`encodeIterable(xs, f)`), and allocated the
  same or more bytes per operation. Each call site of such a helper passes one item type, so the lambda is monomorphic
  and the JIT inlines it.
- A UBJSON decoder using typed locals instead of `Array[Any]` and closures ran at 0.77-0.93x the earlier speed, though
  it allocated 7-13% less. A JFR profile showed half of the decoding time in the reader (`ByteArrayInputStream.read()`,
  synchronized, called once per byte) and about 2% in the generated code.

So the simpler runtime helper taking a lambda is a good default: it is as fast or faster at a monomorphic call site,
easier to write, and its code is MiMa-checked instead of copied into every expansion. The second measurement shows
another point: find out where the time goes (JFR, `-prof gc`) before you change the shape of the generated code.

Loops and typed locals can still pay off, but treat that as something to measure, not a default. Our reasoning (not
measured) is that they can help where a helper's call site is megamorphic (many lambda classes reach the same call),
or where primitives would be boxed across such a call. `isCollection.foreach` remains useful when you need a loop for
another reason, e.g. to update local state; the standard providers iterate without copying (arrays and strings by
index, `Option` with `isDefined`, iterators and Java collections with their own iterators). Keeping a method under the
JIT and JVM size limits is a separate concern, see the next section.

Pre-size builders with `sizeHintForBuilder` (a negative size at runtime means "unknown") when the source collection's
size is known. This was measured: when Chimney's generated code stopped pre-sizing them, building `Array` targets ran at
0.55x the earlier speed in its JMH benchmarks; with the size hint back, at 0.99x. A decoder reading a format has no
source collection to measure, so this does not apply there.

#### Keep generated methods small and linear

HotSpot never JIT-compiles a method over 8000 bytes of bytecode, and 64 KB is a compile error ("Method too large").
Code that grows faster than linearly with the number of fields crosses both limits on wide types: in Kindlings one
decoder became 5x slower at about 26 fields with default values, and failed to compile at 88. The rules and how to
test them are in [Keep generated code flat when it grows with the input](#keep-generated-code-flat-when-it-grows-with-the-input)
and the [derivation checklist](derivation-checklist.md#keep-the-generated-code-linear). Add a test that derives the
instance for a 100-field type and fails when any generated method exceeds 8000 bytes, on both Scala versions.

#### Check what you emit

- `javap -c -p` the classes that call your macro. Look for one `$anon` class per derived type, `LazyRef` in methods
  that run per call, and methods over 8000 bytes. `BoxesRunTime` or `Function1.apply` in a loop are not a problem by
  themselves (see above): change them only when a benchmark shows they cost something.
- JMH-benchmark the generated code against hand-written code or against the library you replace, and benchmark again
  before keeping a change to the shape of the generated code. Include a wide type and the runtime-configuration path,
  and use `-prof gc` for allocations.

### Compile time: what the expansion costs

A Hearth macro costs about as much as a hand-written one doing the same work. What makes a build slow is how many
expansions there are and how much each one does: implicit searches, listing members, deriving the same types again.
The numbers below come from compiling the same code with and without each change, comparing the compiler thread's CPU
time over several runs.

#### Derive a type graph once, not at every call site

One expansion that derives a whole graph, with a cached `def` per type, is cheaper than an implicit search that
enters your macro again for each nested type, which is cheaper again than deriving the graph again at every call site
(see [sanely-automatic derivation](#use-sanely-automatic-type-class-derivation)). An implicit search costs 10-100x more
than setting up Hearth for an expansion (microseconds).

If users derive at every call (`x.toJson` through an `inline`/implicit entry point with automatic derivation), each call
site is a new expansion that derives everything again - and, with an anonymous class, adds a class. Tell users to
define instances once where it matters (`derives`, a `given`/`implicit val`), or offer a way to restrict where
derivation happens.

#### Give up early, before the expensive work

`CaseClass.parse`, summoning and printing types for messages cost much more than setting Hearth up. A macro that the
compiler tries for many types it cannot handle (an implicit macro tried for every type in scope) should check the cheap
condition first and abort before parsing.

#### Keep `Log.namedScope` and `Rule.yielded` texts cheap

`Log.info` takes its message by name, so it costs nothing when logging is off. `Log.namedScope(name)` and
`Rule.yielded(reasons*)` do not: a scope named `s"Encoding ${field.prettyPrint}"` prints the type on every expansion,
even with logging off. Use constant names, or names built from cheap strings (`Type.shortName`, field names), and put
the details in a `Log.info` inside the scope. Printing a type is memoized per expansion, so you do not need your own
cache, but the first print of a type, or any print of an `Expr`, still costs microseconds. Key your caches by type
(`Type.Cache`, `ValDefsCache` compare types with `=:=`), not by printed names.

#### List members untyped when you only need names or symbols

`Type[A].methods` describes every member as a typed `Method`, resolving all its parameter and return types. To build
an ignore list for implicit search, or to find one member by name, select only what you need with
`Method.select[A].implicitOnly` / `.named(name)` (`.toUntypedList` when `UntypedMethod`s are enough), and leave out
`.sorted` when the order does not matter. On a companion object with 300 members this was 0.05-0.2 ms per expansion instead of 0.4-0.55 ms.

#### Build trees flat

A `foldRight` of `::` quotes makes a tree nested once per element: typing and transforming it doubled the compile time
of a test file in our measurement, and a few hundred elements overflow the compiler's stack. Build the list with one
quote, `Expr.quote(List[A](Expr.splice(VarArgs.from[A](items))*))`, or with `Expr.concatLists` / `Expr.foldRightChunked`
when you must combine parts. The same goes for statements: a `foldLeft` that wraps the block built so far in a new
`{ acc; next }` per field nests the statements once per field. Put them in one block instead, see
[Code for many cases or items](basic-utilities.md#code-for-many-cases-or-items-since-048).

#### Quotes cost a few microseconds per use on Scala 3

Scala 3 unpickles a quote the first time an expansion uses it, and copies the tree at each further use in the same
expansion. We measured about 4-5 µs per use more than the same tree built with `quotes.reflect` (400 expansions using
one quote 50 times each). Cross Quotes compile to ordinary quotes, so they cost the same as native quotes (within the
noise of the same measurement), with the default post-typer rewriting or with `typed=false`. A macro with few quotes
per expansion but many tiny expansions pays the unpickling every time. This matters only for tens of thousands of
quote uses per compilation; rewriting per-field code into hand-built trees is rarely worth the maintenance cost.

#### Profile before you change anything

- `-Xmacro-settings:hearth.mioBenchmarkScopes=true` with `hearth.mioBenchmarkFlameGraphDir=<dir>` writes a flame graph
  of your named scopes per expansion (see [Micro FP](micro-fp.md#benchmarking-scopes-and-flame-graphs)).
- For the whole compilation, record JFR on a HotSpot JDK (e.g. Temurin) and filter the stacks to your macro package
  and to `hearth`.
- Compare the compiler thread's CPU time over several runs, not one wall-clock time: on a busy machine the wall clock
  varies by 20-40%.

#### What did not help

These looked promising and were measured, so you do not have to try them:

- Making Hearth's set-up lazier: it takes microseconds per expansion.
- Caching printed type names yourself: Hearth already does.
- Replacing quotes with hand-built trees across a whole library: one library's test suites compiled in the same time
  with and without such replacements.

The same goes for the generated code: loops instead of a runtime helper taking a lambda, and typed local `var`s
instead of `Array[Any]` and closures, were measured in Kindlings and were slower (see
[Do not assume that loops and typed locals beat a runtime helper taking a lambda](#do-not-assume-that-loops-and-typed-locals-beat-a-runtime-helper-taking-a-lambda)).

## How to debug macros, implicits and other metaprogramming utilities?

Debugging macros, implicit resolution, and compiler behavior in Scala relies on a mix of compiler flags, AST inspection, and controlled instrumentation. The techniques below are well-established, documented, and commonly used in real compiler and library work.

If you want to write a library that uses metaprogramming under the hood, you will have to learn these eventually.
But try to provide your users good enough error messages (and some debugging utilities e.g. logging from a macro if an implicit is present),
that they won't have to learn these themselves.

### Inspect macro expansion (Scala 2)

It's useful if we want to see how some macro would expand.
But since it shows results for _every_ macro expansion in a single compilation unit, I'd recommend using it in some REPL or a dedicated module,
and only work on a single case reproducing the issue we are trying to investigate.

!!! hint "If only the final tree is of interest, consider [Hearth's debugging utilities instead](debug-utilities.md)."

**What it gives you**:

  *	Visibility into macro expansion steps
  *	Ability to see generated trees without modifying macro code

**How**:

  *	Add to scalac options macro debug flags:
    *	`-Ymacro-debug-lite`
    *	`-Ymacro-debug-verbose`
  *	You can control the expansion:
    *	`-Ymacro-expand:none|normal|discard`

**When to use**:

  *	Macro expands incorrectly or unexpectedly
  *	Expansion differs between call sites
  *	You want compiler-side visibility without printlns

**Sources**:

  *	[Scala compiler options](https://docs.scala-lang.org/overviews/compiler-options/)

### Inspect compiler phases

It's useful when debugging a compiler plugin, or if want to find out how some phase is named to print its output.
(The later is virtually unusable in larger codebases, so it only makes sense if we can isolate a small snipped reproducing our issue, as it will still produce several screens of output).

**What it gives you**:

  *	A complete list of compiler phases
  *	Ability to understand where a transformation or failure happens

**How**:

  *	List phases by:
    *	Scala 2 & 3: `-Vphases` / `-Xshow-phases`
  *	Print trees after specific phases:
    *	`-Vprint:<phase>`
    *	`-Vprint-types`
    *	`-Vprint-pos`
  *	Interactive AST browser:
    *	`-Vbrowse:<phase> / -Ybrowse`
  * Additional compiler-level debugging switches
    *	Phase logging: `-Vlog:<phase>`
    *	Typer tracing: `-Vtyper`
    *	Tree validation: `-Ycheck:<phase>`
    *	Interactive error prompt: `-Xprompt`

**When to use**:

  *	Macro expansion happens but later phases break it
  *	Implicit is resolved but erased/transformed unexpectedly
  *	You need to know which phase introduced or removed a tree

**Sources**:

  *	[Compiler options (Scala 2)](https://docs.scala-lang.org/overviews/compiler-options/)
  *	[Scala 2 → Scala 3 option lookup](https://docs.scala-lang.org/scala3/guides/migration/options-lookup.html)

### Inspect implicit resolution

It's useful when the issue we have is not a macro expansion, but understanding which implicits are generated
(any perhaps which are missing). It's a more "pro" alternative to the ["binary search" approach](#binary-search-implicit-resolution-failures).

!!! hint "If implicit resolution succeeds, and you only want to see what exactly it generated, consider [Hearth's debugging utilities instead](debug-utilities.md)."

**What it gives you**:

  *	Full trace of implicit search
  *	Explanation why a candidate was rejected
  *	Compact or verbose resolution trees

**How**:

  *	Legacy logging:
    *	`-Xlog-implicits`
  *	Modern ([splain](https://github.com/tek/splain)-based) diagnostics:
    *	`-Vimplicits`
    *	`-Vimplicits-verbose-tree`
    * prior to `2.13.16` required a [`splain`](https://github.com/tek/splain) compiler plugin
  *	Explain mode:
    *	Scala 3: `-explain`, `-explain-types`

**When to use**:

  *	“Implicit not found” with many candidates
  *	Ambiguous implicit errors
  *	Typeclass derivation failures

**Sources**:

  *	[Compiler error options](https://docs.scala-lang.org/overviews/compiler-options/errors.html)
  *	[Scala 2.13.6 release (splain integration)](https://www.scala-lang.org/news/2.13.6/)
  *	[splain plugin (historical context)](https://github.com/tek/splain)
  *	[Practical walkthrough of implicit debugging](https://medium.com/virtuslab/debugging-implicits-2666b38ae415)

### “Binary search” implicit resolution failures

It's useful if you suspect that the investigation would be quick, and you can actually save some time
but not editing your build tool's compler's options. Or if you don't want to read long diagnostic outputs,
or need a debugging that could be performed by a LLM, just by checking if there are compilation errors.

If there is a lot of implicits, no obvious candidated where to start, and no clear idea which implicits
are already manually defined in the scope (rather than imported into it as low priority), this approach
can be rather tedious.

(It's also a great showcase why macro-based recursive derivation with some logging and user-oriented error messages,
can offer better user experience than Shapeless or Mirror-based approach).

**What it gives you**:

  *	Isolation of which implicit candidate causes failure
  *	Understanding of search scope and priority

**How**:

  *	Introduce temporary/stub implicits:
    * for compilation it's enough to write e.g. `implicit val fooEncoder: Encoder[Foo] = ???`
    * if you debugging e.g. `case class` create such stub for each field's type (avoiding duplicates!),
      if it's `sealed`/`enum`, create it for every case, etc
    * do not add a stub if you know that you defined such implicit in the same scope!
    *	force resolution with `implicitly[T]`, `summon[T]` (on Scala 3) or library's summon method
    * add/remove stubs until the code compiles
  * Comment out half of the stubs, and check if it still compiles
    * If it does, uncomment them and comment out the other half, check if it compiles
  * (Assuming it's only 1 implicit that's missing/ambiguous), now you should have 2 groups of stubs: one proved to
    not be needed (import or implicit in companion can be picked up), and one that is
  * Remove the unnecessary group of stubs
  * Commend out half of the remaining ones, and repeat the process
  * Continue until you identified the stub that is necessary to work:
    * if it's a type that cannot be derived - check if you are yet to define it, or have you missed importing it
    * if it's a type that can be derived, but it failed - you have to repeat the process for all its components
      (implicits for fields or subtypes)

**When to use**:

  *	Large implicit scopes
  *	Derivation stacks with multiple fallback instances
  *	Confusing error messages even with -Vimplicits

**Sources**:

  *	[StackOverflow discussion of implicit debugging techniques](https://stackoverflow.com/questions/59348301/in-scala-2-or-3-is-it-possible-to-debug-implicit-resolution-process-in-runtime)
  *	[Phase-level inspection (typer) in practice](https://medium.com/virtuslab/debugging-implicits-2666b38ae415)

### Printing and inspecting trees inside macros (Scala 2)

It's useful when working on a macro, and you want to e.g. create some code by hand, pass it to macro to print it,
and learn the shape of AST to create it yourself. Or if you already build the AST to check if it does what you want.

!!! hint "If you want better printing output (syntax highlighting, indentation), consider [better-printers](better-printers.md)."

!!! hint "If you are using [Hearth's basic utilities](basic-utilities.md), `expr.prettyPrint`, `expr.prettyAST`, `tpe.prettyPrint`, etc. is already using better printers under the hood!"

!!! hint "If you only want to debug one macro, and avoid printing intermediate results for every expansion, consider [Hearth's tools for selective debugging](basic-utilities.md#debug-helpers)."

**What it gives you**:

  *	Raw and desugared ASTs
  *	Generated source-like output

**How**:

  *	`showRaw(tree)`
  *	`showCode(tree)`

**Sources**:

  *	[Scala reflection printers API](https://www.scala-lang.org/api/2.13.1/scala-reflect/scala/reflect/api/Printers.html)

### Printing and inspecting trees inside macros (Scala 3)

It's useful when working on a macro, and you want to e.g. create some code by hand, pass it to macro to print it,
and learn the shape of AST to create it yourself. Or if you already build the AST to check if it does what you want.

!!! hint "If you want better printing output of AST (syntax highlighting, indentation), consider [better-printers](better-printers.md)."

!!! hint "If you are using [Hearth's basic utilities](basic-utilities.md), `expr.prettyPrint`, `expr.prettyAST`, `tpe.prettyPrint`, etc. is already using better printers or `.show(...)` under the hood!"

!!! hint "If you only want to debug one macro, and avoid printing intermediate results for every expansion, consider [Hearth's tools for selective debugging](basic-utilities.md#debug-helpers)."

**What it gives you**:

  *	Typed and untyped trees
  *	Structured or code-like output

**How**:

  * `tree.show(using Printer.TreeStructure)`
  * `tree.show(using Printer.Code)`

**Sources**:

  *	[Scala 3 reflection guide](https://docs.scala-lang.org/scala3/guides/macros/reflection.html)

## How to test macros effectively?

Testing macros is challenging because they cannot be tested in the same compilation unit where they are defined. Hearth provides the **hearth-munit** module with specialized testing utilities to make macro testing easier and more maintainable.

### Installation

To use **hearth-munit** in your tests:

!!! example "[sbt](https://www.scala-sbt.org/)"

    JVM only:

    ```scala
    libraryDependencies += "com.kubuszok" %% "hearth-munit" % "{{ hearth_version() }}" % Test
    ```

    JVM/Scala.js/Scala Native via [sbt-crossproject](https://github.com/portable-scala/sbt-crossproject), [sbt-projectmatrix](https://github.com/sbt/sbt-projectmatrix) or sbt 2:

    ```scala
    libraryDependencies += "com.kubuszok" %%% "hearth-munit" % "{{ hearth_version() }}" % Test
    ```

!!! example "[Scala CLI](https://scala-cli.virtuslab.org/)"

    JVM only:

    ```scala
    //> using test.dep "com.kubuszok::hearth-munit:{{ hearth_version() }}"
    ```

    JVM/Scala.js/Scala Native:

    ```scala
    //> using test.dep "com.kubuszok::hearth-munit::{{ hearth_version() }}"
    ```

!!! warning

    **hearth-munit** depends on the [core Hearth library](basic-utilities.md#installation), so if you add hearth-munit, you'll automatically get hearth as well.

### Test suite types

#### hearth.Suite

The base test suite providing:
- **Test grouping** with `group()` method for organizing tests hierarchically
- **Simple assertions** with `==>` operator for any type equality
- **Specialized assertions** with `<==>` operator for `String` and `hearth.data.Data` with diff output

#### hearth.MacroSuite

Extends `Suite` with compile-time error checking utilities:
- **Check error presence**: `compileErrors("code").check("expected text in error")`
- **Check error absence**: `compileErrors("code").checkNot("text that should not appear")`
- **Verify errors exist**: `compileErrors("code").arePresent()`

#### hearth.ScalaCheckSuite

Combines `Suite` with ScalaCheck for property-based testing (`property(name)(prop)`, `===` with diffs for `Data`/`String`), with `Arbitrary` instances for `hearth.fp.data.NonEmptyList`/`NonEmptyVector`/`NonEmptyMap`, `MEval` and `MIO`.

### Testing multiple properties with Data

The **hearth.data.Data** structure is a JSON-like format that allows testing multiple related properties in a single macro expansion.

**Why use Data?**
- Macros cannot be tested in the same compilation unit where they're defined
- Creating separate macros for each property is tedious and slow to compile
- Data lets you gather multiple test assertions from one macro invocation

**Pattern:**

1. **Create a fixture macro** that returns `Expr[Data]`
2. **Expose as a macro** in Scala 2/3 adapters
3. **Test multiple properties** in your spec using `<==>` for clear diffs

!!! example "Complete macro testing example"

    ```scala
    // file: src/main/scala/myfeature/MyFeatureFixtureImpl.scala - part of macro testing example
    //> using scala {{ scala.3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    package myfeature

    import hearth.*
    import hearth.data.Data
    import hearth.std.*
    import scala.quoted.*

    object MyFeatureFixtureImpl {
      def testTypeInfo[A](using q: Quotes, tpe: Type[A]): Expr[Data] = {
        val mc = new MacroCommonsScala3(using q) {}
        import mc.*

        // Strip ANSI color codes from prettyPrint output for cleaner test comparisons
        val typeName = Type[A].prettyPrint.replaceAll("\u001b\\[([0-9]+)m", "")

        Expr(Data.map(
          "typeName" -> Data(typeName),
          "isSealed" -> Data(Type[A].isSealed)
        ))
      }
    }
    ```

    ```scala
    // file: src/main/scala-3/myfeature/MyFeatureFixture.scala - part of macro testing example
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    package myfeature

    import hearth.data.Data
    import scala.quoted.*

    object MyFeatureFixture {
      inline def testTypeInfo[A]: Data = ${ MyFeatureFixtureImpl.testTypeInfo[A] }
    }
    ```

    ```scala
    // file: src/test/scala/myfeature/MyFeatureSpec.scala - part of macro testing example
    //> using test.dep com.kubuszok::hearth-munit:{{ hearth_version() }}

    package myfeature

    import hearth.MacroSuite
    import hearth.data.Data

    final class MyFeatureSpec extends MacroSuite {
      test("Option[Int] type info") {
        MyFeatureFixture.testTypeInfo[Option[Int]] <==> Data.map(
          "typeName" -> Data("scala.Option[scala.Int]"),
          "isSealed" -> Data(true)
        )
      }
    }
    ```

### Assertion operators

**Use `==>` for simple equality** assertions on any type. On failure it throws an `AssertionError` with `==> assertion failed:` followed by `<actual> != <expected>`

**Use `<==>` for `String` and `hearth.data.Data`** comparisons with detailed diff output. Essential for comparing multi-line strings or complex Data structures.

**When to use which:**
- Use `==>` for: primitives, simple objects, small collections, boolean conditions
- Use `<==>` for: macro-generated strings, error messages, Data structures from fixtures

### Benefits of this approach

- Single macro expansion tests multiple related properties
- `<==>` operator provides clear diff when any property fails
- Easy to add new properties without creating new macros
- Scales well for complex macro behavior validation
