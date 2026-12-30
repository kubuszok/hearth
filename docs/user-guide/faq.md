# FAQ

## Why is this necessary? Couldn't Scala 3 just support Scala 2 macros?

**No.**

Macros are closely tied to the compiler's internals. Scala 2 and Scala 3 have different compilers with different internals, and such a translation layer
could be more complex than either of the compilers (if anyone would be willing to fund it).

Hearth is possible, because:

 - it's **not a translation layer** that would run arbitrary Scala 2 macros on Scala 3, it's **one high-level
   abstraction over 2 low-level APIs**
 - its API covers **what macros commonly need** (inspecting and constructing types, case classes, enums, methods,
   building code) rather than every compiler feature - and for anything outside of it, the native API of each compiler
   is still available (see [Will Hearth get in my way when I need the low-level API?](#will-hearth-get-in-my-way-when-i-need-the-low-level-api))
 - under the hood it relies on compiler-specific techniques that are not always "elegant", but that are tested against
   corner cases on both compilers and all platforms - so you don't have to discover them yourself

## Do I need this library if I don't want to cross-compile?

**If your macro does more than quote values - most likely yes.**

Hearth's main value is in robust, tested utilities that handle the corner cases your users would otherwise report to
you, and in a high-level API that lets you (or your coding agent) glue together well-defined building blocks instead of
building ASTs by hand. That is just as useful for a Scala 3-only or Scala 2-only macro, and Hearth supports them
directly: see the [Scala 2-only and Scala 3-only examples](basic-utilities.md#your-first-hearth-based-macro).

Only the simplest macros can skip it:

If your macro only needs to quote and unquote values — with no programmatic logic for generating the quoted code — you
might not need macros at all. Scala 3's `inline` defs, `inline match`, `scala.compiletime` utilities and
`scala.deriving.Mirror` can handle many use cases without ever touching the macro API directly. Scala 2's quasiquotes
similarly cover simple interpolation-style code generation reasonably well on their own.

However, once your macro needs to **inspect types, traverse fields, match on type structure, or construct ASTs
programmatically** — anything beyond straightforward quoting — you are working with the compiler's reflection API.
And that is where things get difficult:

 - Scala 3's `quoted.reflect` (aka TASTy Reflect) is a **large, complex API** that mirrors the compiler's internal
   tree representation. Using it effectively requires understanding compiler internals: how trees are typed, how
   symbols relate to definitions, how ownership works, and how to navigate the AST without breaking invariants.
 - Scala 2's macro API (`scala.reflect.macros` / `scala.reflect.api`) has similar complexity with its own set of
   footguns: universes, tree attachments, positions, manual type application, and the ever-present risk of
   accidentally creating untyped trees.
 - Both APIs are **poorly documented**, have **surprising edge cases**, and produce **cryptic error messages**
   when something goes wrong.

For any macro that goes beyond a toy example, this complexity adds up quickly. Hearth tries to absorb as much of that
burden as possible by providing high-level, tested abstractions over these low-level APIs — so you can focus on
_what_ your macro should generate rather than _how_ to convince the compiler to accept it.

There are also many gotchas even for common cases:

 - type parameters aren't automatically applied; if a class has type parameters they need to be
   reapplied to its methods and child subtypes
 - constructing pattern-matching on Scala 3 requires building the AST from scratch
 - quasi-quoting expressions on Scala 2 offers no help from the IDE since all it sees is
   an interpolated `String`
 - constructing names for `val`s, `var`s, `lazy val`s, `def`s, bindings in pattern-matching...
   requires "fresh name generation" to avoid accidental name conflicts
 - providing a healthy architecture of a macro — with error handling, user-friendly debugging,
   composing code with FP patterns known from other ecosystems — would feel discouraging if one had to reimplement
   all the utilities from scratch for each new macro

All of the above and more contribute to bad UX for macro maintainers and discourage keeping the same good practices that we
use in other Scala projects. Providing a set of ready-to-use utilities helps make macro development sane.

## Do I need to use all of the utilities?

**No. You can use only the ones that you need.**

The dependencies between the modules are:

```
              Core (Basic Utilities)
                        ┃
       ┏━━━━━━━━━━━━━━━━╋━━━━━━━━━━━━━━━━┓
       ┃                ┃                ┃
Better Printers      Micro FP      Cross Quotes
```

This modular design allows picking only what you want to use:

 * you can use [Better Printers](better-printers.md) without using the rest of the utilities if you only want
   better output
 * you can use [Micro FP](micro-fp.md) if you only want to use a few type classes and/or Macro IO
 * you can use [Basic Utilities](basic-utilities.md) without explicitly depending on Better Printers or Micro FP
    * while core tries to not force you into FP-style, many utilities provide type class instances allowing
      e.g. `.map`, `.traverse`, `.parTraverse`, but also type classes provide instances for: `Id`, `Either`, `Option`, ...
      to allow you working with them without any new collection types
    * [Cross Quotes](cross-quotes.md) are completely optional; they are encouraged if you want to build for both Scala 2 and Scala 3,
      but if you only want to target one of them, you can work with quasi-quotes/quotes/ASTs directly
      (using them in a single-version macro is fine too - see [Do Cross Quotes add overhead?](#do-cross-quotes-add-overhead))

Utilities work best if used together, but it's easier to learn one tool at a time and reach for the next one
only once we stumble upon the problem that a new tool would solve.

## Does this library completely eliminate the need to learn macros?

**No. Its goal is to handle the most common cases with a sane API, but it's impossible to cover all cases.**

However, it should be able to provide enough utilities, that many macros could be implemented using only
the Hearth's APIs. And for remaining cases it could allow using a sane API for the majority of the time,
reaching for low-level (native) ASTs in one place, and keeping everything high-level everywhere else.

To implement these use-case-specific utilities you would have to know the macro API for the Scala version,
that you are working with, but since there should be only a small portion of the whole codebase, it would be easier
to test them (since you should be able to trust the behavior of the existing utilities).

## Will Hearth get in my way when I need the low-level API?

**No. Hearth limits how often you need the low-level API - it never takes it away.**

In platform-specific code (`MacroCommonsScala2`/`MacroCommonsScala3`) Hearth's types are the native ones:
`UntypedType` is `c.Type`/`TypeRepr`, `UntypedExpr` is `c.Tree`/`Term`, and every `Type`/`Expr` converts to them and
back. So you can write 90% of a macro with Hearth's API and the remaining 10% with the compiler's own, mixing the two
freely. In shared code, declare an abstract method and implement it per platform (see the tip in
[Library conventions](basic-utilities.md#library-conventions)).

## Do Cross Quotes add overhead?

**No overhead compared to native quotes: the rewriting happens once, when your macro library is compiled.**

Cross Quotes (`Expr.quote`/`Expr.splice`, `Type.of`) are rewritten into native quotes on Scala 3 (by a compiler
plugin) and into quasiquotes on Scala 2 (by macros) once, when the macro library itself is compiled. When users
expand your macro, it runs the same native quotes you would have written by hand, so it costs what those quotes cost.
On Scala 3 that is a few microseconds per use of a quote compared to a tree built with `quotes.reflect` (see
[Quotes cost a few microseconds per use on Scala 3](best-practices.md#quotes-cost-a-few-microseconds-per-use-on-scala-3)),
whether you write the quote natively or as a Cross Quote. And they are optional: a Scala 3-only macro can use
`'{ ... }`/`${ ... }` with all of Hearth's other utilities.

## Is Hearth only for type class derivation?

**No.** Most of our examples derive type classes, because that is the most common use of macros, but Hearth is
a general-purpose macro library. [Kindlings](https://github.com/kubuszok/kindlings) also uses it to implement
[optics](https://github.com/kubuszok/kindlings/tree/master/optics),
[dependency injection](https://github.com/kubuszok/kindlings/tree/master/di),
[mocking](https://github.com/kubuszok/kindlings/tree/master/mock) and
[parsers generated at compile time](https://github.com/kubuszok/kindlings/tree/master/parser).

## Are there any examples of real-world macros built with Hearth?

**Yes — [Kindlings](https://github.com/kubuszok/kindlings).**

Kindlings is a companion repository that re-implements several real-world macros using Hearth - type class
derivation, but also optics, dependency injection, mocking and parser generation. It serves multiple purposes:

 - **Primary test bed** — every Hearth utility is battle-tested through Kindlings. If a feature works in Kindlings'
   derivations, it works in practice. If something is missing or broken, Kindlings is usually where it surfaces first.
 - **Feature discovery** — Kindlings exercises what is possible today, reveals what is not yet implemented, and
   identifies which features are missing from Hearth.
 - **Quality bar** — we strive to provide _at least_ as good a user experience as the original libraries. When
   possible, we aim to do _better_ — leveraging Hearth's abstractions to produce clearer error messages, handle
   more edge cases, or simplify the user-facing API compared to the original implementations.

If you want to see how Hearth looks in a non-trivial macro codebase, Kindlings is the place to start.

## Is Cross-Building a macro supported?

**No.**

Scala 3 supports a concept described as [cross-building a macro](https://docs.scala-lang.org/scala3/guides/migration/tutorial-macro-cross-building.html).

What it means is that in Scala 3 code one is able to write:

```scala
object Macros {

  // this will be called only by Scala 2.13
  def macroMethod = macro scala2macroMethodImpl

  // this will be called only by Scala 3
  inline def macroMethod = ${ scala3macroMethodImpl }
}
```

and then compile and publish it as a Scala 3 artifact, and it will expand macros in both Scala 3 and Scala 2.13 (using this artifact via `Cross.for2_13Use3`).

The catch is that:

 1. both `scala2macroMethodImpl` and `scala3macroMethodImpl` have to be available where `macroMethod` is defined
 2. Scala 3 cannot compile the Scala 2's quasi-quotes (it can compile manually written ASTs)
 3. you cannot have on the classpath two versions of the same class - e.g. compiled once by 2.13 and once by 3

In practice it makes it virtually impossible to use when you need to provide a type class derivation via the companion object:

 1. the companion object would have to provide both `def macro` and `inline def`
 2. that means two non-abstract, stable definitions must exist, one with the compiled macro for Scala 2.13 and one for Scala 3
 3. if quasi-quotes are necessary (most of the time they are), the Scala 2.13 macro code would have to be moved to another module
 4. inside the macro you almost certainly need a `c.Type` definition of the type class
 5. that has to be defined in the same file as its companion object, which would live in the module that depends on the module containing the macro
 6. even if you find a creative workaround, the 2.13-only module with quasiquotes and the Scala 3 module with quotes would have to depend on
    the same module (either 2.13 or 3) to avoid different runtime versions of the same type class

It already creates something like:

```
Scala 2.13 OR 3 <──── Scala 2.13 ONLY <──── Scala 3 ONLY
└ runtime code        └ quasiquotes         ├ quotes
                                            ├ def macro using quasiquotes
                                            └ inline def using quotes
```

so even if we don't want a type class derivation defined in a companion object, it's a rather complex multimodule setup. If you want derivation (even the semi-automatic one),
you have to introduce some non-obvious solutions that make even the simplest macro feel rather scary.

I have seen very few examples of macros that could use cross-building, and none of them implemented a type class derivation.

Meanwhile, Hearth has [cross-quotes](cross-quotes.md) which are implemented by having something implemented differently on Scala 2 and on Scala 3,
while the types are named the same way, so using Hearth is already violating the requirements of this scheme.

Changing Hearth to allow it would be possible, but it would introduce a huge burden on the maintainers without providing much value to (most) users.
It allows sandwich, however, with macros being expanded by Scala 2.13 only or Scala 3 only (`2.13 module <- 3 module <- 2.13 module` module or `3 module <- 2.13 module <- 3 module`).

!!! note "TASTy reader limitations"

    Scala 3's TASTy reader can consume some Scala 2.13 artifacts, but it has significant limitations that affect macro cross-compilation strategies. For a detailed analysis of what works and what doesn't, see [The State of TASTy Reader](https://www.scala-lang.org/blog/state-of-tasty-reader.html) and the [Resources & Further Reading](resources.md) page.

## What are the requirements to use this library?

Currently Hearth is built against:

 - **Scala {{ scala.2_13 }}**
 - **Scala {{ scala.3 }}**

with **JDK 11** bytecode.

On Scala.js and Scala Native a library's artifacts depend on the standard libraries of the Scala.js/Scala Native
version that it was built with, and those win the dependency resolution over the older ones of your plugin - so a build
using it has to use at least that version. Hearth's artifacts are built with:

 - **Scala.js 1.23.0** - use sbt-scalajs 1.23.0+, the version of the `scalajs-library` it brings in
 - **Scala Native 0.5.14** (Hearth 0.4.7 was built with 0.5.13) - so your build needs sbt-scala-native 0.5.14+.
   Hearth follows the newest Scala Native release, so that problems in it are found and reported while Scala Native
   works towards 1.0

The features introduced by later versions of Scala/JDK (when already supported) are handled via runtime reflection and feature discovery.

These requirements might change, but we'll **try to stay on the lowest version** of Scala/JDK possible, **while testing against the newest**
(currently {{ scala.newest_2_13 }}, {{ scala.newest_3 }}).

## Why doesn't `CaseClass.construct` build my type, when a `Mirror` does?

Because its primary constructor is private, e.g. `final case class Email private (value: String)` with a smart
constructor `Email.from`. `CaseClass.construct` gives `None` when the constructor is not accessible under the
requested `visibility` (`Everywhere` by default; `AtCallSite` follows Scala's access rules for the place where the
macro expands), so a Hearth-based macro cannot silently skip the smart constructor's validation.

Scala 3's `Mirror.ProductOf[Email].fromProduct` builds such a value from anywhere. That is a known bug which the Scala
team plans to fix
([discussion](https://contributors.scala-lang.org/t/smart-constructors-bypassed-by-fromproduct-method-when-combined-with-mirrors/7586/32),
[core team meeting notes](https://contributors.scala-lang.org/t/core-team-meeting-notes/7529/18)). Do not pass
`visibility = Anywhere` to get the same behaviour: report an error, or call the smart constructor instead (see
"Private constructors and smart constructors" in [Basic Utilities](basic-utilities.md)).

## Can a coding agent (Claude Code, Codex, Cursor, ...) help me write macros with Hearth?

Yes. The [kubuszok agent skills marketplace](https://github.com/kubuszok/agent-skills) has a `hearth` plugin: skills
that teach coding agents how to use Hearth - project setup, Cross Quotes, type class derivation with `MIO`,
`CaseClass`/`Enum`, Standard Extensions, debugging and testing macros, the runtime utilities (`TypeName`, source
location), the pitfalls of cross-compiling, and a review checklist for macros before you release them. The skills
are checked against Hearth's sources and describe a specific Hearth version; they tell the agent to check the version
in your build.

In Claude Code:

```
/plugin marketplace add kubuszok/agent-skills
/plugin install hearth@kubuszok
```

In OpenAI Codex:

```bash
codex plugin marketplace add kubuszok/agent-skills
codex plugin add hearth@kubuszok
```

In OpenCode, Gemini CLI and other harnesses that read plain skill folders:

```bash
npx skills add https://github.com/kubuszok/agent-skills/tree/master/skills/hearth
```

The repository's README also covers GitHub Copilot CLI, Cursor and sharing the setup with a team. For a condensed overview without installing anything, point the agent at
[llms.txt](https://github.com/kubuszok/hearth/blob/master/docs/user-guide/llms.txt).

## Can I use micro-FP/MIO in the production code?

**It's not recommended.**

It's not common knowledge, but macros are _always expanded by the JVM_ - even if you are running them on a Scala.js or Scala Native build,
because Scala.js/Native actually create _both_ JVM bytecode _as well as_ the code for the other platform.

At the same time, when Scala.js/Scala Native are linking the final code, they only do it for the code that was actually used and called,
which means the macro code is stripped and it is _not_ checked for JVM-only code.

This allows us to, e.g., implement `DirectStyle` using features that are unavailable on Scala.js/Scala Native and would not be valid code
for cross-compilation. But if these "illegal" calls only happen in a macro, which is stripped before linking by Scala.js/Scala Native,
the issue never occurs.

Hearth is intended to be used within macros.

So if you only use it within macros, it works for all versions of Scala: JVM, JS, and Native. If you use it in production code
it might not link correctly on Scala.js/Scala Native.

Also, its MIO is _not_ truly parallel - such functionality is not needed for macros.

## Which parts of Hearth end up in my application at runtime? Can I remove the rest from a fat JAR?

Since 0.5.0 Hearth is published as separate artifacts for what runs in your application and what runs only inside the
compiler:

| Artifact             | What is there                                                                                                        | Needed at runtime |
|----------------------|----------------------------------------------------------------------------------------------------------------------|-------------------|
| `hearth-runtime`     | the classes that code generated by macros uses (`TypeName`, `Line`, `Text`, ...), the version classes and `Data`    | yes               |
| `hearth-compiletime` | everything else: the macro API (`MacroCommons`, `Type`, `Expr`, `CaseClass`, ...), the standard extensions, debugging | no                |
| `hearth`             | no code - it depends on `hearth-runtime` and `hearth-compiletime`, so builds that depended on it keep working        | -                 |

`hearth-compiletime` also brings `hearth-micro-fp`, `hearth-better-printers` and (on Scala 2.13) `hearth-cross-quotes`,
which are needed only during compilation too.

The macros of `hearth-runtime` (`TypeName.derived`, the givens of `hearth.source`, `JDKVersion.compiletimeJDKVersion`,
`ScalaVersion.byCompileTime`) are implemented in `hearth-compiletime`, which they find on the compile classpath. If it
is missing, every use of these macros fails to compile with an explanation of which artifact to add.

### Depending only on `hearth-runtime` at runtime

If your code uses Hearth's runtime utilities directly (e.g. `TypeName` or `Line`), depend on `hearth-runtime` normally,
and on `hearth-compiletime` only at compile time:

| Build tool | `hearth-runtime`                                      | `hearth-compiletime`                                                     |
|------------|-------------------------------------------------------|--------------------------------------------------------------------------|
| sbt        | `"com.kubuszok" %%% "hearth-runtime" % "<version>"`  | `"com.kubuszok" %%% "hearth-compiletime" % "<version>" % Provided`       |
| Scala CLI  | `//> using dep com.kubuszok::hearth-runtime::<version>` | `//> using compileOnly.dep com.kubuszok::hearth-compiletime::<version>` |
| Mill       | `ivyDeps` (Mill 1.x: `mvnDeps`)                       | `compileIvyDeps` (Mill 1.x: `compileMvnDeps`)                            |
| Maven      | `compile` scope                                       | `provided` scope                                                         |
| Gradle     | `implementation`                                      | `compileOnly` (and `testCompileOnly` if your tests use the macros)       |

Use the same version for both: if a build tool evicts only one of them, the macros report that the versions differ.

`% Provided` keeps `hearth-compiletime` on the compile and test classpaths but out of the runtime classpath, so it does
not get into a fat JAR built with sbt-assembly, and the Scala.js and Scala Native linkers do not need it either. Our CI
builds such an application on the JVM (a fat JAR, run with `java -jar`), Scala.js and Scala Native, and checks that it
contains no class of `hearth-compiletime`, of its dependencies or of the Scala compiler.

`provided` dependencies are not transitive. If you publish a library that calls `TypeName.derived` in its own code,
its users get only the instances it derived, which is fine. If your library exposes a macro that expands to these macros
in its users' code (a Scala 3 `inline def` calling `TypeName.derived`, a Scala 2 macro generating a call to it), its
users need `hearth-compiletime` too: depend on `hearth`, or tell them to add `hearth-compiletime`.

### Libraries built with Hearth

Libraries built with Hearth usually depend on `hearth` in the normal `Compile` scope, so all of Hearth ends up on your
runtime classpath, and in every fat JAR (uberjar) built with sbt-assembly, Maven Shade, Gradle Shadow, etc. Most of that
code only runs inside the compiler, while macros are being expanded. Your application never loads it.

!!! note "This only matters on the JVM"

    Scala.js and Scala Native linkers keep only the code that is reachable from your program, so the compile-time
    part of Hearth is dropped from the output anyway.

The tables below list packages, not single classes, so they stay valid when the library grows. Our CI checks that the
code which Hearth's macros generate in our test suite refers only to the packages listed as used at runtime, and that
the classes of these packages need nothing else from Hearth.

### Used at runtime: keep

| Package                               | Artifact | What is there                                                                                                                                                                                                                                   |
|---------------------------------------|----------|-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `hearth.source`                       | `hearth-runtime` | `Line`, `File`, `FileName`, `MethodName`, `Location`, `Text` - values materialized by macros at the call site and then passed around in your code                                                                                      |
| `hearth.typename`                     | `hearth-runtime` | `TypeName[A]` - the instances created by `TypeName.derived` are generated code that runs in your program                                                                                                                               |
| `hearth.runtime`                      | `hearth-runtime` | `StatefulFactory` - the `Factory` that the code generated for Java collections (`IsCollection` of the standard extensions) builds them with                                                                                              |
| `hearth` (classes directly in it only) | `hearth-runtime`, `hearth-compiletime` | `HearthVersion`, `ScalaVersion`, `JDKVersion`, `LanguageVersion`, `Platform` (in `hearth-runtime`) - usable at runtime (e.g. `JDKVersion.runtimeJDKVersion`), and macros can lift them into the generated code. The other classes there (`MacroCommons`, `Environments`, `MacroAdapters`, `GenerateCtor`, ...) are in `hearth-compiletime` and run only during compilation |

### Used at runtime, but probably only in tests

| Package                                                     | Artifact       | What is there                                                                                                                                                       |
|-------------------------------------------------------------|----------------|---------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `hearth.data`                                               | `hearth-runtime` | `Data` and `DiffEntry` - a JSON-like value that a macro can turn into code (`ExprCodec[Data]`), mostly used to test what a macro computed. Safe to drop if nothing in your production code uses `Data` |
| `hearth` (`Suite`, `MacroSuite`, `ScalaCheckSuite`)         | `hearth-munit` | test suites for MUnit. This artifact should be added with `% Test`, so it should never get into a fat JAR. If it does, fix the dependency scope instead of filtering it out |

### Used only during macro expansion: safe to remove

| Package / dependency                                               | Artifact                                  | Notes                                                                                                                         |
|--------------------------------------------------------------------|-------------------------------------------|-------------------------------------------------------------------------------------------------------------------------------|
| `hearth.typed`, `hearth.untyped`                                   | `hearth-compiletime`                      | the core macro APIs - by far the largest part of the library                                                                  |
| `hearth.std` (with `hearth.std.extensions`), `META-INF/services/hearth.*` | `hearth-compiletime`               | standard extensions, which are loaded with `ServiceLoader` by the compiler during macro expansion                             |
| `hearth.debug`                                                     | `hearth-compiletime`                      | `Debug.withFinalCodeInIDE` etc. expand to the expression they were given, so the generated code never calls them              |
| `hearth.internal`                                                  | `hearth-compiletime`                      | macro implementations of the runtime utilities (`TypeName.derived`, `Line`, `File`, `Text`, `JDKVersion.compiletimeJDKVersion`, ...) |
| `hearth.internal.runtime`                                          | `hearth-runtime`                          | what the macros of the runtime utilities point to: they load the implementations from `hearth-compiletime` with `ServiceLoader` during compilation. A few dozen small classes that the code generated by these macros never refers to |
| `hearth.fp`                                                        | `hearth-micro-fp` (whole artifact)        | unless you use micro-FP in your own production code, which [is not recommended](#can-i-use-micro-fpmio-in-the-production-code) |
| `hearth.treeprinter`                                               | `hearth-better-printers` (whole artifact) |                                                                                                                               |
| `hearth.cq`                                                        | `hearth-cross-quotes` (whole artifact)    | on Scala 2 it is a library dependency; on Scala 3 it is a compiler plugin, which never gets on the runtime classpath          |
| `scala-compiler` (with `jline`, `java-diff-utils`)                 | Scala 2.13 only, `provided` scope in Hearth's POMs | Hearth needs it only to compile its own macros, which run inside the compiler; it is no longer a transitive dependency, so it will not be on your classpath unless something else pulls it in (e.g. you run the Scala compiler or the REPL) |
| `scala-reflect`                                                    | Scala 2.13 only, `provided` scope in Hearth's POMs | Hearth's runtime classes do not need it, but other libraries that use Scala 2 runtime reflection do - remove it only if nothing else in your application uses it |

Libraries built with Hearth have the same split: their macro implementations are compile-time only, too. Check
their documentation for the packages they can tell you to remove.

!!! note "Writing macros on Scala 2.13 outside sbt"

    Because `scala-compiler` is `provided` (not transitive) since Hearth versions after 0.4.6, the module that
    *implements* macros needs it on the compile classpath explicitly when you do not use sbt (which adds the compiler
    by itself): `"org.scala-lang" % "scala-compiler" % "<scala-version>" % "provided"` in Maven/Gradle, or
    `//> using dep org.scala-lang:scala-compiler:<scala-version>` in Scala CLI.

!!! warning "Scala 3 multi-stage programming"

    With `scala.quoted.staging` the compiler runs inside your application, so macro code is called at runtime, and
    the "compile-time only" packages above become runtime dependencies. We have **not tested** whether Hearth works
    with staging. If you use it, keep all of Hearth in your fat JAR (and please tell us whether it works).

### Example: sbt-assembly

Since the compile-time part of Hearth is in its own artifacts, removing whole jars is enough:

```scala
// build.sbt (sbt 1.x, sbt-assembly 2.x)
assembly / assemblyExcludedJars := {
  val compileTimeOnlyJars = Seq(
    "hearth-compiletime_",
    "hearth-better-printers_",
    "hearth-cross-quotes_",
    "hearth-micro-fp_"
    // Scala 2.13 only - no longer transitive dependencies of Hearth (`provided` scope),
    // but still present if something else in your build pulls in the compiler (e.g. the REPL)
    // "scala-compiler-",
    // "jline-",
    // "java-diff-utils-"
  )
  (assembly / fullClasspath).value.filter { jar =>
    compileTimeOnlyJars.exists(jar.data.getName.startsWith)
  }
}

assembly / assemblyMergeStrategy := {
  // optional: a few dozen small classes of hearth-runtime that only the compiler uses
  case PathList("hearth", "internal", "runtime", _*) => MergeStrategy.discard
  // uncomment if nothing in your production code uses hearth.data.Data:
  // case PathList("hearth", "data", _*) => MergeStrategy.discard
  case other =>
    val defaultStrategy = (assembly / assemblyMergeStrategy).value
    defaultStrategy(other)
}
```

Run your application (or its integration tests) from the fat JAR afterwards. A `NoClassDefFoundError` mentioning
`hearth/...` means that something does need the removed package at runtime: put it back, and please report which
class was missing.

## How to fix `forward reference to value ... defined on line ... extends over definition of value ...`?

It happened when you write:

```scala
// With Cross-Quotes
implicit val someType: Type[A] = Type.of[A]
```

Depending on the platform, it translates to:

```scala
// Scala 2
implicit val someType: Type[A] = c.weakTypeTag[A]
```

or

```scala
// Scala 3
implicit val someType: Type[A] = scala.quoted.Type.of[A]
```

In both cases the native macro utility summons `Type[A]` - since we are just declaring `implicit`/`given` of that type
we are creating a circular dependency. We have to prevent the utility from summoning its own result by:

```scala
// In one scope, that does not define implicit Type[A]:
private val SomeType = Type.of[A]

locally {
  // In another scope, where we can expose a computed result as an implicit:
  implicit val someType: Type[A] = SomeType
}
```

While it's a bit mundane, it makes it rather explicit which types we are using or not, and where.

## How to fix `ScopeException: Cannot call 'asTerm' on an 'Expr' that was defined in a different 'Quotes' context`?

This error occurs when native Scala 3 `'{ ... }` / `${ ... }` syntax is used with Hearth's builders (e.g. `LambdaBuilder`,
`ValDefBuilder`) without properly managing the `scala.quoted.Quotes` context.

!!! example "The full error message example"

    ```
    scala.quoted.runtime.impl.ScopeException:
      Cannot call `asTerm` on an `Expr` that was defined in a different `Quotes` context.
    ```

!!! example "The call site error example"

    ```
    [error] .../SomeFile.scala:42:9:
      Cannot call `asTerm` on an `Expr` that was
      defined in a different `Quotes` context.
    ```

**Most likely cause:** you are using native Scala 3 quotes (`'{ ... }` / `${ ... }`) in a Scala 3-only codebase without wrapping
them with `passQuotes` and `withQuotes`. Hearth builders store closures that may execute in a different `Quotes` context than the
one captured from the lexical scope, causing a mismatch.

**Fix:** wrap every `${ ... }` splice that calls Hearth utilities with `passQuotes`, and every `'{ ... }` quote with `withQuotes`:

!!! example "Wrapping with `passQuotes` and `withQuotes`"

    ```scala
    withQuotes {
      '{
        val x = ${ passQuotes {
          // Hearth builder code here
        } }
        x
      }
    }
    ```

See [`passQuotes` and `withQuotes`](basic-utilities.md#passquotes-and-withquotes-scala-3-only) for a full explanation and runnable example.

!!! note "Not an issue with Cross Quotes"

    If you use `Expr.quote` / `Expr.splice` ([Cross Quotes](cross-quotes.md)), the `Quotes` context is managed automatically
    and this error should not occur. If it does, please
    [file a bug report](https://github.com/kubuszok/hearth/issues/new).

## How to fix a macro failing with `StackOverflowError`?

A deep but legitimate recursion during macro expansion - a derivation of a deeply nested or recursive type, or the
compiler's own recursion in the typer or the implicit search - can exhaust the stack of the thread that runs the
compiler. This is a limitation of the Scala compiler, not a bug in the macro. Since Hearth 0.4.8 `runToExprOrFail`
reports it as a compilation error (`Macro '...' failed with a StackOverflowError`) instead of crashing the compiler.

Raising the stack size of the JVM that runs the compiler (`-Xss`) usually solves it:

- **sbt**: a line `-Xss8m` in `.jvmopts` in the project's root, or start sbt with `sbt -J-Xss8m`. A running sbt server
  keeps its old settings, so restart it.
- **Mill**: a line `-Xss8m` in `.mill-jvm-opts` in the project's root (one option per line). Mill 1.x also accepts
  `//| mill-jvm-opts: ["-Xss8m"]` in the header of `build.mill`.
- **Scala CLI**: `--bloop-java-opt -Xss16m`. Scala CLI compiles in the Bloop server, which already runs with `-Xss4m`,
  so `--java-opt` (options of the JVM running your program) does not help. Stop the running server first with
  `scala-cli --power bloop exit`, so that it starts again with the new option.

If raising the stack size does not help, the recursion is probably endless: e.g. a recursive type derived again and
again instead of being cached (see [`ValDefsCache`](basic-utilities.md#valdefscache)).
