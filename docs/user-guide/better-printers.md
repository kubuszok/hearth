# Better Printers

Built-in tree/type printers in macros have their limitations:

 - Scala 2's `showCode` and `showRaw`: have no syntax highlighting and no line breaks and indentations, that makes reading code easier
 - Scala 3's `Printer.TreeAnsiCode` and `Printer.TypeReprAnsiCode` are fixing that, but `Printer.TreeStructure` has no support
   for syntax highlighting

This module addresses these shortcomings by providing improved printers with syntax highlighting and proper formatting for both Scala 2 and Scala 3.

!!! note "Scala 2 vs Scala 3 Differences"
    The implementations for Scala 2 and Scala 3 are **platform-specific** and use different underlying APIs:
    
    - **Scala 2**: Uses `showCodePretty` and `showRawPretty` methods that extend Scala 2's `CodePrinter` and `RawTreePrinter`
    - **Scala 3**: Uses `FormattedTreeStructure` and `FormattedTreeStructureAnsi` printers that extend Scala 3's `Printer[Tree]`
    
    While both provide similar functionality (syntax highlighting and formatting), they **do not aim for identical output** due to fundamental differences in how Scala 2 and Scala 3 represent ASTs. The output format will differ between platforms, but both provide improved readability over the built-in printers.

## Basic Utilities integrations

If you are using `MacroCommons`, you are using Better Printers already and don't need to add them to your project:

 - on Scala 2: `Expr.prettyPrint(expr)`/`expr.prettyPrint`, `Expr.plainPrint(expr)`/`expr.plainPrint`,
   `Expr.prettyAST(expr)`/`expr.prettyAST` and `Expr.plainAST(expr)`/`expr.plainAST`
 - on Scala 3: `Expr.prettyAST(expr)`/`expr.prettyAST` and `Expr.plainAST(expr)`/`expr.plainAST` - code printing
   (`prettyPrint`/`plainPrint`) uses the compiler's `Printer.TreeAnsiCode`/`Printer.TreeCode`, since the module has no
   Scala 3 code printer

`Type.prettyPrint[A]`/`Type[A].prettyPrint` and `Type.plainPrint[A]`/`Type[A].plainPrint` print types consistently on
both versions.

Setting `-Xmacro-settings:hearth.betterPrintersShouldFailOnUnsupportedTree=false` (default: `true`) makes the printers
print a placeholder instead of failing on a tree they do not support.

## Installation

[![Hearth Better Printers JVM versions](https://index.scala-lang.org/kubuszok/hearth/hearth-better-printers/latest.svg?platform=jvm)](https://central.sonatype.com/search?q=hearth&namespace=com.kubuszok&name=hearth-better-printers_3) <br>

!!! notice "Installation is only necessary if you want to use Better Printers without the core Hearth library."

!!! example "[sbt](https://www.scala-sbt.org/)"

    ```scala
    libraryDependencies +=
      "com.kubuszok" %% "hearth-better-printers" % "{{ hearth_version() }}"
    ```

!!! example "[Scala CLI](https://scala-cli.virtuslab.org/)"
    
    ```scala
    //> using dep com.kubuszok::hearth-better-printers::{{ hearth_version() }}
    ```

!!! tip "Using a coding agent?"

    Install the `hearth` agent skills, so that the agent knows Hearth's API and pitfalls. In Claude Code:

    ```
    /plugin marketplace add kubuszok/agent-skills
    /plugin install hearth@kubuszok
    ```

    For Codex, Cursor, GitHub Copilot, OpenCode, Gemini CLI and others, see the
    [agent-skills README](https://github.com/kubuszok/agent-skills#installation).

## Standalone usage

### When to Use What

**Scala 2:**
- `showCodePretty`: Use when you want to print code as it would appear in source (human-readable Scala code)
- `showRawPretty`: Use when you want to see the raw AST structure (useful for debugging macro implementations)
- `SyntaxHighlight.ANSI`: Use for terminal/console output with colors
- `SyntaxHighlight.plain`: Use when you need plain text without ANSI codes (e.g., for IDE hints or logs)

**Scala 3:**
- `FormattedTreeStructureAnsi`: Use for terminal/console output with colors and formatting
- `FormattedTreeStructure`: Use when you need plain text without ANSI codes (e.g., for IDE hints or logs)

Both provide indentation and formatting improvements over the built-in printers.

!!! example "Scala 2"

    ```scala
    // file: Printers.scala - part of Scala 2 example
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::hearth-better-printers::{{ hearth_version() }}

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    import hearth.treeprinter.{ShowCodePrettyScala2, SyntaxHighlight}

    // Mix-in ShowCodePrettyScala2 using `c` as the name of the `blackbox.Context` value.
    class Printers(val c: blackbox.Context) extends ShowCodePrettyScala2 {

      import c.universe._, c.internal._

      def previewASTImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] = c.Expr[String](
        // Use SyntaxHighlight.plain for plain text
        q"${showRawPretty(expr.tree, SyntaxHighlight.ANSI)}"
      )

      def previewCodeImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] = c.Expr[String](
        // Use SyntaxHighlight.plain for plain text
        q"${showCodePretty(expr.tree, SyntaxHighlight.ANSI)}"
      )
    }

    object Printers {

      def previewAST[A](expr: A): String = macro Printers.previewASTImpl[A]

      def previewCode[A](expr: A): String = macro Printers.previewCodeImpl[A]
    }
    ```

    ```scala
    // file: Printers.test.scala - part of Scala 2 example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class PrintersSpec extends munit.FunSuite {

      test("Print") {
        println(Printers.previewAST(2 + 2))
        println(Printers.previewCode(2 + 2))
      }
    }
    ```

!!! example "Scala 3"

    ```scala
    // file: Printers.scala - part of Scala 3 example
    //> using scala {{ scala.3 }}
    //> using dep com.kubuszok::hearth-better-printers::{{ hearth_version() }}

    import scala.quoted.*

    import hearth.treeprinter.ShowCodePrettyScala3

    // Mix-in ShowCodePrettyScala3 using `quotes` as the name of the `Quotes` value.
    class Printers(using val quotes: Quotes) extends ShowCodePrettyScala3 {

      import quotes.*, quotes.reflect.*

      def previewAST[A: Type](expr: Expr[A]): Expr[String] = Expr(
        // Use FormattedTreeStructure for plain text
        expr.asTerm.show(using FormattedTreeStructureAnsi)
      )
      
      def previewCode[A: Type](expr: Expr[A]): Expr[String] = Expr(
        // For code-like output, use Printer.TreeAnsiCode
        expr.asTerm.show(using Printer.TreeAnsiCode)
      )
    }

    object Printers {

      inline def previewAST[A](inline expr: A): String = ${ previewASTImpl('{ expr }) }
      def previewASTImpl[A: Type](expr: Expr[A])
          (using q: Quotes): Expr[String] =
        (new Printers).previewAST(expr)

      inline def previewCode[A](inline expr: A): String = ${ previewCodeImpl('{ expr }) }
      def previewCodeImpl[A: Type](expr: Expr[A])
          (using q: Quotes): Expr[String] =
        (new Printers).previewCode(expr)
    }
    ```

    ```scala
    // file: Printers.test.scala - part of Scala 3 example
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class PrintersSpec extends munit.FunSuite {

      test("Print") {
        println(Printers.previewAST(2 + 2))  // Shows formatted AST structure
        println(Printers.previewCode(2 + 2))  // Shows formatted code
      }
    }
    ```

## Runtime-Aware Type Printing

Better Printers also provides **runtime-aware type printing** (since 0.3.0) through `RuntimeAwareTypePrinterScala2` and `RuntimeAwareTypePrinterScala3` traits. These are mixed into `MacroCommons` automatically.

Runtime-aware printing decomposes applied types (e.g., `Option[A]`) into their type constructor and arguments. For each type argument, a callback can provide a runtime `Expr[String]` to substitute in place of the compile-time name. Non-overridden parts fall back to the standard printer (plain, pretty, or short).

This is used internally by `Type.runtimePlainPrint`, `Type.runtimePrettyPrint`, and `Type.runtimeShortPrint` — see [Basic Utilities](basic-utilities.md) for the API. The `TypeName[A]` type class is built on top of these methods — see [Type Name Utilities](typename-utilities.md).

## Comparison with Built-in Printers

| Feature        | Scala 2 Built-in | Better Printers (Scala 2) | Scala 3 Built-in   | Better Printers (Scala 3) |
|----------------|------------------|---------------------------|--------------------|---------------------------|
| Code rendering |                  |                           |                    |                           |
| ANSI colors    | ❌                | ✅                         | ✅ (`TreeAnsiCode`) | (uses built-in)           |
| Indentation    | ❌                | ✅                         | ✅                  | (uses built-in)           |
| Tree rendering |                  |                           |                    |                           |
| ANSI colors    | ❌                | ✅                         | ❌                  | ✅                         |
| Indentation    | ❌                | ✅                         | ❌                  | ✅                         |

!!! tip
    If you're using `MacroCommons` from Hearth's Basic Utilities, you already have access to Better Printers through methods like `expr.prettyPrint` and `expr.prettyAST`. You don't need to use Better Printers directly unless you're building a standalone macro library.

## Post-processing: `removeMacroSuffix`

When Better Printers output is used through `MacroCommons` (via `expr.plainPrint`, `expr.prettyPrint`, etc.),
the result passes through `removeMacroSuffix` before being returned. This function strips `$macro$N` suffixes
from Hearth-generated fresh names (e.g. `myName$macro$1` → `myName`), making output cleaner and more stable
for testing.

!!! warning "Only Hearth's `$macro$N` pattern is stripped"
    `removeMacroSuffix` intentionally does **not** strip other `$N` suffixes (e.g. `rassoc$1`, `evidence$1`,
    `x$1`) that the Scala 2 compiler generates for right-associative operator desugaring, implicit evidence
    parameters, or fresh term names. These suffixes carry uniqueness guarantees that must be preserved,
    especially when the printed code is reparsed (as in cross-quotes).

    See the [Scala 2 Synthetic Names Catalog](https://github.com/kubuszok/hearth/blob/{{ git.commit }}/docs/contributing/scala2-synthetic-names-catalog.md) for the
    full list of compiler-generated name patterns.
