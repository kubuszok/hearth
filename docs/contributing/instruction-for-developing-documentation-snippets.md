# Instruction for developing documentation snippets

Ideally, all utilities should have a section/subsection with examples showing how they can be used with a macro code.
Ideally, each such example should be a snippet (or a group of snippets) that can be run using Scala CLI.


## Existing Documentation

- **README.md** - Project introduction
- **CONTRIBUTING.md** - Guide for the people who would like to set up their development environment and start contributing
- **AGENTS.md** - Entry point for coding agents
- **docs/contributing** - instructions about common development patterns usable for both humans and AI agents
- **docs/user-guide** - zensical-built documentation with Material-classic theme
  - `basic-utilities.md` - Basic macro utilities
  - `better-printers.md` - AST printing utilities
  - `cross-quotes.md` - Cross-platform quoting
  - `micro-fp.md` - FP utilities
  - `standard-extensions.md` - Utilities that are opinionated (contrary to basic utilities) but standardize on some common patterns
  - `debug-utilities.md` - Debugging tools
  - `source-utilities.md` - Source code utilities
  - `best-practices.md` - Best practices guide
  - `faq.md` - Frequently asked questions


## When to Update Documentation

Update documentation when:
- Adding new public APIs
- Changing existing behavior
- Adding new modules or significant features
- Fixing documentation errors

DO NOT create new documentation files unless explicitly permitted or requested.


## How to define runnable snippets

The generic snippet rules - pseudocode skipping, multi-file grouping (`file: name - part of group`, same-name
concatenation within a section), expected output/error markers, admonition indentation, cross-compilation
directives, and how to run/filter tests - are documented in the shared `scala-cli-md-spec-testing-docs` skill of the
[kubuszok/agent-skills](https://github.com/kubuszok/agent-skills) marketplace (`scala-cli-md-spec@kubuszok` plugin,
enabled in `.claude/settings.json`) and the [ScalaCLI.md Spec docs](https://github.com/kubuszok/scala-cli-md-spec).
Refer to them instead of duplicating them here. Hearth-specific conventions:

 * `{{ hearth_version() }}` is replaced by the value passed via `--extra \"hearth-version=...\"`
 * the docs config (`docs/zensical.toml` `[project.extra]`) is interpolated as well, e.g. `{{ scala.2_13 }}` or
   `{{ libraries.munit }}`

To ensure that snippets are cross-compilable, and actually expand macros, 4 files would be needed:

 1. file with the shared macro logic, defining dependencies on hearth and 2 targets:

    ```scala
    // file: src/main/scala/example/ExampleMacro.scala - part of example macro
    //> using scala {{ scala.newest_2_13 }} {{ scala.newest_3 }}
    //> using dep com.kubuszok::hearth:{{ hearth_version() }}

    trait ExampleMacro { this: hearth.MacroCommons =>
      // macro methods
    }
    ```

 2. Scala 2 adapter, with -Xsource:3 compiler option:

    ```scala
    // file: src/main/scala-2/example/Example.scala - part of example macro
    //> using target.scala {{ scala.2_13 }}
    //> using options -Xsource:3

    import scala.language.experimental.macros
    import scala.reflect.macros.blackbox

    class Example(val c: blackbox.Context) extends hearth.MacroCommonsScala2 with ExampleMacro {
      // method(s) forwarding to ExampleMacro method(s)
    }
    object Example {
      // def macro method(s) calling Example.methods
    }
    ```

 3. Scala 3 adapter, with a compiler plugin:

    ```scala
    // file: src/main/scala-3/example/Example.scala - part of example macro
    //> using target.scala {{ scala.3 }}
    //> using plugin com.kubuszok::hearth-cross-quotes::{{ hearth_version() }}

    import scala.quoted.*

    class Example(q: Quotes) extends hearth.MacroCommonsScala3(using q), ExampleMacro
    object Example {

      // inline def method(s) splicing
      // def methods accepting Types, Exprs and using Quotes and returning Expr
      // which forward to new Example(q).method
    }
    ```
  
 4. The test specification
    
    ```scala
    // file: src/test/scala/example/ExampleSpec.scala - part of example macro
    //> using test.dep org.scalameta::munit::{{ libraries.munit }}

    final class ExampleSpec extends munit.FunSuite {
      // tests
    }
    ```

`Example`, `ExampleMacro` and `ExampleSpec` can be changed to better reflect what the example is about.
It is important that these 4 files have different paths, so that test runner wouldn't decide to append one to another.

Similarly `example macro` in `part of example macro` can be changed - the important part is that all snippets are within
the same markdown section and contains `// file: [path to file] - part of [example name]` with the same `example name`.


## How to run and test runnable snippets

[ScalaCLI.md Spec](https://github.com/kubuszok/scala-cli-md-spec) requires [Scala CLI](https://scala-cli.virtuslab.org/) installed.
It also requires that all snippets are implemented as Scala CLI snippets. The CLI flags (`--list-only` dry-run,
`--test-only` globs, `--compile-only`) and the end-of-run ignored-snippets summary are documented in the shared
`scala-cli-md-spec-testing-docs` skill (see above).

Our documentation uses dependencies like:

```scala
//> using dep com.kubuszok::hearth:{{ hearth_version() }}
```

It will require us to provide the Hearth version to use in snippets, both for rendering the documentation - then
it's just substituted and rendered - and for running the snippets - then we need to also make sure that
either it's a published Hearth version, or that we published it locally.

We can publish the current artifacts for local testing with:

```bash
sbt --client "publish-local-for-tests"
```

then copy the `version` generated for the current commit, and run (from the project root) e.g.:

```bash
scala-cli run scripts/test-snippets.scala -- --extra "hearth-version=$hearth_version_that_we_copied" "$PWD/docs/user-guide"
# or filter to a section first (dry-run with --list-only):
scala-cli run scripts/test-snippets.scala -- --extra "hearth-version=$hearth_version_that_we_copied" "$PWD/docs/user-guide" --test-only 'basic-utilities.md#`JavaBean' --list-only
```
