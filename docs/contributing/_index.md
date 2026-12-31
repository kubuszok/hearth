# Contributing documentation

The referenced documents should be detailed, unambiguous, and informative enough to enable both human contribution
as well as guide agentic coding and debugging.


## Architectural overview and code guidelines

 1. [Architecture overview](architecture-overview.md) - always relevant for implementing new features and debugging or fixing existing ones;
    its "Runtime and compile-time packages" section says what to update when you add or move a package in a published module
 2. [Guidelines for code style](guidelines-for-code-style.md) - always relevant for creating new or modifying existing code
 3. [Guidelines for tests](guidelines-for-tests.md) - relevant for writing new tests
 4. [Binary compatibility and mix-ins](binary-compatibility-and-mixins.md) - how MiMa is configured and which breakages actually affect users (mix-in linearization vs. nested additions); read before suppressing any MiMa error
 5. [Typed (symbol-aware) Cross-Quotes on Scala 3](typed-cross-quotes-on-scala-3.md) - the default (since 0.4.8) symbol-aware mode of the Scala 3 plugin and its `typed=false` fallback: design, test rows, compiler-version compatibility, caveats
 6. [Generated macro entry points (`@CrossMacroBundle`, `@CrossMacro`)](cross-macro.md) - the Scala 2 macro annotations and the Scala 3 plugin phase that generate bundles and entry points from one shared source file: design, the facts of both compilers it relies on, how each mistake is reported (once), test matrix
 7. [0.5 API sketch](0.5-api-sketch.md) - (research/0.5 only) the 0.5 entry points of every API family that could not grow backward-compatibly, the 0.4 APIs they deprecate, the growth mechanism of each, and the open questions for the maintainer


## Instructions for adding new code, tests and documentation

### Instruction for debugging a macro

If we add some debug code to a macro, it will be printed out in every macro expansion.
To make it easier to debug only the expansion we are interested in, we can use some Hearth utilities.

[Instruction for debugging a macro](instruction-for-debugging-a-macro.md).

### Instruction for developing a basic utility

This instruction covers adding new utilities or extending support for new types in the hearth library.

[Instruction for developing a basic utility](instruction-for-developing-basic-utility.md).

### Instruction for developing type constructors

This instruction covers adding new features, fixing bugs, or extending `Type.CtorN` (type constructors).
It documents the code generation architecture, naming conventions, build wiring, and known pitfalls
(dollar sign escaping, Scala 3 synthetic parameter naming, etc.).

[Instruction for developing type constructors](instruction-for-developing-type-constructors.md).

### User-defined type constructors: design and edge cases

How users define type constructors of kinds Hearth does not ship (`Type.Ctor`, `Type.Ctor.applyTypeArgs`,
`unapplyTypeArgs`, `Type.Ctor.Of`), why they are not generated from annotated signatures, and the edge-case matrix
(kinds, forms of constructors, use sites, several constructors in scope, platforms, mistakes with their messages) that
the tests follow.

[User-defined type constructors](user-defined-type-constructors.md).

### Instruction for developing documentation snippets

Ideally, all utilities should have a section/subsection with examples showing how they can be used with a macro code.
Ideally, each such example should be a snippet (or a group of snippets) that can be run using Scala CLI.

[Instruction for developing documentation snippets](instruction-for-developing-documentation-snippets.md).


## Reference

### Scala 2 Synthetic Names Catalog

Catalog of all compiler-generated synthetic name patterns in Scala 2.13 (e.g. `rassoc$N`, `evidence$N`, `x$N`,
`stabilizer$N`, etc.) that may appear in typechecked trees. Understanding these is critical for `showCodePretty`
and `removeMacroSuffix` — any post-processing that strips `$N` suffixes must be careful not to break compiler-generated
unique names.

[Scala 2 Synthetic Names Catalog](scala2-synthetic-names-catalog.md).

### Annotation trees by compiler version

How Scala 3, Scala 2.13.16 and Scala 2.13.17+ represent omitted, named and vararg arguments of annotations (and which
of them they lose). Relevant for `Annotations.parse` and for tests of annotation arguments, which cannot assert the
same thing on every compiler.

[Annotation trees by compiler version](annotation-trees-by-compiler-version.md).


## Instructions for fixing bugs and compilation errors

### Instruction for fixing a bug (end-to-end workflow)

Complete workflow for reproducing bugs with failing tests, applying fixes, and verifying them.
Covers clean/compile/test cycles, incremental compilation gotchas, and MCP limitations.

[Instruction for fixing a bug](instruction-for-fixing-a-bug.md).

### Instruction for fixing `':' expected but identifier found.`

This happens when there is some special character at the end of the name, e.g. `?` right before `:` type ascription.

**Example:**
```
[error]  [path to file]: ':' expected but identifier found.
[error]         companionExpr_??: Expr_??,
```

[Instruction for fixing `':' expected but identifier found.`](instruction-for-fixing-colon-expected-but-identifier-found.md).

### Instruction for fixing Cross-Quotes errors on Scala 2 caused by Better-Printers

When you see compilation errors with paths like:
```
[error] [path to project]/hearth/<macro>:[row]:[column] ...
```

This indicates an error in a **generated quasiquote** by `cross-quotes` on Scala 2.

**Example:**
```
[error] /Users/dev/hearth/<macro>:15:23: expected ")" but found identifier
```
This suggests `better-printers` generated a quasiquote with unbalanced parentheses or incorrect syntax at that position.

[Instruction for fixing Cross-Quotes errors on Scala 2 caused by Better-Printers](instruction-for-fixing-cross-quotes-errors-on-scala-2-caused-by-better-printers.md).

### Instruction for fixing Cross-Quotes errors on Scala 2 caused by undetected implicit

When you see generated code containing type names like `someValue.Underlying` (where `someValue` is in scope via an `import`),
the compilation of the macro with `Expr.quote`, `Type.of`, or `Type.CtorN.of` succeeds without errors,
but the expansion of that macro fails.

**Example:**
TODO

[Instruction for fixing Cross-Quotes errors on Scala 2 caused by undetected implicit](instruction-for-fixing-cross-quotes-errors-on-scala-2-caused-by-undetected-implicit.md).

### Instruction for fixing Cross-Quotes errors on Scala 3 caused by undetected implicit

When you see generated code containing type names like `someValue.Underlying` (where `someValue` is in scope via an `import`),
the compilation of the macro with `Expr.quote`, `Type.of`, or `Type.CtorN.of` succeeds without errors,
but the expansion of that macro fails.

(TODO there is an actual error by Scala 3  emitted during compilation but I do not remember it, I'd have to recreate it)

**Example:**
TODO

[Instruction for fixing Cross-Quotes errors on Scala 3 caused by undetected implicit](instruction-for-fixing-cross-quotes-errors-on-scala-3-caused-by-undetected-implicit.md).

### Instruction for fixing `forward reference to value` caused by implicit

It happens when you write:

```scala
// With Cross-Quotes
implicit val someType: Type[A] = Type.of[A]
```

**Example error:**
```
forward reference to value ... defined on line ... extends over definition of value ...
```

[Instruction for fixing `forward reference to value` caused by implicit](instruction-for-fixing-forward-reference-to-value.md).

### Instruction for fixing ScopeException in Scala 3 caused by raw quotes

When code in Scala 3 platform-specific files uses raw `'{ ... }` or `${ ... }` (as opposed to `Expr.quote` / `Expr.splice`)
inside a closure that may execute in a nested Quotes context, the expansion fails with a `ScopeException`.

**Example error:**
```
[error] .../SomeFile.scala:42:9: Cannot call `asTerm` on an `Expr` that was defined in a different `Quotes` context.
```
or
```
scala.quoted.runtime.impl.ScopeException:
  Cannot call `asTerm` on an `Expr` that was defined in a different `Quotes` context.
```

The fix is to wrap the closure body with `withQuotes { ... }`, which provides `CrossQuotes.ctx[Quotes]` (the
dynamically current Quotes) as the implicit, replacing the stale class-level one.

[Instruction for fixing ScopeException in Scala 3 caused by raw quotes](instruction-for-fixing-scope-exception-in-scala-3-caused-by-raw-quotes.md).
