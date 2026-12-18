# Annotation trees by compiler version

Reference for how each compiler represents the arguments of an annotation, as macros see it in
`Type.annotations`, `Method.annotations` and `Parameter.annotations`. `Annotations.parse` (platform hook
`Expr.annotationConstructorCall` in `ExprsScala2.scala` / `ExprsScala3.scala`) relies on it, and so does every test of
annotation arguments.

Examples below use:

```scala
final class withDefaults(val name: String = "default-name", val weight: Int = 10, val enabled: Boolean = true)
    extends scala.annotation.StaticAnnotation
final class twoLists(val first: String)(val second: Int = 2) extends scala.annotation.StaticAnnotation
```

## Summary

| Compiler       | Omitted argument (`@withDefaults`)        | Named argument that is not a literal (`weight = "abcd".length`) | Arguments of a 2nd parameter list |
|----------------|-------------------------------------------|-----------------------------------------------------------------|-----------------------------------|
| Scala 3        | call of the default getter                | kept, in a `Block` of local `val`s                              | kept                              |
| Scala 2.13.16  | call of the default getter                | **lost** (reference to a local value that is not kept)          | **dropped**                       |
| Scala 2.13.17+ | **the default's value** (looks written)   | kept                                                            | **dropped**                       |

So only Scala 3 tells written arguments from defaults in every case. On Scala 2, the value of every argument
(written, or default) is known except for 2.13.16's lost ones.

## Scala 3

 - An omitted argument is a call of the companion's default getter, `withDefaults.$lessinit$greater$default$N`
   (applied to the earlier parameter lists for a parameter of a later list, to the type arguments for a generic
   annotation).
 - A named argument stays wrapped in `NamedArg(name, arg)`, already in the parameter's position.
 - A named argument that is not a literal is evaluated first, in the written order, so the call is wrapped in
   `Block(List(ValDef(weight$1, rhs), ValDef(name$1, <default getter call>), ...), new withDefaults(name$1, weight = weight$1, ...))`:
   the arguments are `Ident`s of these `val`s, whose right-hand sides hold the actual arguments.
 - Varargs are `Typed(Repeated(elements, _), _)`; a sequence passed as `seq*` is `Typed(seq, <repeated type>)`.
 - Every parameter list is a nested `Apply`.

## Scala 2.13.16

 - Annotation trees are untypechecked: the `Select(New(tpt), <init>)` of the constructor has no symbol (with several
   constructors, pick one by arity - the compiler fills in every non-vararg argument - or retypecheck a copy), while
   `tpt` still has the annotation's type.
 - An omitted argument is a call of `withDefaults.<init>$default$N`.
 - With any named argument the compiler warns ("Usage of named or default arguments transformed this annotation
   constructor call into a block") and keeps in place only the arguments that are literals (or otherwise safe to
   inline); the defaults and every other argument are replaced with `Ident(x$N)`, references to `<artifact>` local
   values that the annotation does not keep (see `x$` in [Scala 2 Synthetic Names Catalog](scala2-synthetic-names-catalog.md)).
   A lifted written argument cannot be told from a lifted default: the symbols have no position, written ones just get
   lower numbers.
 - Only the first parameter list is kept ("Implementation limitation: multiple argument lists on annotations are
   currently not supported; ignoring arguments").
 - Varargs are passed as separate arguments, the last ones of the list; passing a sequence (`seq: _*`) to an
   annotation does not compile.

## Scala 2.13.17+

As 2.13.16, except:

 - an omitted argument holds the default's expression itself (`Literal(Constant("default-name"))`, `Select(Ident(scala), scala.None)`),
   with no position nor attachment marking it, so it is indistinguishable from a written argument with that value,
 - named arguments that are not literals are kept.

## Testing

Assertions on what is written and what is left to the default cannot be shared between Scala 2 tiers, and there is no
2.13.16-only source directory (`scala-lts-2` is also compiled by the Next-LTS tier at 2.13.18). So:

 - shared specs (`hearth.typed.AnnotationsSpec`) assert only what is the same everywhere - the value an argument
   evaluates to, written or default (`testParsedAnnotationValues`),
 - `scala-3` specs assert written vs default (`testParsedAnnotations`),
 - `scala-next-lts-2` specs assert the 2.13.17+ behavior,
 - examples that do not compile on Scala 2 (spreading a sequence) go to `hearth-tests/src/main/scala-3`, and examples
   that make Scala 2 warn are annotated with `@scala.annotation.nowarn` (which does not reach an annotation on the
   class itself, only the ones inside it).
