package hearth

import scala.annotation.StaticAnnotation

/** Turns a def whose body is `CrossMacroBundle[Bundle](_.method(...))` into a macro entry point calling `method` of the
  * [[CrossMacroBundle]] trait `Bundle`, from one source file shared by Scala 2.13 and Scala 3.
  *
  * {{{
  * object Shows {
  *   @CrossMacro
  *   def derived[A](implicit config: ShowConfig): Show[A] = CrossMacroBundle[ShowMacros](_.deriveShow[A](config))
  *   @CrossMacro
  *   def refined: Any = CrossMacroBundle[ShowMacros].whitebox(_.refined)
  * }
  * }}}
  *
  * The entry point passes all of its parameters to the bundle's method, in order and in the same parameter lists
  * (implicit ones included; a method of an implicit class passes the class's parameter first, unless it is only
  * syntax; elsewhere `this` of the class, trait or object may come first, typed as the holder), and type arguments of
  * its choice. The bundle method takes an `Expr[X]` for each parameter `x: X`
  * (`VarArgs[X]` for `xs: X*`, `Expr[X]` for a by-name `=> X`) and returns an `Expr` of the def's result type (or of
  * its subtype).
  *
  * The `hearth-cross-quotes` compiler plugin turns it (before the typer) into
  *
  * {{{
  * inline def derived[A](using inline config: ShowConfig): Show[A] = ${ Shows.derived$crossMacro[A]('config) }
  * def derived$crossMacro[A](config: Expr[ShowConfig])(using Type[A], Quotes): Expr[Show[A]] =
  *   new ShowMacros.Bundle(quotes).deriveShow[A](config)
  * }}}
  *
  * `transparent inline` with `.whitebox`; `implicit` becomes `using`; every parameter is `inline`, so the macro sees
  * the arguments as written, as on Scala 2; the implementation is private in an object holder, and in the companion
  * object of a class or trait holder; a method of an implicit class becomes an extension method next to the class.
  *
  * On Scala 2 it is a macro annotation, which turns the def into a `macro` def bound to the bundle.
  *
  * @see
  *   [[https://scala-hearth.readthedocs.io/en/latest/cross-quotes/#generated-entry-points]]
  *
  * @since 0.4.8
  */
final class CrossMacro extends StaticAnnotation
