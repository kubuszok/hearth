package hearth

import scala.annotation.{compileTimeOnly, StaticAnnotation}
import scala.language.experimental.macros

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
  * On Scala 2 it is a macro annotation, which turns the def into
  *
  * {{{
  * def derived[A](implicit config: ShowConfig): Show[A] = macro ShowMacros.Bundle.deriveShow$crossMacro[A]
  * }}}
  *
  * and adds a private member type-checking the body (so a wrong method, argument or result is reported where it is
  * written). On Scala 3 the `hearth-cross-quotes` compiler plugin turns it into
  *
  * {{{
  * inline def derived[A](using inline config: ShowConfig): Show[A] = ${ Shows.derived$crossMacro[A]('config) }
  * }}}
  *
  * (`transparent inline` with `.whitebox`, `implicit` becomes `using`, every parameter is `inline`, so the macro sees
  * the arguments as written, as on Scala 2), with the implementation in the holder object (in the companion object of a
  * class or trait holder).
  *
  * Entry points can be defined in objects, classes, traits (e.g. mixed into companion objects for implicit scope) and
  * implicit classes, in the module of the bundle trait or in another one.
  *
  * Scala 2 needs `-Ymacro-annotations` in the module that defines the entry points (not in the modules that use them).
  *
  * @see
  *   [[https://scala-hearth.readthedocs.io/en/latest/cross-quotes/#generated-entry-points]]
  *
  * @since 0.4.8
  */
@compileTimeOnly("@CrossMacro needs the -Ymacro-annotations compiler option on Scala 2 (in the module that defines it)")
final class CrossMacro extends StaticAnnotation {

  def macroTransform(annottees: Any*): Any = macro cq.CrossMacroMacros.entryPoint
}
