package hearth

import scala.annotation.{compileTimeOnly, StaticAnnotation}
import scala.language.experimental.macros

/** Makes a trait with shared macro logic usable by [[CrossMacro]] entry points: generates its macro bundle class.
  *
  * {{{
  * // one shared source file, compiled by Scala 2.13 and Scala 3
  * @CrossMacroBundle
  * trait ShowMacros { this: MacroCommons =>
  *   def deriveShow[A: Type](config: Expr[ShowConfig]): Expr[Show[A]] = ...
  * }
  *
  * object Shows {
  *   @CrossMacro
  *   def derived[A](implicit config: ShowConfig): Show[A] = CrossMacroBundle[ShowMacros](_.deriveShow[A](config))
  * }
  * }}}
  *
  * On Scala 2 it is a macro annotation, which puts into the trait's companion object (created if missing):
  *
  * {{{
  * object ShowMacros {
  *   class Bundle(val c: blackbox.Context) extends MacroCommonsScala2 with ShowMacros {
  *     def deriveShow$crossMacro[A](config: c.Tree)(implicit A$crossMacroTag: c.WeakTypeTag[A]): c.Tree = ...
  *   }
  *   final class WhiteboxBundle(override val c: whitebox.Context) extends Bundle(c)
  * }
  * }}}
  *
  * with a forwarder (the method a Scala 2 macro is bound to) for each public method of the trait (declared or inherited
  * from its parents) that returns `Expr[...]` and takes only `Expr[...]` parameters (the last one may be
  * `VarArgs[...]`) and implicit `Type[A]`, `Type.Ctor1[F]`, ..., `Type.CtorK1[F]` for its own type parameters. They are
  * recognized by how they are written, because the annotation runs before the typer: write them without aliases or
  * prefixes. A method that cannot have a forwarder (e.g. an overloaded one, as Scala 2 binds a macro to a method by
  * name) is reported by the entry points that call it, with the reason. The traits of the self-type other than
  * `MacroCommons` and `StdExtensions` are mixed into the bundle class as well, and a `private[pkg]` trait keeps the
  * generated classes `private[pkg]`.
  *
  * On Scala 3 the `hearth-cross-quotes` compiler plugin puts `final class Bundle(q: Quotes) extends
  * MacroCommonsScala3(using q), ShowMacros` into the companion.
  *
  * Generating bundles and entry points is optional: hand-written bundles and adapters keep working and can be mixed
  * with generated ones.
  *
  * Scala 2 needs `-Ymacro-annotations` in the module that defines the trait (not in the modules that use its macros).
  *
  * @see
  *   [[https://scala-hearth.readthedocs.io/en/latest/cross-quotes/#generated-entry-points]]
  *
  * @since 0.4.8
  */
@compileTimeOnly(
  "@CrossMacroBundle needs the -Ymacro-annotations compiler option on Scala 2 (in the module that defines it)"
)
final class CrossMacroBundle extends StaticAnnotation {

  def macroTransform(annottees: Any*): Any = macro cq.CrossMacroMacros.bundle
}

/** The body of a [[CrossMacro]] entry point: `CrossMacroBundle[ShowMacros](_.deriveShow[A](config))`.
  *
  * @since 0.4.8
  */
object CrossMacroBundle {

  /** Starts the body of a [[CrossMacro]] entry point, which calls a method of the `@CrossMacroBundle` trait `Bundle`.
    *
    * @since 0.4.8
    */
  def apply[Bundle]: Of[Bundle] = new Of[Bundle]

  /** The body of a [[CrossMacro]] entry point, with its options as steps: `CrossMacroBundle[B].whitebox(_.method)`.
    *
    * Options are steps of the body rather than arguments of the annotations, so that they are type-checked and
    * completed by IDEs that do not expand the annotations.
    *
    * @since 0.4.8
    */
  final class Of[Bundle] private[CrossMacroBundle] {

    /** Makes the entry point a whitebox macro: bound to the bundle's `WhiteboxBundle` (taking a `whitebox.Context`) on
      * Scala 2, a `transparent inline def` on Scala 3.
      *
      * @since 0.4.8
      */
    def whitebox: Of[Bundle] = this

    /** Selects the bundle's method that implements the entry point, and passes it the entry point's parameters: all of
      * them, in order, in the same parameter lists (preceded by the receiver in an implicit class).
      *
      * The selection is typed through [[Selection]], which shows the bundle's methods taking the entry point's values
      * instead of their `Expr`s, so it is type-checked (and completed) by IDEs that do not expand the annotations as
      * well.
      *
      * @since 0.4.8
      */
    @compileTimeOnly("CrossMacroBundle[Bundle](...) can only be the body of a def annotated with @CrossMacro")
    def apply[Result](select: (Bundle with MacroCommons with Selection) => Result): Result =
      sys.error("CrossMacroBundle[Bundle](...) should have been replaced by @CrossMacro")
  }

  /** How the body of an entry point sees the bundle: its `Expr[A]` is `A`, its `VarArgs[A]` is `Seq[A]`, so that its
    * methods take the entry point's parameters as they are.
    *
    * Every implicit parameter of a bundle method (`Type[A]`, `Type.Ctor1[F]`, ...) is found when it is seen this way,
    * so an implicit parameter that an entry point cannot provide is reported by `@CrossMacro`, not by IDEs.
    *
    * @since 0.4.8
    */
  trait Selection {
    type Expr[A] = A
    type VarArgs[A] = Seq[A]
    type Type[A] = Selection.AnyType
  }

  /** @since 0.4.8 */
  object Selection {

    /** What a `Type[A]` is, when the bundle is seen through [[Selection]]. */
    sealed trait AnyType
    object AnyType {
      implicit val anyType: AnyType = null
    }

    /** Any other implicit parameter of a bundle method, when the bundle is seen through [[Selection]]. */
    // Bounded by Null, because a Nothing argument makes Scala 2 report the rest of the body as dead code.
    implicit def anyEvidence[A >: Null]: A = null
  }
}
