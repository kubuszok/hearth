package hearth

import scala.annotation.{implicitNotFound, StaticAnnotation}

/** Generates the implementation of a user-defined type constructor (see `Type.Ctor`) from its signature.
  *
  * {{{
  * @GenerateCtor
  * trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
  *   def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]]
  *   def unapply[X](X: Type[X]): Option[(Type.Ctor1[AnyK1], ??)]
  * }
  * }}}
  *
  * gets the bodies of `apply` and `unapply` and a companion with `of` and `fromUntyped` - exactly the code that can be
  * written by hand with `Type.Ctor.applyArguments`, `Type.Ctor.unapplyArguments` and `Type.Ctor.Of`, which stays fully
  * supported: the annotation only saves the boilerplate.
  *
  * On Scala 3 the annotation is handled by the `hearth-cross-quotes` compiler plugin (in both its typed and untyped
  * modes). On Scala 2 it is a macro annotation, which needs the `-Ymacro-annotations` compiler option in the module
  * that declares annotated constructors.
  *
  * @see
  *   [[https://scala-hearth.readthedocs.io/en/latest/cross-quotes/#user-defined-type-constructors]]
  *
  * @since 0.4.8
  */
final class GenerateCtor(using GenerateCtor.ExpandedByThePlugin) extends StaticAnnotation

/** @since 0.4.8 */
object GenerateCtor {

  /** Never available: the plugin removes the annotation before it is type-checked, so this is how a compilation without
    * the plugin reports it (`@compileTimeOnly` is not checked on annotations).
    *
    * @since 0.4.8
    */
  @implicitNotFound("@GenerateCtor needs the hearth-cross-quotes compiler plugin on Scala 3")
  sealed trait ExpandedByThePlugin
}
