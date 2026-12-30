package hearth
package typed

import scala.quoted.*

/** Implementation detail of `Expr.summonImplicitWith` on Scala 3 - not meant to be used directly.
  *
  * A macro cannot add givens to the context of an implicit search, so for the given number `I` of type `F[B]` the
  * search is done with `B` replaced by `B & GivenPlaceholder[F, I]`: a candidate needing `F[B]` then finds the
  * placeholder `F[B & GivenPlaceholder[F, I]]` in the companion of the marker, which is a part of the implicit scope of
  * the marked type. It only appears in that search, never in the generated code.
  *
  * @since 0.4.6
  */
sealed trait GivenPlaceholder[F[_], I <: Int]
object GivenPlaceholder {

  // `F[X & GivenPlaceholder[F, I]]` rather than any `T`: an unconstrained given would be found for every type (and the
  // compiler would suggest importing it in unrelated "no given instance" errors). `Invariant[X]` makes `X` invariant in
  // the result type: with a covariant `F` it would be inferred as `Nothing` (`F[Nothing]` conforms to the needed
  // `F[B & GivenPlaceholder[F, I]]`), which loses the marker.
  inline given provided[F[_], X, I <: Int]: (F[X & GivenPlaceholder[F, I]] & Invariant[X]) =
    GivenPlaceholderMacros.provide[F[X & GivenPlaceholder[F, I]], F[X & GivenPlaceholder[F, I]] & Invariant[X]]

  sealed trait Invariant[X]
}

/** Implementation detail of `Expr.summonImplicitWith` on Scala 3 - not meant to be used directly.
  *
  * @since 0.4.6
  */
object GivenPlaceholderMacros {

  // Not in the companion of the marker: there a given matching anything would be found for the `Type[T]` of the macro.
  inline def provide[T, Result]: Result = ${ placeholder[T, Result] }

  /** `null` as `Result` when `T` is `F[B & GivenPlaceholder[F, I]]` (`B` without markers), and a candidate that does
    * not apply for any other type: the companion of the marker is in the implicit scope of every type mentioning the
    * marker, including the searched type itself, and with a covariant `F` the placeholder would conform to it.
    */
  def placeholder[T: Type, Result: Type](using q: Quotes): Expr[Result] = {
    import q.reflect.*
    val marker = TypeRepr.typeConstructorOf(classOf[GivenPlaceholder[?, ?]]).typeSymbol
    def components(tpe: TypeRepr): List[TypeRepr] = tpe.dealias match {
      case AndType(left, right) => components(left) ++ components(right)
      case other                => List(other)
    }
    def isTypeLambda(tpe: TypeRepr): Boolean = tpe.dealias match {
      case _: TypeLambda => true
      case _             => false
    }
    // `F` inferred as a type lambda (`[A] =>> Exported[Encoder[A]]`, or a function type through covariance) is not the
    // type constructor of the given - unless it only eta-expands it (`[A] =>> Decoder[A]`, inferred for a covariant
    // type class).
    def isTypeConstructor(f: TypeRepr, typeConstructor: TypeRepr): Boolean = f.dealias match {
      case lambda: TypeLambda =>
        lambda.resType match {
          case AppliedType(body, List(parameter: ParamRef)) =>
            lambda.paramNames.sizeIs == 1 && parameter.binder == lambda && !isTypeLambda(body) &&
            body.typeSymbol == typeConstructor.typeSymbol
          case _ => false
        }
      case other => other.typeSymbol == typeConstructor.typeSymbol
    }
    def isMarkerFor(tpe: TypeRepr, typeConstructor: TypeRepr): Boolean = tpe match {
      case AppliedType(markerConstructor, List(f, _)) =>
        markerConstructor.typeSymbol == marker && typeConstructor.typeSymbol.isClassDef &&
        isTypeConstructor(f, typeConstructor)
      case _ => false
    }
    // `F[X & GivenPlaceholder[F, I]]` with `F` inferred as a type lambda is not reduced by itself.
    def reduced(tpe: TypeRepr): TypeRepr = tpe.dealias match {
      case AppliedType(typeConstructor, arguments) if isTypeLambda(typeConstructor) =>
        reduced(typeConstructor.appliedTo(arguments))
      case other => other
    }
    def mentionsMarker(tpe: TypeRepr): Boolean = tpe.dealias match {
      case AppliedType(typeConstructor, arguments) =>
        typeConstructor.typeSymbol == marker || arguments.exists(mentionsMarker)
      case AndType(left, right) => mentionsMarker(left) || mentionsMarker(right)
      case OrType(left, right)  => mentionsMarker(left) || mentionsMarker(right)
      case _                    => false
    }
    def isMarker(tpe: TypeRepr): Boolean = tpe match {
      case AppliedType(markerConstructor, _) => markerConstructor.typeSymbol == marker
      case _                                 => false
    }
    // A marker inside the rest of the type means the placeholder would stand for an instance of a type built from the
    // marked one (`F[Page[B & Marker] & Marker]`), which the search has to find through the user's candidates instead.
    reduced(TypeRepr.of[T]) match {
      case AppliedType(typeConstructor, List(argument))
          if components(argument).exists(isMarkerFor(_, typeConstructor)) &&
            components(argument).filterNot(isMarker).forall(!mentionsMarker(_)) =>
        '{ null.asInstanceOf[Result] }
      case _ => report.errorAndAbort(s"${TypeRepr.of[T].show} is not a placeholder of Expr.summonImplicitWith")
    }
  }
}
