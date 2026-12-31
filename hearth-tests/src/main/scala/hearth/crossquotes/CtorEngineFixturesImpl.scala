package hearth
package crossquotes

import hearth.data.Data
import hearth.examples.kinds.*

/** Type constructors built on the shared `CtorEngine`: behaviours that every kind of constructor gets from it, and
  * `Type.of`/`Expr.quote` of the types it builds.
  */
@CrossMacroBundle
trait CtorEngineFixturesImpl { this: MacroCommons =>

  private def printedOrNone(result: Option[String]): Data = Data(result.getOrElse("<none>"))

  def testWildcardTypeOfInGenericMethod[A: Type]: Expr[Data] = {
    val trailing = Type.of[Arity2[A, ?]]
    val leading = Type.of[Arity2[?, A]]
    Expr(
      Data.map(
        "trailing wildcard accepts any argument" -> Data(Type.of[Arity2[A, Int]] <:< trailing),
        "trailing wildcard is not Any" -> Data(!(trailing =:= Type.of[Arity2[A, Any]])),
        "trailing wildcard as in a method without type parameters" -> Data(trailing =:= monomorphicTrailingWildcard),
        "leading wildcard accepts any argument" -> Data(Type.of[Arity2[Boolean, A]] <:< leading),
        "leading wildcard is not Any" -> Data(!(leading =:= Type.of[Arity2[Any, A]]))
      )
    )
  }

  private def monomorphicTrailingWildcard: Type[Arity2[String, ?]] = Type.of[Arity2[String, ?]]

  // `Either` is covariant, so Scala 3 sees `Either[A, ?]` as `Either[A, Any]` - comparing with a type created without
  // type parameters checks the same on both.
  private def monomorphicEither: Type[Either[String, ?]] = Type.of[Either[String, ?]]
  private def monomorphicNested: Type[Option[Either[String, ?]]] = Type.of[Option[Either[String, ?]]]

  /** Call with `A = String`. */
  def testWildcardTypeOfAliasesAndBoundsInGenericMethod[A: Type]: Expr[Data] = {
    val scalaEither = Type.of[Either[A, ?]]
    val ownAlias = Type.of[Alias.Renamed2[A, ?]]
    val upperBounded = Type.of[Arity2[A, ? <: A]]
    val lowerBounded = Type.of[Arity2[A, ? >: A]]
    val nested = Type.of[Option[Either[A, ?]]]
    val intersection = Type.of[IntersectionTypes.Arity1AndArity2[A]]
    Expr(
      Data.map(
        "scala.Either alias: wildcard accepts any argument" -> Data(Type.of[Either[A, Int]] <:< scalaEither),
        "scala.Either alias: as in a method without type parameters" -> Data(scalaEither =:= monomorphicEither),
        "own alias: wildcard accepts any argument" -> Data(Type.of[Arity2[A, Int]] <:< ownAlias),
        "own alias: wildcard is not Any" -> Data(!(ownAlias =:= Type.of[Arity2[A, Any]])),
        "upper bound: accepts the bound" -> Data(Type.of[Arity2[A, A]] <:< upperBounded),
        "upper bound: rejects a supertype of the bound" -> Data(!(Type.of[Arity2[A, Any]] <:< upperBounded)),
        "lower bound: accepts a supertype of the bound" -> Data(Type.of[Arity2[A, Any]] <:< lowerBounded),
        "lower bound: rejects Nothing" -> Data(!(Type.of[Arity2[A, Nothing]] <:< lowerBounded)),
        "nested: wildcard accepts any argument" -> Data(Type.of[Option[Either[A, Long]]] <:< nested),
        "nested: as in a method without type parameters" -> Data(nested =:= monomorphicNested),
        "intersection: subtype of both parts" ->
          Data(intersection <:< Type.of[Arity1[A]] && intersection <:< Type.of[Arity2[A, Int]]),
        "intersection: not Nothing" -> Data(!(intersection <:< Type.of[Nothing]))
      )
    )
  }

  def testAnyKLabelInLambda[A: Type]: Expr[Data] = {
    val inMatch = Type.decompose2[A] match {
      case Some((ctor, _)) =>
        implicit val F: Type.Ctor2[AnyK2] = ctor
        Type.of[HigherKinded2[AnyK2]].plainPrint
      case None => "<not applied to 2 types>"
    }
    val inLambda = Type
      .decompose2[A]
      .map { case (ctor, _) =>
        implicit val F: Type.Ctor2[AnyK2] = ctor
        Type.of[HigherKinded2[AnyK2]].plainPrint
      }
      .getOrElse("<not applied to 2 types>")
    Expr(Data.map("in a match" -> Data(inMatch), "in a lambda" -> Data(inLambda)))
  }

  def testCtorK1OfAliasFixingAParameter: Expr[Data] = {
    val ctor = Type.CtorK1.of[Alias.HigherKindedFixedExtra]
    val viaUntyped = Type.CtorK1.fromUntyped[Alias.HigherKindedFixedExtra](ctor.asUntyped)
    def unapplied(ctorK1: Type.CtorK1[Alias.HigherKindedFixedExtra], tpe: ??): Data =
      printedOrNone(ctorK1.unapply(tpe.Underlying).map(UntypedType.plainPrint))
    val matching = Type.of[HigherKindedWithExtra[List, String]].as_??
    val otherExtra = Type.of[HigherKindedWithExtra[List, Int]].as_??
    Expr(
      Data.map(
        "apply" -> Data(ctor.apply[Option](using Type.Ctor1.of[Option]).plainPrint),
        "of: unapply of the fixed argument" -> unapplied(ctor, matching),
        "of: unapply of another argument" -> unapplied(ctor, otherExtra),
        "fromUntyped: unapply of the fixed argument" -> unapplied(viaUntyped, matching),
        "fromUntyped: unapply of another argument" -> unapplied(viaUntyped, otherExtra)
      )
    )
  }

  def testCtor2FromUntypedOfSwappedAlias: Expr[Data] = {
    implicit val IntType: Type[Int] = Type.of[Int]
    implicit val StringType: Type[String] = Type.of[String]
    val ctor = Type.Ctor2.fromUntyped[Alias.Swapped2](Type.Ctor2.of[Alias.Swapped2].asUntyped)
    Expr(
      Data.map(
        "apply" -> Data(ctor.apply[Int, String].plainPrint),
        "unapply" -> printedOrNone(ctor.unapply(Type.of[Arity2[Boolean, Long]]).map { case (a, b) =>
          s"${a.plainPrint}, ${b.plainPrint}"
        })
      )
    )
  }

  def testTypeConstructorArity: Expr[Data] = {
    implicit val IntType: Type[Int] = Type.of[Int]
    def arity(untyped: UntypedType): Data = Data(CrossQuotes.typeConstructorArity(untyped))
    Expr(
      Data.map(
        "class" -> arity(Type.Ctor2.of[Arity2].asUntyped),
        "alias" -> arity(Type.Ctor2.of[Alias.Swapped2].asUntyped),
        "alias fixing a parameter" -> arity(Type.CtorK1.of[Alias.HigherKindedFixedExtra].asUntyped),
        "higher-kinded class" -> arity(Type.CtorK1.of[HigherKinded1].asUntyped),
        "proper type" -> arity(UntypedType.fromTyped[Int])
      )
    )
  }

  def testDecomposedCtorInQuote[A: Type]: Expr[Data] = Type.decompose1[A] match {
    case Some((gCtor, arg)) =>
      import arg.Underlying as Arg
      implicit val G: Type.Ctor1[AnyK1] = gCtor
      implicit val tcOfG: Type[MyTC[AnyK1]] = Type.CtorK1.of[MyTC].apply(using G)
      Expr.summonImplicit[MyTC[AnyK1]].toOption match {
        case Some(instance) =>
          val viaTypeParameter = describeInQuote[AnyK1, Arg]
          val typeOf = Expr(Type.of[Option[AnyK1[Arg]]].plainPrint)
          Expr.quote {
            val values: List[AnyK1[Arg]] = Nil
            Data.map(
              "type class" -> Data(Expr.splice(instance).name),
              "via a type parameter" -> Data(Expr.splice(viaTypeParameter)),
              "Type.of" -> Data(Expr.splice(typeOf)),
              "in the quote" -> Data(values.size)
            )
          }
        case None => Expr(Data(s"<no MyTC for ${Type[A].plainPrint}>"))
      }
    case None => Expr(Data(s"<${Type[A].plainPrint} is not applied to 1 argument>"))
  }

  private def describeInQuote[F[_], X](implicit F: Type.Ctor1[F], X: Type[X]): Expr[String] = {
    val printed = Expr(Type.of[F[X]].plainPrint)
    Expr.quote {
      val values: List[F[X]] = Nil
      Expr.splice(printed) + " " + values.size.toString
    }
  }
}
