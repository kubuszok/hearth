package hearth
package crossquotes

import hearth.data.Data
import hearth.examples.kinds.*

/** Type constructors built on the shared `CtorEngine`: behaviours that every kind of constructor gets from it, and
  * `Type.of`/`Expr.quote` of the types it builds.
  */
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
