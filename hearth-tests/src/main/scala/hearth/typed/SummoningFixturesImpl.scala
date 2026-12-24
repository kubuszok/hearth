package hearth
package typed

import hearth.data.Data

/** Fixtures for [[Exprs.ExprModule.summonImplicit]]'s failure reasons and [[Exprs.ExprModule.summonImplicitWith]]. */
trait SummoningFixturesImpl { this: MacroCommons =>

  def testSummoningReason[A: Type]: Expr[Data] = {
    val result = Expr.summonImplicit[A]
    Expr(
      Data.map(
        "found" -> Data(result.isDefined),
        "hasReason" -> Data(result.reason.isDefined),
        "isCandidateMacroFailure" -> Data(result.isCandidateMacroFailure)
      )
    )
  }

  def testSummoningReasonText[A: Type]: Expr[String] =
    Expr(Expr.summonImplicit[A].reason.getOrElse("<none>"))

  def testCandidateMacroFailure[A: Type]: Expr[String] =
    Expr(Expr.summonImplicit[A].candidateMacroFailure.getOrElse("<none>"))

  /** How the explanation `reason` of a search whose candidate's macro threw is shortened. */
  def testCandidateMacroFailureOf(reason: Expr[String]): Expr[String] =
    Expr(SummoningResult.withoutStackTrace(Expr.unapply(reason).getOrElse(Environment.reportErrorAndAbort("literal"))))

  def testSummonImplicitWith1[A: Type, G1: Type]: Expr[Data] =
    describe(Expr.summonImplicitWith[A](List(Type[G1].as_??)))

  def testSummonImplicitWith2[A: Type, G1: Type, G2: Type]: Expr[Data] =
    describe(Expr.summonImplicitWith[A](List(Type[G1].as_??, Type[G2].as_??)))

  def testSummonImplicitWithExcluded[A: Type, G1: Type, Companion: Type](excludedName: Expr[String]): Expr[Data] = {
    val name = Expr.unapply(excludedName).getOrElse(Environment.reportErrorAndAbort("excludedName must be a literal"))
    val excluded = Type[Companion].asUntyped.methods.filter(_.name == name)
    describe(Expr.summonImplicitWith[A](List(Type[G1].as_??), excluded*))
  }

  def testSummonImplicitIgnoring[A: Type, Companion: Type](excludedName: Expr[String]): Expr[Data] = {
    val name = Expr.unapply(excludedName).getOrElse(Environment.reportErrorAndAbort("excludedName must be a literal"))
    val excluded = Type[Companion].asUntyped.methods.filter(_.name == name)
    val result = Expr.summonImplicitIgnoring[A](excluded*)
    Expr(Data.map("found" -> Data(result.isDefined)))
  }

  def testSummonImplicitIgnoringOnlyCandidates[A: Type, Companion: Type](excludedName: Expr[String]): Expr[Data] = {
    val name = Expr.unapply(excludedName).getOrElse(Environment.reportErrorAndAbort("excludedName must be a literal"))
    val excluded = Type[Companion].asUntyped.methods.filter(_.name == name)
    val result = Expr.summonImplicitIgnoringOnlyCandidates[A](excluded*)
    Expr(Data.map("found" -> Data(result.isDefined)))
  }

  /** An auto-derivation that looks for a user's `Describe[Page[A]]` while excluding itself - with itself imported, a
    * nested search finding it would expand it again for the same `A`, without end.
    */
  def deriveDescribe[A: Type]: Expr[hearth.examples.summoning.Describe[A]] = {
    implicit val pageDescribe: Type[hearth.examples.summoning.Describe[hearth.examples.summoning.Page[A]]] =
      Type.of[hearth.examples.summoning.Describe[hearth.examples.summoning.Page[A]]]
    val excluded = Type.of[DescribeAuto.type].asUntyped.methods.filter(_.name == "derived")
    if (
      Expr
        .summonImplicitIgnoring[hearth.examples.summoning.Describe[hearth.examples.summoning.Page[A]]](excluded*)
        .isDefined
    )
      Expr.quote(hearth.examples.summoning.Describe.const[A]("derived, and a user's instance for a page was found"))
    else Expr.quote(hearth.examples.summoning.Describe.const[A]("derived"))
  }

  def deriveDescribeConstant[A: Type]: Expr[hearth.examples.summoning.Describe[A]] =
    Expr.quote(hearth.examples.summoning.Describe.const[A]("auto"))

  /** The instance of `A` found with a given `G`, built with `value` as that given. */
  def summonWithGiven[A: Type, G: Type](value: Expr[G]): Expr[A] =
    Expr.summonImplicitWith[A](List(Type[G].as_??)) match {
      case Right(found)  => found.build(found.usedGivens.map(_ => value.as_??))
      case Left(failure) =>
        Environment.reportErrorAndAbort(s"Not found: ${failure.reason.getOrElse("<no reason>")}")
    }

  /** As [[summonWithGiven]], with the implicits named `excludedName` of `Companion` excluded from the search. */
  def summonWithGivenExcluding[A: Type, G: Type, Companion: Type](
      excludedName: Expr[String],
      value: Expr[G]
  ): Expr[A] = {
    val name = Expr.unapply(excludedName).getOrElse(Environment.reportErrorAndAbort("excludedName must be a literal"))
    val excluded = Type[Companion].asUntyped.methods.filter(_.name == name)
    Expr.summonImplicitWith[A](List(Type[G].as_??), excluded*) match {
      case Right(found)  => found.build(found.usedGivens.map(_ => value.as_??))
      case Left(failure) =>
        Environment.reportErrorAndAbort(s"Not found: ${failure.reason.getOrElse("<no reason>")}")
    }
  }

  private def describe[A](result: Either[SummoningResult[A], ImplicitWithGivens[A]]): Expr[Data] = result match {
    case Right(found) =>
      Expr(
        Data.map(
          "found" -> Data(true),
          "usedGivens" -> Data.list(found.usedGivenTypes.map(tpe => Data(tpe.plainPrint))*)
        )
      )
    case Left(failure) =>
      Expr(
        Data.map(
          "found" -> Data(false),
          "hasReason" -> Data(failure.reason.isDefined),
          "isCandidateMacroFailure" -> Data(failure.isCandidateMacroFailure)
        )
      )
  }
}
