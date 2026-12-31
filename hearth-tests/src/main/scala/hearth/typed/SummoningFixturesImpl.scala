package hearth
package typed

import hearth.data.Data

/** Fixtures for [[Exprs.ExprModule.summonImplicit]]'s failure reasons, [[Exprs.ExprModule.summonImplicitWith]] and
  * [[Exprs.ExprModule.summoning]].
  */
@CrossMacroBundle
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

  private def literal[A: ExprCodec](expr: Expr[A], name: String): A =
    Expr.unapply(expr).getOrElse(Environment.reportErrorAndAbort(s"$name must be a literal"))

  private def methodsNamed[Companion: Type](name: Expr[String]): List[UntypedMethod] = {
    val methodName = literal(name, "excludedName")
    Type[Companion].asUntyped.methods.filter(_.name == methodName)
  }

  def testSummoning[A: Type]: Expr[Data] = {
    val builder = Expr.summoning[A]
    Expr(
      Data.map(
        "resolve.isDefined" -> Data(builder.resolve.isDefined),
        "resolve.reason.isDefined" -> Data(builder.resolve.reason.isDefined),
        "resolveAsOption.isDefined" -> Data(builder.resolveAsOption.isDefined),
        "resolveAsEither.isRight" -> Data(builder.resolveAsEither.isRight)
      )
    )
  }

  /** The instance of `A` found by [[Expr.summoning]], used in the generated code. */
  def summoningResolved[A: Type]: Expr[A] =
    Expr.summoning[A].resolveAsEither.fold(Environment.reportErrorAndAbort(_), identity)

  def testSummoningIgnoring[A: Type, Companion: Type](excludedName: Expr[String], hiding: Expr[Boolean]): Expr[Data] = {
    val result = Expr
      .summoning[A]
      .ignoring(methodsNamed[Companion](excludedName)*)
      .hidingIgnoredInNestedSearches(literal(hiding, "hiding"))
      .resolveAsOption
    Expr(Data.map("found" -> Data(result.isDefined)))
  }

  def testSummoningUsing[A: Type, Companion: Type](excludedName: Expr[String], hiding: Expr[Boolean]): Expr[Data] = {
    val config = Expr.SummoningConfig.default
      .withIgnored(methodsNamed[Companion](excludedName)*)
      .withHidingIgnoredInNestedSearches(literal(hiding, "hiding"))
    val builder = Expr.summoning[A].using(config)
    Expr(
      Data.map(
        "found" -> Data(builder.resolve.isDefined),
        "builder.config == config" -> Data(builder.config == config)
      )
    )
  }

  def testSummoningConfigReused[A: Type, B: Type, Companion: Type](excludedName: Expr[String]): Expr[Data] = {
    val config = Expr.SummoningConfig.default.withIgnored(methodsNamed[Companion](excludedName)*)
    Expr(
      Data.map(
        "A" -> Data(Expr.summoning[A].using(config).resolveAsOption.isDefined),
        "B" -> Data(Expr.summoning[B].using(config).resolveAsOption.isDefined)
      )
    )
  }

  def testSummoningWithGivens[A: Type, G1: Type, Companion: Type](
      excludedName: Expr[String],
      hiding: Expr[Boolean]
  ): Expr[Data] =
    describe(
      Expr
        .summoning[A]
        .ignoring(methodsNamed[Companion](excludedName)*)
        .hidingIgnoredInNestedSearches(literal(hiding, "hiding"))
        .withGivens(Type[G1].as_??)
        .resolve
    )

  def testSummoningWithGivensTerminals[A: Type, G1: Type, G2: Type]: Expr[Data] = {
    val builder = Expr.summoning[A].withGivens(Type[G1].as_??).withGivens(Type[G2].as_??)
    Expr(
      Data.map(
        "givens" -> Data.list(builder.givens.map(offered => Data(offered.plainPrint))*),
        "resolveAsOption.usedGivens" -> builder.resolveAsOption.fold(Data("<none>"))(found =>
          Data.list(found.usedGivenTypes.map(tpe => Data(tpe.plainPrint))*)
        ),
        "resolveAsEither.isRight" -> Data(builder.resolveAsEither.isRight)
      )
    )
  }

  /** The instance of `A` found by [[Expr.summoning]] with a given `G`, built with `value` as that given. */
  def summoningWithGiven[A: Type, G: Type, Companion: Type](
      excludedName: Expr[String],
      hiding: Expr[Boolean]
  )(value: Expr[G]): Expr[A] =
    Expr
      .summoning[A]
      .ignoring(methodsNamed[Companion](excludedName)*)
      .hidingIgnoredInNestedSearches(literal(hiding, "hiding"))
      .withGivens(Type[G].as_??)
      .resolveAsEither match {
      case Right(found)  => found.build(found.usedGivens.map(_ => value.as_??))
      case Left(message) => Environment.reportErrorAndAbort(s"Not found: $message")
    }

  /** How the steps of [[Expr.summoning]] and the `withX` methods of [[Expr.SummoningConfig]] combine settings. */
  def testSummoningConfig[Companion: Type](firstName: Expr[String], secondName: Expr[String]): Expr[Data] = {
    implicit val IntType: Type[Int] = Type.of[Int]
    val first = methodsNamed[Companion](firstName)
    val second = methodsNamed[Companion](secondName)
    val default = Expr.SummoningConfig.default
    val notHiding = default.withIgnored(first*).withHidingIgnoredInNestedSearches(false)
    val notHidingAgain = default.withIgnored(first*).withHidingIgnoredInNestedSearches(false)
    Expr(
      Data.map(
        "default" -> Data(default.toString),
        "withIgnored replaces" -> Data(default.withIgnored(first*).withIgnored(second*).toString),
        "withHidingIgnoredInNestedSearches" -> Data(notHiding.toString),
        "equal settings are equal" -> Data(notHiding == notHidingAgain),
        "equal settings have equal hash codes" -> Data(notHiding.## == notHidingAgain.##),
        "different settings are not equal" -> Data(notHiding == default.withIgnored(first*)),
        "ignoring adds" -> Data(Expr.summoning[Int].ignoring(first*).ignoring(second*).config.toString),
        "using adds the ignored and replaces the rest" -> Data(
          Expr
            .summoning[Int]
            .ignoring(first*)
            .using(default.withIgnored(second*).withHidingIgnoredInNestedSearches(false))
            .config
            .toString
        ),
        "a later step refines the config" -> Data(
          Expr.summoning[Int].using(notHiding).hidingIgnoredInNestedSearches(true).ignoring(second*).config.toString
        ),
        "withGivens keeps the config" -> Data(
          Expr.summoning[Int].using(notHiding).withGivens(Type.of[String].as_??).config == notHiding
        ),
        "steps after withGivens" -> Data(
          Expr
            .summoning[Int]
            .withGivens(Type.of[String].as_??)
            .ignoring(first*)
            .using(default.withIgnored(second*))
            .hidingIgnoredInNestedSearches(false)
            .config
            .toString
        )
      )
    )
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
      excludedName: Expr[String]
  )(value: Expr[G]): Expr[A] = {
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
