package hearth
package typed

import hearth.data.Data

@CrossMacroBundle
trait ExprCodecFixturesImpl { this: MacroCommons =>

  // Cross-quotes Type.of cannot be assigned directly to a local implicit val (on Scala 2 the expansion would reference
  // the implicit being defined), so the types are kept in private vals and made implicit locally.
  private val intTypeEC: Type[Int] = Type.of[Int]
  private val stringTypeEC: Type[String] = Type.of[String]
  private val booleanTypeEC: Type[Boolean] = Type.of[Boolean]
  private val doubleTypeEC: Type[Double] = Type.of[Double]
  private val anyTypeEC: Type[Any] = Type.of[Any]
  private val serverConfigTypeEC: Type[hearth.examples.expr_codecs.ServerConfig] =
    Type.of[hearth.examples.expr_codecs.ServerConfig]
  private val appConfigTypeEC: Type[hearth.examples.expr_codecs.AppConfig] =
    Type.of[hearth.examples.expr_codecs.AppConfig]
  private val shapeTypeEC: Type[hearth.examples.expr_codecs.Shape] =
    Type.of[hearth.examples.expr_codecs.Shape]
  private val sentinelTypeEC: Type[hearth.examples.expr_codecs.Sentinel.type] =
    Type.of[hearth.examples.expr_codecs.Sentinel.type]
  private val notQuotableTypeEC: Type[hearth.examples.expr_codecs.NotQuotable] =
    Type.of[hearth.examples.expr_codecs.NotQuotable]
  private val holderOfNotQuotableTypeEC: Type[hearth.examples.expr_codecs.HolderOfNotQuotable] =
    Type.of[hearth.examples.expr_codecs.HolderOfNotQuotable]
  private val twoHostsTypeEC: Type[hearth.examples.expr_codecs.TwoHosts] =
    Type.of[hearth.examples.expr_codecs.TwoHosts]
  private val seqIntTypeEC: Type[Seq[Int]] = Type.of[Seq[Int]]
  private val listIntTypeEC: Type[List[Int]] = Type.of[List[Int]]
  private val optionIntTypeEC: Type[Option[Int]] = Type.of[Option[Int]]
  private val mapStringIntTypeEC: Type[Map[String, Int]] = Type.of[Map[String, Int]]

  private def renderSemiQuote[A: Type](result: Either[String, Expr[A]]): Data =
    result.fold(error => Data(s"<failed: ${removeAnsiColors(error)}>"), expr => Data(expr.plainPrint))

  def testSemiQuotePrimitives: Expr[Data] = {
    implicit val intType: Type[Int] = intTypeEC
    implicit val stringType: Type[String] = stringTypeEC
    implicit val booleanType: Type[Boolean] = booleanTypeEC
    implicit val doubleType: Type[Double] = doubleTypeEC
    Expr(
      Data.map(
        "int" -> renderSemiQuote(Expr.semiQuote(42)),
        "string" -> renderSemiQuote(Expr.semiQuote("quoted")),
        "boolean" -> renderSemiQuote(Expr.semiQuote(true)),
        "double" -> renderSemiQuote(Expr.semiQuote(3.14))
      )
    )
  }

  def testSemiQuoteCaseClass: Expr[Data] = {
    implicit val serverConfigType: Type[hearth.examples.expr_codecs.ServerConfig] = serverConfigTypeEC
    implicit val appConfigType: Type[hearth.examples.expr_codecs.AppConfig] = appConfigTypeEC
    Expr(
      Data.map(
        "simple" -> renderSemiQuote(
          Expr.semiQuote(hearth.examples.expr_codecs.ServerConfig("localhost", 8080))
        ),
        "nested" -> renderSemiQuote(
          Expr.semiQuote(
            hearth.examples.expr_codecs.AppConfig(hearth.examples.expr_codecs.ServerConfig("db.local", 5432), true)
          )
        )
      )
    )
  }

  def testSemiQuoteSealedChild: Expr[Data] = {
    implicit val shapeType: Type[hearth.examples.expr_codecs.Shape] = shapeTypeEC
    Expr(
      Data.map(
        "caseClassChild" -> renderSemiQuote(
          Expr.semiQuote[hearth.examples.expr_codecs.Shape](hearth.examples.expr_codecs.Shape.Circle(3.14))
        ),
        "caseObjectChild" -> renderSemiQuote(
          Expr.semiQuote[hearth.examples.expr_codecs.Shape](hearth.examples.expr_codecs.Shape.Origin)
        )
      )
    )
  }

  def testSemiQuoteSingleton: Expr[Data] = {
    implicit val sentinelType: Type[hearth.examples.expr_codecs.Sentinel.type] = sentinelTypeEC
    Expr(
      Data.map(
        "caseObject" -> renderSemiQuote(Expr.semiQuote(hearth.examples.expr_codecs.Sentinel))
      )
    )
  }

  def testSemiQuoteWithOverride: Expr[Data] = {
    implicit val stringType: Type[String] = stringTypeEC
    implicit val serverConfigType: Type[hearth.examples.expr_codecs.ServerConfig] = serverConfigTypeEC
    val noOverride: Existential[QuoteOverride] = {
      implicit val anyType: Type[Any] = anyTypeEC
      Existential[QuoteOverride, Any](QuoteOverride.none[Any])
    }
    val overrides: UntypedType => Existential[QuoteOverride] = { tpe =>
      if (tpe =:= UntypedType.fromTyped[String])
        Existential[QuoteOverride, String](QuoteOverride[String](value => Right(Expr(value.toUpperCase))))
      else noOverride
    }
    Expr(
      Data.map(
        "direct" -> renderSemiQuote(Expr.semiQuote("hello", overrides)),
        "nested" -> renderSemiQuote(
          Expr.semiQuote(hearth.examples.expr_codecs.ServerConfig("localhost", 8080), overrides)
        )
      )
    )
  }

  def testSemiQuoteFailure: Expr[Data] = {
    implicit val notQuotableType: Type[hearth.examples.expr_codecs.NotQuotable] = notQuotableTypeEC
    Expr(
      Data.map(
        "notQuotable" -> renderSemiQuote(Expr.semiQuote(new hearth.examples.expr_codecs.NotQuotable(1)))
      )
    )
  }

  def testBuiltInCodecExprTypes: Expr[Data] = {
    implicit val intType: Type[Int] = intTypeEC
    implicit val stringType: Type[String] = stringTypeEC

    // On Scala 2 `c.Expr[A](tree)` inside ExprCodec.make can materialize a WeakTypeTag for the codec's own free type
    // parameter A, so Expr.typeOf on the produced expr would report `A` instead of the instantiated type (e.g.
    // Seq[Int]), breaking downstream upcasts.
    def reportedType[A: ExprCodec](value: A)(implicit expected: Type[A]): Data = {
      val reported = Expr.typeOf(ExprCodec[A].toExpr(value))
      if (reported <:< expected) Data("ok")
      else Data(s"<reported ${reported.plainPrint} which is not a subtype of ${expected.plainPrint}>")
    }

    val seqOfInt = { implicit val tpe: Type[Seq[Int]] = seqIntTypeEC; reportedType(Seq(1, 2, 3)) }
    val listOfInt = { implicit val tpe: Type[List[Int]] = listIntTypeEC; reportedType(List(1, 2, 3)) }
    val optionOfInt = { implicit val tpe: Type[Option[Int]] = optionIntTypeEC; reportedType(Option(42)) }
    val mapOfStringInt = {
      implicit val tpe: Type[Map[String, Int]] = mapStringIntTypeEC; reportedType(Map("a" -> 1))
    }

    Expr(
      Data.map(
        "Seq[Int]" -> seqOfInt,
        "List[Int]" -> listOfInt,
        "Option[Int]" -> optionOfInt,
        "Map[String, Int]" -> mapOfStringInt
      )
    )
  }

  // The nested field type (NotQuotable) has no codec and cannot be derived, so toExpr must abort with a clean,
  // positioned compiler diagnostic rather than an opaque uncaught AssertionError.
  def testDeriveToExprFailure: Expr[Data] = {
    implicit val holderType: Type[hearth.examples.expr_codecs.HolderOfNotQuotable] = holderOfNotQuotableTypeEC
    val codec = ExprCodec.derived[hearth.examples.expr_codecs.HolderOfNotQuotable]
    val expr = codec.toExpr(
      new hearth.examples.expr_codecs.HolderOfNotQuotable("x", new hearth.examples.expr_codecs.NotQuotable(1))
    )
    Expr(Data.map("reLifted" -> Data(expr.plainPrint)))
  }

  // Asymmetry of the derived codec on an otherwise-unquotable type: toExpr cannot QUOTE a `new NotQuotable(...)`
  // (semiQuoteInternal has no case for a plain class), but fromExpr delegates to Expr.semiEval, which CAN evaluate a
  // generic constructor call. So fromExpr succeeds here even though toExpr aborts. Pin that decoded `.value` to keep
  // the assertion deterministic (the default toString carries a hashcode).
  def testDeriveFromExprFailure(expr: Expr[hearth.examples.expr_codecs.NotQuotable]): Expr[Data] = {
    implicit val notQuotableType: Type[hearth.examples.expr_codecs.NotQuotable] = notQuotableTypeEC
    val codec = ExprCodec.derived[hearth.examples.expr_codecs.NotQuotable]
    val decoded = codec.fromExpr(expr)
    Expr(Data.map("decodedValue" -> Data(decoded.fold("<none>")(_.value.toString))))
  }

  // TWO fields of the SAME type (String) share one QuoteOverride, looked up by =:=: deduplicating the discovered
  // overrides by type must not drop one of the occurrences.
  def testOverrideMapReuseForRepeatedFieldType: Expr[Data] = {
    implicit val stringType: Type[String] = stringTypeEC
    implicit val twoHostsType: Type[hearth.examples.expr_codecs.TwoHosts] = twoHostsTypeEC
    val noOverride: Existential[QuoteOverride] = {
      implicit val anyType: Type[Any] = anyTypeEC
      Existential[QuoteOverride, Any](QuoteOverride.none[Any])
    }
    val overrides: UntypedType => Existential[QuoteOverride] = { tpe =>
      if (tpe =:= UntypedType.fromTyped[String])
        Existential[QuoteOverride, String](QuoteOverride[String](value => Right(Expr(value.toUpperCase))))
      else noOverride
    }
    Expr(
      Data.map(
        "bothFieldsOverridden" -> renderSemiQuote(
          Expr.semiQuote(hearth.examples.expr_codecs.TwoHosts("alpha", "beta"), overrides)
        )
      )
    )
  }

  // `List` decomposes as the sealed `:: | Nil`, whose `::` child has the JVM-encoded simple name `$colon$colon`, so
  // a `semiQuoteEnum` dispatching on the plain simple name would fail to re-lift it.
  def testSemiQuoteReLift[A: Type](expr: Expr[A]): Expr[Data] =
    Expr(Expr.semiEval[A](expr) match {
      case Right(value) =>
        Expr.semiQuote[A](value) match {
          case Right(_)  => Data(s"reLifted: $value")
          case Left(err) => Data(s"<reLift failed: ${removeAnsiColors(err)}>")
        }
      case Left(errs) => Data(s"<decode failed: ${errs.toVector.mkString(", ")}>")
    })

  def testExprCodecRoundTrip[A: Type](expr: Expr[A]): Expr[Data] = {
    val codec: ExprCodec[A] = ExprCodec.derived[A]
    codec.fromExpr(expr) match {
      case Some(value) =>
        val reLifted: Expr[A] = codec.toExpr(value)
        Expr(
          Data.map(
            "decoded" -> Data(value.toString),
            "reLifted" -> Data(reLifted.plainPrint)
          )
        )
      case None =>
        Expr(
          Data.map(
            "decoded" -> Data("<failed>"),
            "exprPrint" -> Data(expr.plainPrint)
          )
        )
    }
  }
}
