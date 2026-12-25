package hearth
package typed

import hearth.data.Data
import hearth.examples.exprsedge.RuntimeShow
import hearth.fp.syntax.*

/** Fixtures checking the documented edge cases of [[Exprs]]: built-in codecs, `semiEval`/`semiQuote`, `VarArgs`,
  * `FreshName`, `MatchCase`, `ValDefs`, `ValDefBuilder`, `ValDefsCache` and `LambdaBuilder`.
  */
trait ExprsEdgeCasesFixturesImpl { this: MacroCommons =>

  // Cross-quotes Type.of cannot be assigned directly to a local implicit val (on Scala 2 the expansion would reference
  // the implicit being defined), so the types are kept in private vals and made implicit locally.
  private val IntTypeEE: Type[Int] = Type.of[Int]
  private val LongTypeEE: Type[Long] = Type.of[Long]
  private val ByteTypeEE: Type[Byte] = Type.of[Byte]
  private val ShortTypeEE: Type[Short] = Type.of[Short]
  private val FloatTypeEE: Type[Float] = Type.of[Float]
  private val CharTypeEE: Type[Char] = Type.of[Char]
  private val UnitTypeEE: Type[Unit] = Type.of[Unit]
  private val StringTypeEE: Type[String] = Type.of[String]
  private val BooleanTypeEE: Type[Boolean] = Type.of[Boolean]
  private val AnyTypeEE: Type[Any] = Type.of[Any]
  private val DataTypeEE: Type[Data] = Type.of[Data]
  private val BigIntTypeEE: Type[BigInt] = Type.of[BigInt]
  private val BigDecimalTypeEE: Type[BigDecimal] = Type.of[BigDecimal]
  private val OptionIntTypeEE: Type[Option[Int]] = Type.of[Option[Int]]
  private val ListIntTypeEE: Type[List[Int]] = Type.of[List[Int]]
  private val ListStringTypeEE: Type[List[String]] = Type.of[List[String]]
  private val EitherStringIntTypeEE: Type[Either[String, Int]] = Type.of[Either[String, Int]]
  private val SetIntTypeEE: Type[Set[Int]] = Type.of[Set[Int]]
  private val MapStringIntTypeEE: Type[Map[String, Int]] = Type.of[Map[String, Int]]
  private val BoxIntTypeEE: Type[hearth.examples.exprsedge.Box[Int]] = Type.of[hearth.examples.exprsedge.Box[Int]]
  private val WithCollectionsTypeEE: Type[hearth.examples.exprsedge.WithCollections] =
    Type.of[hearth.examples.exprsedge.WithCollections]
  private val WithSealedFieldTypeEE: Type[hearth.examples.exprsedge.WithSealedField] =
    Type.of[hearth.examples.exprsedge.WithSealedField]
  private val ArithTypeEE: Type[hearth.examples.exprsedge.Arith] = Type.of[hearth.examples.exprsedge.Arith]
  private val ServerConfigTypeEE: Type[hearth.examples.expr_codecs.ServerConfig] =
    Type.of[hearth.examples.expr_codecs.ServerConfig]

  private def dataMapOf(entries: List[(String, Expr[Data])]): Expr[Data] = {
    implicit val dataType: Type[Data] = DataTypeEE
    implicit val stringType: Type[String] = StringTypeEE
    val keys: Expr[List[String]] = Expr(entries.map(_._1))
    val values: Expr[Seq[Data]] = VarArgs.from(entries.map(_._2))
    Expr.quote(Data.map(Expr.splice(keys).zip(Expr.splice(values))*))
  }

  private def renderSemiEval[A](result: Either[fp.data.NonEmptyVector[String], A]): Data = result match {
    case Right(value) =>
      if (value == null) Data("null") else Data(s"${RuntimeShow.show(value)} (${value.getClass.getName})")
    case Left(errors) => Data.list(errors.toList.map(error => Data(removeAnsiColors(error)))*)
  }

  // Expr.typeOf / expr.tpe

  def testExprTpe[A: Type](expr: Expr[A]): Expr[Data] = {
    implicit val stringType: Type[String] = StringTypeEE
    Expr(
      Data.map(
        "tpe <:< String" -> Data(expr.tpe <:< Type[String]),
        "tpe =:= A" -> Data(expr.tpe =:= Type[A])
      )
    )
  }

  // Expr_?? and UntypedExpr

  def testExistentialExpr[A: Type](expr: Expr[A]): Expr[Data] = {
    val existential = expr.as_??
    import existential.{Underlying as Param, value as paramExpr}
    val viaUntyped = UntypedExpr.as_??(expr.asUntyped)
    val viaKnownType = UntypedExpr.as_??(expr.asUntyped, UntypedType.fromTyped[A])
    import viaKnownType.Underlying as Known
    Expr(
      Data.map(
        "existential.plainPrint" -> Data(existential.plainPrint),
        "existential.Underlying" -> Data(Type[Param].plainPrint),
        "typed roundtrip" -> Data(paramExpr.asUntyped.asTyped[Param].plainPrint),
        "UntypedExpr.as_??" -> Data(viaUntyped.plainPrint),
        "UntypedExpr.as_?? with known type" -> Data(Type[Known].plainPrint)
      )
    )
  }

  // SummoningResult

  def testSummoningOutcome[A: Type]: Expr[Data] = {
    val result = Expr.summonImplicit[A]
    Expr(
      Data.map(
        "outcome" -> Data(
          result.fold(
            found = _ => "found",
            ambiguous = _ => "ambiguous",
            diverging = _ => "diverging",
            notFound = _ => "notFound"
          )
        ),
        "isDefined" -> Data(result.isDefined),
        "isEmpty" -> Data(result.isEmpty),
        "nonEmpty" -> Data(result.nonEmpty),
        "toOption" -> Data(result.toOption.isDefined),
        "get" -> Data(
          try {
            val _ = result.get
            "returned"
          } catch {
            case _: NoSuchElementException => "NoSuchElementException"
          }
        )
      )
    )
  }

  private val DescribedIntTypeEE: Type[hearth.examples.summoning.Described[Int]] =
    Type.of[hearth.examples.summoning.Described[Int]]
  private val DescribedWrappedIntTypeEE
      : Type[hearth.examples.summoning.Described[hearth.examples.summoning.Wrapped[Int]]] =
    Type.of[hearth.examples.summoning.Described[hearth.examples.summoning.Wrapped[Int]]]

  /** Every summoned instance comes with definitions of its own (directly or in the instance it is built from), which
    * the generated lambda, `lazy val`s and `def`s (with parameters they do not use) move into their bodies.
    */
  def testSummonedDefinitionsMovedIntoBodies: Expr[Data] = {
    implicit val intType: Type[Int] = IntTypeEE
    implicit val stringType: Type[String] = StringTypeEE
    implicit val describedType: Type[hearth.examples.summoning.Described[Int]] = DescribedIntTypeEE
    implicit val describedWrappedType
        : Type[hearth.examples.summoning.Described[hearth.examples.summoning.Wrapped[Int]]] =
      DescribedWrappedIntTypeEE
    def describe(): Expr[String] = {
      val described = Expr.summonImplicit[hearth.examples.summoning.Described[Int]].toOption.get
      val describedWrapped =
        Expr.summonImplicit[hearth.examples.summoning.Described[hearth.examples.summoning.Wrapped[Int]]].toOption.get
      Expr.quote(Expr.splice(described).describe + ", " + Expr.splice(describedWrapped).describe)
    }

    var cache = ValDefsCache.empty
    cache = ValDefBuilder.ofLazy[String]("cachedLazy").buildCachedWith(cache, "lazy")(_ => describe())
    cache = ValDefBuilder.ofDef0[String]("cachedDef").buildCachedWith(cache, "def")(_ => describe())
    cache = ValDefBuilder.ofDef1[Int, String]("cachedDef1", "unused").buildCachedWith(cache, "def1")(_ => describe())
    val cachedLazy = cache.get0Ary[String]("lazy").get
    val cachedDef = cache.get0Ary[String]("def").get
    val cachedDef1 = cache.get1Ary[Int, String]("def1").get
    val lambda = LambdaBuilder.of1[Int]("unused").map(_ => describe()).build[String]
    val lazyVal = ValDefs.createLazy(describe(), "lazyVal").use(identity)
    val defn = ValDefs.createDef(describe(), "defn").use(identity)

    cache.toValDefs.use { _ =>
      Expr.quote {
        Data.map(
          "cached lazy val" -> Data(Expr.splice(cachedLazy)),
          "cached def" -> Data(Expr.splice(cachedDef)),
          "cached def with a parameter" -> Data(Expr.splice(cachedDef1(Expr(1)))),
          "lambda" -> Data(Expr.splice(lambda).apply(1)),
          "lazy val" -> Data(Expr.splice(lazyVal)),
          "def" -> Data(Expr.splice(defn))
        )
      }
    }
  }

  /** Each lambda passed to the macro (capturing a parameter of the method calling it) is called inside a different
    * generated or quoted lambda, `lazy val` or `def` (and one of them also outside of it).
    */
  def testArgumentLambdasMovedIntoBodies(
      inDef: Expr[Int => Int],
      inCachedLazy: Expr[Int => Int],
      inLambda: Expr[Int => Int],
      inLazy: Expr[Int => Int],
      inQuotedLambda: Expr[Int => Int],
      inQuotedDef: Expr[Int => Int]
  ): Expr[Data] = {
    implicit val intType: Type[Int] = IntTypeEE

    var cache = ValDefsCache.empty
    cache = ValDefBuilder
      .ofLazy[Int]("cachedLazy")
      .buildCachedWith(cache, "lazy")(_ => Expr.quote(Expr.splice(inCachedLazy).apply(1)))
    val cachedLazy = cache.get0Ary[Int]("lazy").get
    val defn = ValDefBuilder.ofDef1[Int, Int]("helper", "a").buildWith { case (_, a) =>
      Expr.quote(Expr.splice(inDef).apply(Expr.splice(a)))
    }
    val lambda =
      LambdaBuilder.of1[Int]("a").buildWith[Int](a => Expr.quote(Expr.splice(inLambda).apply(Expr.splice(a))))
    val lazyVal = ValDefs.createLazy(Expr.quote(Expr.splice(inLazy).apply(3)), "lazyVal")

    cache.toValDefs.use { _ =>
      defn.use { helper =>
        lazyVal.use { lazyValRef =>
          Expr.quote {
            val quotedLambda = (x: Int) => Expr.splice(inQuotedLambda).apply(x)
            def quotedDef(x: Int): Int = Expr.splice(inQuotedDef).apply(x)
            Data.map(
              "def" -> Data(Expr.splice(helper(Expr(2)))),
              "cached lazy val" -> Data(Expr.splice(cachedLazy)),
              "lambda" -> Data(Expr.splice(lambda).apply(4)),
              "lazy val" -> Data(Expr.splice(lazyValRef)),
              "lambda in the quote" -> Data(quotedLambda(5)),
              "def in the quote" -> Data(quotedDef(6)),
              "lambda of the def, also at the top level" -> Data(Expr.splice(inDef).apply(7))
            )
          }
        }
      }
    }
  }

  /** Every summoned instance comes with definitions of its own, which the lambda, `def`, `lazy val` and class written
    * in the quote move into their bodies.
    */
  def testSummonedDefinitionsSplicedIntoQuotedBodies: Expr[Data] = {
    implicit val describedType: Type[hearth.examples.summoning.Described[Int]] = DescribedIntTypeEE
    implicit val describedWrappedType
        : Type[hearth.examples.summoning.Described[hearth.examples.summoning.Wrapped[Int]]] =
      DescribedWrappedIntTypeEE
    def described(): Expr[hearth.examples.summoning.Described[Int]] =
      Expr.summonImplicit[hearth.examples.summoning.Described[Int]].toOption.get
    val inLambda =
      Expr.summonImplicit[hearth.examples.summoning.Described[hearth.examples.summoning.Wrapped[Int]]].toOption.get
    val inDef = described()
    val inLazy = described()
    val inClass = described()

    Expr.quote {
      val viaLambda = (x: Int) => Expr.splice(inLambda).describe + " " + x
      def viaDef(x: Int): String = Expr.splice(inDef).describe + " " + x
      lazy val viaLazy: String = Expr.splice(inLazy).describe
      val viaClass = new Object {
        override def toString: String = Expr.splice(inClass).describe
      }
      Data.map(
        "lambda" -> Data(viaLambda(1)),
        "def" -> Data(viaDef(2)),
        "lazy val" -> Data(viaLazy),
        "class" -> Data(viaClass.toString),
        "instance of the lazy val, also at the top level" -> Data(Expr.splice(inLazy).describe)
      )
    }
  }

  /** Code summoning `A` with an implicit search done where the expansion is typed, not where the quote is. */
  protected def summonedWhereExpanded[A: Type]: Expr[A]

  /** Code summoning `A` with a macro (`SummonedByMacro`), expanded where the expansion is typed. */
  protected def summonedByMacroWhereExpanded[A: Type]: Expr[A]

  private val FoundIntTypeEE: Type[hearth.examples.implicitdefinitions.Found[Int]] =
    Type.of[hearth.examples.implicitdefinitions.Found[Int]]
  private val FoundStringTypeEE: Type[hearth.examples.implicitdefinitions.Found[String]] =
    Type.of[hearth.examples.implicitdefinitions.Found[String]]
  private val FoundBooleanTypeEE: Type[hearth.examples.implicitdefinitions.Found[Boolean]] =
    Type.of[hearth.examples.implicitdefinitions.Found[Boolean]]
  private val FoundLongTypeEE: Type[hearth.examples.implicitdefinitions.Found[Long]] =
    Type.of[hearth.examples.implicitdefinitions.Found[Long]]

  /** Implicit definitions, built next to more cached `lazy val`s than are kept in place (the rest is moved to holder
    * objects), are found by implicit searches in the code that uses them, also by macros expanded there.
    */
  def testImplicitDefinitions: Expr[Data] = {
    import hearth.examples.implicitdefinitions.Found
    implicit val intType: Type[Int] = IntTypeEE
    implicit val foundIntType: Type[Found[Int]] = FoundIntTypeEE
    implicit val foundStringType: Type[Found[String]] = FoundStringTypeEE
    implicit val foundBooleanType: Type[Found[Boolean]] = FoundBooleanTypeEE
    implicit val foundLongType: Type[Found[Long]] = FoundLongTypeEE

    var cache = ValDefsCache.empty
    val fillers = (1 to 20).toList.map(i => s"filler$i")
    fillers.zipWithIndex.foreach { case (key, i) =>
      cache = ValDefBuilder.ofLazy[Int]("filler").buildCachedWith(cache, key)(_ => Expr(i))
    }
    cache = ValDefBuilder
      .ofVal[Found[Int]]("foundInt")
      .asImplicit
      .buildCachedWith(cache, "val")(_ => Expr.quote(Found.instance[Int]("implicit val")))
    cache = ValDefBuilder
      .ofLazy[Found[String]]("foundString")
      .asImplicit
      .buildCachedWith(cache, "lazy")(_ => Expr.quote(Found.instance[String]("implicit lazy val")))
    cache = ValDefBuilder
      .ofDef0[Found[Boolean]]("foundBoolean")
      .asImplicit
      .buildCachedWith(cache, "def")(_ => Expr.quote(Found.instance[Boolean]("implicit def")))
    val sumOfFillers = fillers
      .map(key => cache.get0Ary[Int](key).get)
      .reduce((a, b) => Expr.quote(Expr.splice(a) + Expr.splice(b)))
    val notCached = ValDefBuilder
      .ofLazy[Found[Long]]("foundLong")
      .asImplicit
      .buildWith(_ => Expr.quote(Found.instance[Long]("implicit lazy val, not cached")))

    cache.toValDefs.use { _ =>
      notCached.use { _ =>
        val implicitVal = summonedWhereExpanded[Found[Int]]
        val implicitLazyVal = summonedByMacroWhereExpanded[Found[String]]
        val implicitDef = summonedWhereExpanded[Found[Boolean]]
        val notCachedLazyVal = summonedByMacroWhereExpanded[Found[Long]]
        Expr.quote {
          Data.map(
            "implicit val" -> Data(Expr.splice(implicitVal).value),
            "implicit lazy val (found by a macro)" -> Data(Expr.splice(implicitLazyVal).value),
            "implicit def" -> Data(Expr.splice(implicitDef).value),
            "implicit lazy val, not cached (found by a macro)" -> Data(Expr.splice(notCachedLazyVal).value),
            "fillers" -> Data(Expr.splice(sumOfFillers))
          )
        }
      }
    }
  }

  private val FoundOptionStringTypeEE: Type[hearth.examples.implicitdefinitions.Found[Option[String]]] =
    Type.of[hearth.examples.implicitdefinitions.Found[Option[String]]]
  private val FoundListIntTypeEE: Type[hearth.examples.implicitdefinitions.Found[List[Int]]] =
    Type.of[hearth.examples.implicitdefinitions.Found[List[Int]]]
  private val FoundSetLongTypeEE: Type[hearth.examples.implicitdefinitions.Found[Set[Long]]] =
    Type.of[hearth.examples.implicitdefinitions.Found[Set[Long]]]

  /** Implicit `val`, `lazy val` and `def` created with `ValDefs`, and implicit `def`s with type parameters and implicit
    * parameters (generic instances built from other instances), are found by implicit searches in the code using them,
    * also by macros expanded there.
    */
  def testImplicitDefinitionsWithParameters: Expr[Data] = {
    import hearth.examples.implicitdefinitions.Found
    implicit val foundIntType: Type[Found[Int]] = FoundIntTypeEE
    implicit val foundStringType: Type[Found[String]] = FoundStringTypeEE
    implicit val foundBooleanType: Type[Found[Boolean]] = FoundBooleanTypeEE
    implicit val foundOptionStringType: Type[Found[Option[String]]] = FoundOptionStringTypeEE
    implicit val foundListIntType: Type[Found[List[Int]]] = FoundListIntTypeEE
    implicit val foundSetLongType: Type[Found[Set[Long]]] = FoundSetLongTypeEE

    val foundInt =
      ValDefBuilder.ofVal[Found[Int]]("foundInt").asImplicit.buildWith(_ => Expr.quote(Found.instance[Int]("int")))
    val foundString =
      ValDefBuilder
        .ofLazy[Found[String]]("foundString")
        .asImplicit
        .buildWith(_ => Expr.quote(Found.instance[String]("string")))
    val foundBoolean =
      ValDefBuilder
        .ofDef0[Found[Boolean]]("foundBoolean")
        .asImplicit
        .buildWith(_ => Expr.quote(Found.instance[Boolean]("boolean")))
    // implicit def foundList[A](implicit a: Found[A]): Found[List[A]]
    val foundList = ValDefBuilder
      .ofImplicitDef("foundList", List(ValDefs.TypeParameterDefinition("A"))) { typeParameters =>
        val a = typeParameters.head.as_??
        import a.Underlying as A
        (List(Type.of[Found[A]].as_??), Type.of[Found[List[A]]].as_??)
      }
      .buildWith { (typeParameters, parameters) =>
        val a = typeParameters.head.as_??
        import a.Underlying as A
        val found = parameters.head.value.asInstanceOf[Expr[Found[A]]]
        Expr
          .quote(Found.instance[List[A]]("list of " + Expr.splice(found).value))
          .as_??(using Type.of[Found[List[A]]])
      }
    // implicit def foundOption(implicit string: Found[String]): Found[Option[String]]
    val foundOption = ValDefBuilder
      .ofImplicitDef("foundOption", Nil)(_ => (List(foundStringType.as_??), foundOptionStringType.as_??))
      .buildWith { (_, parameters) =>
        val found = parameters.head.value.asInstanceOf[Expr[Found[String]]]
        Expr.quote(Found.instance[Option[String]]("option of " + Expr.splice(found).value)).as_??
      }
    // implicit def foundSet[B]: Found[Set[B]]
    val foundSet = ValDefBuilder
      .ofImplicitDef("foundSet", List(ValDefs.TypeParameterDefinition("B"))) { typeParameters =>
        val b = typeParameters.head.as_??
        import b.Underlying as B
        (Nil, Type.of[Found[Set[B]]].as_??)
      }
      .buildWith { (typeParameters, _) =>
        val b = typeParameters.head.as_??
        import b.Underlying as B
        Expr.quote(Found.instance[Set[B]]("set")).as_??(using Type.of[Found[Set[B]]])
      }

    foundInt.use { _ =>
      foundString.use { _ =>
        foundBoolean.use { _ =>
          foundList.use { _ =>
            foundOption.use { _ =>
              foundSet.use { _ =>
                val list = summonedByMacroWhereExpanded[Found[List[Int]]]
                val option = summonedWhereExpanded[Found[Option[String]]]
                val set = summonedWhereExpanded[Found[Set[Long]]]
                val boolean = summonedByMacroWhereExpanded[Found[Boolean]]
                Expr.quote {
                  Data.map(
                    "generic implicit def with an implicit parameter (found by a macro)" -> Data(
                      Expr.splice(list).value
                    ),
                    "implicit def with an implicit parameter" -> Data(Expr.splice(option).value),
                    "generic implicit def without parameters" -> Data(Expr.splice(set).value),
                    "implicit def (found by a macro)" -> Data(Expr.splice(boolean).value)
                  )
                }
              }
            }
          }
        }
      }
    }
  }

  private val FoundKListTypeEE: Type[hearth.examples.implicitdefinitions.FoundK[List]] =
    Type.of[hearth.examples.implicitdefinitions.FoundK[List]]
  private val FoundTKServiceTypeEE
      : Type[hearth.examples.implicitdefinitions.FoundTK[hearth.examples.implicitdefinitions.Service]] =
    Type.of[hearth.examples.implicitdefinitions.FoundTK[hearth.examples.implicitdefinitions.Service]]
  private val FoundServiceOptionTypeEE: Type[
    hearth.examples.implicitdefinitions.Found[hearth.examples.implicitdefinitions.Service[Option]]
  ] = Type.of[hearth.examples.implicitdefinitions.Found[hearth.examples.implicitdefinitions.Service[Option]]]
  private val FoundOptionIntTypeEE: Type[hearth.examples.implicitdefinitions.Found[Option[Int]]] =
    Type.of[hearth.examples.implicitdefinitions.Found[Option[Int]]]
  private val FoundVectorStringTypeEE: Type[hearth.examples.implicitdefinitions.Found[Vector[String]]] =
    Type.of[hearth.examples.implicitdefinitions.Found[Vector[String]]]
  private val FoundVectorIntTypeEE: Type[hearth.examples.implicitdefinitions.Found[Vector[Int]]] =
    Type.of[hearth.examples.implicitdefinitions.Found[Vector[Int]]]
  private val AnyValTypeEE: Type[AnyVal] = Type.of[AnyVal]
  private val IterableIntTypeEE: Type[Iterable[Int]] = Type.of[Iterable[Int]]
  private val FoundKVNumbersTypeEE: Type[
    hearth.examples.implicitdefinitions.FoundKV[hearth.examples.implicitdefinitions.Numbers]
  ] = Type.of[hearth.examples.implicitdefinitions.FoundKV[hearth.examples.implicitdefinitions.Numbers]]
  private val FoundNumbersIntTypeEE: Type[
    hearth.examples.implicitdefinitions.Found[hearth.examples.implicitdefinitions.Numbers[Int]]
  ] = Type.of[hearth.examples.implicitdefinitions.Found[hearth.examples.implicitdefinitions.Numbers[Int]]]

  private def allOf(definitions: ValDefs[Unit]*): ValDefs[Unit] =
    definitions.foldLeft(ValDefs.traverse.pure(())) { (all, definition) =>
      ValDefs.traverse.map2(all, definition)((_, _) => ())
    }
  private val FoundKTryTypeEE: Type[hearth.examples.implicitdefinitions.FoundK[scala.util.Try]] =
    Type.of[hearth.examples.implicitdefinitions.FoundK[scala.util.Try]]
  private val FoundListBooleanTypeEE: Type[hearth.examples.implicitdefinitions.Found[List[Boolean]]] =
    Type.of[hearth.examples.implicitdefinitions.Found[List[Boolean]]]
  private val FoundTryBooleanTypeEE: Type[hearth.examples.implicitdefinitions.Found[scala.util.Try[Boolean]]] =
    Type.of[hearth.examples.implicitdefinitions.Found[scala.util.Try[Boolean]]]
  private val NullTypeEE: Type[Null] = Type.of[Null]
  private val VectorStringTypeIDE: Type[Vector[String]] = Type.of[Vector[String]]

  private def valueOf(instance: Expr_??): Expr[String] = {
    val hasValue = instance.value.asInstanceOf[Expr[hearth.examples.implicitdefinitions.HasValue]]
    Expr.quote(Expr.splice(hasValue).value)
  }

  /** Implicit `def`s whose type parameters are higher-kinded (also taking a type constructor) or bounded are found by
    * implicit searches in the code using them; the bounds decide which of them apply.
    */
  def testImplicitDefinitionsWithHigherKindsAndBounds: Expr[Data] = {
    import hearth.examples.implicitdefinitions.{Found, FoundK, FoundKV, FoundTK, Numbers, Service}
    implicit val intType: Type[Int] = IntTypeEE
    implicit val foundIntType: Type[Found[Int]] = FoundIntTypeEE
    implicit val foundStringType: Type[Found[String]] = FoundStringTypeEE
    implicit val foundKListType: Type[FoundK[List]] = FoundKListTypeEE
    implicit val foundKTryType: Type[FoundK[scala.util.Try]] = FoundKTryTypeEE
    implicit val foundKVNumbersType: Type[FoundKV[Numbers]] = FoundKVNumbersTypeEE
    implicit val foundNumbersIntType: Type[Found[Numbers[Int]]] = FoundNumbersIntTypeEE
    implicit val foundListBooleanType: Type[Found[List[Boolean]]] = FoundListBooleanTypeEE
    implicit val foundTryBooleanType: Type[Found[scala.util.Try[Boolean]]] = FoundTryBooleanTypeEE
    implicit val foundTKServiceType: Type[FoundTK[Service]] = FoundTKServiceTypeEE
    implicit val foundListIntType: Type[Found[List[Int]]] = FoundListIntTypeEE
    implicit val foundServiceOptionType: Type[Found[Service[Option]]] = FoundServiceOptionTypeEE
    implicit val foundOptionIntType: Type[Found[Option[Int]]] = FoundOptionIntTypeEE
    implicit val foundOptionStringType: Type[Found[Option[String]]] = FoundOptionStringTypeEE
    implicit val foundVectorStringType: Type[Found[Vector[String]]] = FoundVectorStringTypeEE
    implicit val foundVectorIntType: Type[Found[Vector[Int]]] = FoundVectorIntTypeEE

    val int = UntypedType.fromTyped[Int]
    val boolean = UntypedType.fromTyped[Boolean](using BooleanTypeEE)
    val found = UntypedType.typeConstructor(UntypedType.fromTyped[Found[Int]])
    val foundK = UntypedType.typeConstructor(UntypedType.fromTyped[FoundK[List]])
    val foundTK = UntypedType.typeConstructor(UntypedType.fromTyped[FoundTK[Service]])
    val option = UntypedType.typeConstructor(UntypedType.fromTyped[Option[Int]](using OptionIntTypeEE))
    val vector = UntypedType.typeConstructor(UntypedType.fromTyped[Vector[String]](using VectorStringTypeIDE))
    def foundOf(tpe: UntypedType): ?? = found.applyTypeArgs(List(tpe)).as_??
    def instance(description: Expr[String], of: ??): Expr_?? = {
      import of.Underlying as A
      Expr.quote(Found.instance[A](Expr.splice(description))).as_??(using Type.of[Found[A]])
    }

    val foundInt =
      ValDefBuilder.ofVal[Found[Int]]("foundInt").asImplicit.buildWith(_ => Expr.quote(Found.instance[Int]("int")))
    val foundString =
      ValDefBuilder
        .ofVal[Found[String]]("foundString")
        .asImplicit
        .buildWith(_ => Expr.quote(Found.instance[String]("string")))
    val foundKList = ValDefBuilder
      .ofVal[FoundK[List]]("foundKList")
      .asImplicit
      .buildWith(_ => Expr.quote(FoundK.instance[List]("list")))
    val foundKTry =
      ValDefBuilder
        .ofVal[FoundK[scala.util.Try]]("foundKTry")
        .asImplicit
        .buildWith(_ => Expr.quote(FoundK.instance[scala.util.Try]("try")))
    val foundKVNumbers =
      ValDefBuilder
        .ofVal[FoundKV[Numbers]]("foundKVNumbers")
        .asImplicit
        .buildWith(_ => Expr.quote(FoundKV.instance[Numbers]("numbers")))
    val foundKV = UntypedType.typeConstructor(UntypedType.fromTyped[FoundKV[Numbers]])
    // implicit def foundBoundedConstructor[F[X <: AnyVal]](implicit fk: FoundKV[F]): Found[F[Int]]
    val foundBoundedConstructor = ValDefBuilder
      .ofImplicitDef(
        "foundBoundedConstructor",
        List(
          ValDefs
            .TypeParameterDefinition("F")
            .withTypeParameters(
              List(
                ValDefs
                  .TypeParameterDefinition("X")
                  .withUpperBound(_ => UntypedType.fromTyped[AnyVal](using AnyValTypeEE))
              )
            )
        )
      ) { typeParameters =>
        val f = typeParameters.head
        (List(foundKV.applyTypeArgs(List(f)).as_??), foundOf(f.applyTypeArgs(List(int))))
      }
      .buildWith { (typeParameters, parameters) =>
        val f = typeParameters.head
        val fk = parameters.head
        instance(Expr.quote("bounded constructor " + Expr.splice(valueOf(fk))), f.applyTypeArgs(List(int)).as_??)
      }
    val foundTKService =
      ValDefBuilder
        .ofVal[FoundTK[Service]]("foundTKService")
        .asImplicit
        .buildWith(_ => Expr.quote(FoundTK.instance[Service]("service")))
    // implicit def foundApplied[F[_]](implicit fk: FoundK[F]): Found[F[Int]]
    val foundApplied = ValDefBuilder
      .ofImplicitDef(
        "foundApplied",
        List(ValDefs.TypeParameterDefinition("F").withTypeParameters(List(ValDefs.TypeParameterDefinition("X"))))
      ) { typeParameters =>
        val f = typeParameters.head

        (List(foundK.applyTypeArgs(List(f)).as_??), foundOf(f.applyTypeArgs(List(int))))
      }
      .buildWith { (typeParameters, parameters) =>
        val f = typeParameters.head
        val fk = parameters.head

        val fInt = f.applyTypeArgs(List(int)).as_??
        instance(Expr.quote("applied to " + Expr.splice(valueOf(fk))), fInt)
      }
    // implicit def foundAlgebra[Alg[_[_]]](implicit tk: FoundTK[Alg]): Found[Alg[Option]]
    val foundAlgebra = ValDefBuilder
      .ofImplicitDef(
        "foundAlgebra",
        List(
          ValDefs
            .TypeParameterDefinition("Alg")
            .withTypeParameters(
              List(ValDefs.TypeParameterDefinition("G").withTypeParameters(List(ValDefs.TypeParameterDefinition("X"))))
            )
        )
      ) { typeParameters =>
        val alg = typeParameters.head

        (List(foundTK.applyTypeArgs(List(alg)).as_??), foundOf(alg.applyTypeArgs(List(option))))
      }
      .buildWith { (typeParameters, parameters) =>
        val alg = typeParameters.head
        val tk = parameters.head

        instance(Expr.quote(Expr.splice(valueOf(tk)) + " of option"), alg.applyTypeArgs(List(option)).as_??)
      }
    // implicit def foundIterable[F[X] <: Iterable[X]](implicit fk: FoundK[F]): Found[F[Boolean]]
    val foundIterable = ValDefBuilder
      .ofImplicitDef(
        "foundIterable",
        List(
          ValDefs
            .TypeParameterDefinition("F")
            .withTypeParameters(List(ValDefs.TypeParameterDefinition("X")))
            .withUpperBound(_ =>
              UntypedType.typeConstructor(UntypedType.fromTyped[Iterable[Int]](using IterableIntTypeEE))
            )
        )
      ) { typeParameters =>
        val f = typeParameters.head
        (List(foundK.applyTypeArgs(List(f)).as_??), foundOf(f.applyTypeArgs(List(boolean))))
      }
      .buildWith { (typeParameters, parameters) =>
        val f = typeParameters.head
        val fk = parameters.head
        instance(Expr.quote("iterable " + Expr.splice(valueOf(fk))), f.applyTypeArgs(List(boolean)).as_??)
      }
    // implicit def foundUpperBounded[A <: AnyVal](implicit a: Found[A]): Found[Option[A]]
    val foundUpperBounded = ValDefBuilder
      .ofImplicitDef(
        "foundUpperBounded",
        List(
          ValDefs.TypeParameterDefinition("A").withUpperBound(_ => UntypedType.fromTyped[AnyVal](using AnyValTypeEE))
        )
      ) { typeParameters =>
        val a = typeParameters.head
        (List(foundOf(a)), foundOf(option.applyTypeArgs(List(a))))
      }
      .buildWith { (typeParameters, parameters) =>
        val a = typeParameters.head
        val foundA = parameters.head

        instance(Expr.quote("upper bounded " + Expr.splice(valueOf(foundA))), option.applyTypeArgs(List(a)).as_??)
      }
    // implicit def foundLowerBounded[A >: Null](implicit a: Found[A]): Found[Vector[A]]
    val foundLowerBounded = ValDefBuilder
      .ofImplicitDef(
        "foundLowerBounded",
        List(ValDefs.TypeParameterDefinition("A").withLowerBound(_ => UntypedType.fromTyped[Null](using NullTypeEE)))
      ) { typeParameters =>
        val a = typeParameters.head
        (List(foundOf(a)), foundOf(vector.applyTypeArgs(List(a))))
      }
      .buildWith { (typeParameters, parameters) =>
        val a = typeParameters.head
        val foundA = parameters.head

        instance(Expr.quote("lower bounded " + Expr.splice(valueOf(foundA))), vector.applyTypeArgs(List(a)).as_??)
      }

    allOf(
      foundInt.map(_ => ()),
      foundString.map(_ => ()),
      foundKList.map(_ => ()),
      foundKTry.map(_ => ()),
      foundKVNumbers.map(_ => ()),
      foundTKService.map(_ => ()),
      foundApplied,
      foundIterable,
      foundBoundedConstructor,
      foundAlgebra,
      foundUpperBounded,
      foundLowerBounded
    ).use { _ =>
      val applied = summonedByMacroWhereExpanded[Found[List[Int]]]
      val algebra = summonedWhereExpanded[Found[Service[Option]]]
      val upper = summonedWhereExpanded[Found[Option[Int]]]
      val outsideUpper = summonedWhereExpanded[Found[Option[String]]]
      val lower = summonedByMacroWhereExpanded[Found[Vector[String]]]
      val outsideLower = summonedWhereExpanded[Found[Vector[Int]]]
      val iterable = summonedWhereExpanded[Found[List[Boolean]]]
      val outsideIterable = summonedWhereExpanded[Found[scala.util.Try[Boolean]]]
      val foundKOfTry = summonedWhereExpanded[FoundK[scala.util.Try]]
      val boundedConstructor = summonedWhereExpanded[Found[Numbers[Int]]]
      Expr.quote {
        Data.map(
          "type constructor parameter (found by a macro)" -> Data(Expr.splice(applied).value),
          "parameter taking a type constructor" -> Data(Expr.splice(algebra).value),
          "within the upper bound" -> Data(Expr.splice(upper).value),
          "outside of the upper bound" -> Data(Expr.splice(outsideUpper).value),
          "within the lower bound (found by a macro)" -> Data(Expr.splice(lower).value),
          "outside of the lower bound" -> Data(Expr.splice(outsideLower).value),
          "within the bound of a type constructor" -> Data(Expr.splice(iterable).value),
          "outside of the bound of a type constructor" -> Data(Expr.splice(outsideIterable).value),
          "instance for that type constructor" -> Data(Expr.splice(foundKOfTry).value),
          "type constructor with a bounded parameter" -> Data(Expr.splice(boundedConstructor).value)
        )
      }
    }
  }

  /** An implicit `def` with type and implicit parameters can be forward-declared and built in a [[ValDefsCache]] (also
    * a shared one, through `MLocal`), and is emitted by `toValDefs` together with the other cached definitions.
    */
  def testImplicitDefinitionsInCache: Expr[Data] = {
    import hearth.examples.implicitdefinitions.Found
    implicit val foundIntType: Type[Found[Int]] = FoundIntTypeEE
    implicit val foundListIntType: Type[Found[List[Int]]] = FoundListIntTypeEE

    val found = UntypedType.typeConstructor(UntypedType.fromTyped[Found[Int]])
    val list = UntypedType.typeConstructor(UntypedType.fromTyped[List[Int]](using ListIntTypeEE))
    // implicit def foundList[A](implicit a: Found[A]): Found[List[A]]
    val foundList = ValDefBuilder.ofImplicitDef("foundList", List(ValDefs.TypeParameterDefinition("A"))) {
      typeParameters =>
        val a = typeParameters.head
        (List(found.applyTypeArgs(List(a)).as_??), found.applyTypeArgs(List(list.applyTypeArgs(List(a)))).as_??)
    }
    val cacheLocal = ValDefsCache.mlocal
    val result = for {
      before <- cacheLocal.get.map(cache => (foundList.isDeclared(cache, "list"), foundList.isBuilt(cache, "list")))
      _ <- cacheLocal.forwardDeclare("list", foundList)
      declared <- cacheLocal.get.map(cache => (foundList.isDeclared(cache, "list"), foundList.isBuilt(cache, "list")))
      _ <- cacheLocal.buildCachedWith("list", foundList) { (typeParameters, parameters) =>
        val a = typeParameters.head
        val foundA = parameters.head
        val listA = list.applyTypeArgs(List(a)).as_??
        import listA.Underlying as ListA
        val description = Expr.quote("list of " + Expr.splice(valueOf(foundA)))
        Expr.quote(Found.instance[ListA](Expr.splice(description))).as_??(using Type.of[Found[ListA]])
      }
      built <- cacheLocal.get.map(cache => (foundList.isDeclared(cache, "list"), foundList.isBuilt(cache, "list")))
      _ <- cacheLocal.buildCachedWith("int", ValDefBuilder.ofVal[Found[Int]]("foundInt").asImplicit)(_ =>
        Expr.quote(Found.instance[Int]("int"))
      )
      cache <- cacheLocal.get
    } yield {
      val states = Expr(s"before: $before, declared: $declared, built: $built")
      cache.toValDefs.use { _ =>
        val listOfInt = summonedByMacroWhereExpanded[Found[List[Int]]]
        Expr.quote {
          Data.map(
            "(is declared, is built)" -> Data(Expr.splice(states)),
            "cached implicit def (found by a macro)" -> Data(Expr.splice(listOfInt).value)
          )
        }
      }
    }
    result.runToExprOrFail("testImplicitDefinitionsInCache")((_, errors) => errors.toVector.mkString("\n"))
  }

  /** `asImplicit` accepts only a builder fresh from `ofVal`/`ofLazy`/`ofDef0`: a `var` cannot be implicit, a `def` with
    * parameters would be an implicit conversion, and a mapped builder may have exposed the non-implicit definition.
    */
  def testAsImplicitRejectsOtherBuilders: Expr[Data] = {
    implicit val intType: Type[Int] = IntTypeEE
    def rejection(builder: => Any): Data =
      try Data(if (builder != null) "accepted" else "null")
      catch {
        case e: HearthRequirementError =>
          Data(if (e.getMessage.contains("ValDefBuilder.asImplicit")) "rejected" else e.getMessage)
      }
    Expr(
      Data.map(
        "ofVar" -> rejection(ValDefBuilder.ofVar[Int]("int").asImplicit),
        "ofDef1" -> rejection(ValDefBuilder.ofDef1[Int, Int]("int", "a").asImplicit),
        "mapped ofLazy" -> rejection(ValDefBuilder.ofLazy[Int]("int").map(identity).asImplicit),
        "ofLazy" -> rejection(ValDefBuilder.ofLazy[Int]("int").asImplicit)
      )
    )
  }

  // Expr.value / Expr.unapply

  def testExprValueInt(expr: Expr[Int]): Expr[Data] =
    Expr(Data(expr.value.fold("<none>")(_.toString)))

  def testExprValueString(expr: Expr[String]): Expr[Data] =
    Expr(Data(expr match {
      case Expr(value) => value
      case _           => "<none>"
    }))

  // semiEval

  def testSemiEvalOutcome[A: Type](expr: Expr[A]): Expr[Data] =
    Expr(expr.semiEval match {
      case success @ Right(_) => renderSemiEval(success)
      case Left(_)            => Data("<failed>")
    })

  def testSemiEvalApply[F: Type](function: Expr[F], args: VarArgs[Any]): Expr[Data] = {
    val evaluatedArgs = args.toList.map(_.semiEval)
    val failures = evaluatedArgs.collect { case Left(errors) => errors.toList }.flatten
    val result: Either[fp.data.NonEmptyVector[String], Any] =
      if (failures.nonEmpty) Left(fp.data.NonEmptyVector(failures.head, failures.tail*))
      else
        function.semiEval.flatMap { value =>
          val xs = evaluatedArgs.collect { case Right(arg) => arg }
          try
            Right(xs.length match {
              case 0 => value.asInstanceOf[() => Any]()
              case 1 => value.asInstanceOf[Any => Any](xs(0))
              case 2 => value.asInstanceOf[(Any, Any) => Any](xs(0), xs(1))
              case 3 => value.asInstanceOf[(Any, Any, Any) => Any](xs(0), xs(1), xs(2))
              case _ =>
                // Above arity 22 Scala 3 compiles lambdas to `scala.runtime.FunctionXXL`, whose only `apply` takes all
                // arguments as one array.
                val applyAll = value.getClass.getMethods
                  .find(m => m.getName == "apply" && m.getParameterTypes.toList == List(classOf[Array[Object]]))
                  .getOrElse(throw new NoSuchMethodException(s"apply(Object[]) on ${value.getClass.getName}"))
                val argArray: Array[Object] = xs.map(_.asInstanceOf[Object]).toArray
                applyAll.invoke(value, argArray)
            })
          catch {
            // A lambda body is only evaluated when the function is applied, so its failures surface here.
            case e: Exception =>
              val cause = Iterator.iterate(e: Throwable)(_.getCause).takeWhile(_ != null).toList.last
              Left(fp.data.NonEmptyVector(s"<threw on apply: ${cause.getClass.getSimpleName}: ${cause.getMessage}>"))
          }
        }
    Expr(renderSemiEval(result))
  }

  def testSemiEvalPartialFunction[F: Type](pf: Expr[F], matching: Expr[Any], notMatching: Expr[Any]): Expr[Data] = {
    def describe(attempt: => Any): Data =
      try {
        val value = attempt
        Data(if (value == null) "null" else value.toString)
      } catch {
        case e: Exception =>
          val cause = Iterator.iterate(e: Throwable)(_.getCause).takeWhile(_ != null).toList.last
          Data(s"<threw: ${cause.getClass.getSimpleName}: ${removeAnsiColors(String.valueOf(cause.getMessage))}>")
      }
    val result = (pf.semiEval, matching.semiEval, notMatching.semiEval) match {
      case (Right(value: PartialFunction[Any, Any] @unchecked), Right(defined), Right(undefined))
          if value.isInstanceOf[PartialFunction[?, ?]] =>
        Data.map(
          "isDefinedAt(matching)" -> describe(value.isDefinedAt(defined)),
          "isDefinedAt(notMatching)" -> describe(value.isDefinedAt(undefined)),
          "apply(matching)" -> describe(value(defined)),
          "applyOrElse(notMatching, default)" -> describe(value.applyOrElse(undefined, (_: Any) => "<default>")),
          "lift(notMatching)" -> describe(value.lift(undefined))
        )
      case (Right(value), _, _) => Data(s"<not a PartialFunction: ${value.getClass.getName}>")
      case (Left(errors), _, _) => Data.list(errors.toList.map(error => Data(removeAnsiColors(error)))*)
    }
    Expr(result)
  }

  def testSemiEvalDefaultValues[A: Type]: Expr[Data] = {
    implicit val stringType: Type[String] = StringTypeEE
    val defaults = CaseClass.parse[A].toOption.toList.flatMap { caseClass =>
      caseClass.primaryConstructor.parameters.flatten.toList.collect {
        case (name, param) if param.hasDefault =>
          name -> (param.defaultValue match {
            case Some(defaultMethod) =>
              defaultMethod.fold(
                onInstance = _ => Expr("<instance is not needed>").as_??,
                onTypes = _ => Map.empty,
                onValues = _ => Map.empty
              ) match {
                case Right(default) => renderSemiEval(default.value.semiEval)
                case Left(error)    => Data(error)
              }
            case None => Data("<default missing>")
          })
      }
    }
    Expr(Data.map(defaults*))
  }

  /** Evaluates `f(a)`, built from the two arguments, as a macro builds an application of a function it was given. */
  def testSemiEvalApplication(f: Expr[Int => String], a: Expr[Int]): Expr[Data] = {
    implicit val stringType: Type[String] = StringTypeEE
    Expr(renderSemiEval(Expr.quote(Expr.splice(f).apply(Expr.splice(a))).semiEval))
  }

  def testSemiEvalWithOverride[A: Type](mode: Expr[String], expr: Expr[A]): Expr[Data] = {
    implicit val stringType: Type[String] = StringTypeEE
    val noOverride: Existential[EvalOverride] = {
      implicit val anyType: Type[Any] = AnyTypeEE
      Existential[EvalOverride, Any](EvalOverride.none[Any])
    }
    val stringOverride: EvalOverride[String] = mode.value match {
      case Some("replace") => EvalOverride[String](_ => Right("OVERRIDDEN"))
      case Some("fail")    => EvalOverride[String](_ => Left("strings are forbidden"))
      case _               => EvalOverride.none[String]
    }
    val overrides: UntypedType => Existential[EvalOverride] = { tpe =>
      if (tpe =:= UntypedType.fromTyped[String]) Existential[EvalOverride, String](stringOverride)
      else noOverride
    }
    Expr(renderSemiEval(expr.semiEval(overrides)))
  }

  // semiQuote

  private def semiQuotedAtRuntime[A: Type](result: Either[String, Expr[A]]): Expr[Data] = result match {
    case Right(quoted) => Expr.quote(Data(hearth.examples.exprsedge.RuntimeShow.show(Expr.splice(quoted))))
    case Left(error)   => Expr(Data(s"<failed: ${removeAnsiColors(error)}>"))
  }

  def testSemiQuoteBuiltInsAndStructures: Expr[Data] = {
    implicit val longType: Type[Long] = LongTypeEE
    implicit val byteType: Type[Byte] = ByteTypeEE
    implicit val shortType: Type[Short] = ShortTypeEE
    implicit val floatType: Type[Float] = FloatTypeEE
    implicit val charType: Type[Char] = CharTypeEE
    implicit val unitType: Type[Unit] = UnitTypeEE
    implicit val stringType: Type[String] = StringTypeEE
    implicit val dataType: Type[Data] = DataTypeEE
    implicit val bigIntType: Type[BigInt] = BigIntTypeEE
    implicit val bigDecimalType: Type[BigDecimal] = BigDecimalTypeEE
    implicit val listStringType: Type[List[String]] = ListStringTypeEE
    implicit val optionIntType: Type[Option[Int]] = OptionIntTypeEE
    implicit val setIntType: Type[Set[Int]] = SetIntTypeEE
    implicit val mapStringIntType: Type[Map[String, Int]] = MapStringIntTypeEE
    implicit val eitherType: Type[Either[String, Int]] = EitherStringIntTypeEE
    implicit val boxType: Type[hearth.examples.exprsedge.Box[Int]] = BoxIntTypeEE
    implicit val withCollectionsType: Type[hearth.examples.exprsedge.WithCollections] = WithCollectionsTypeEE
    implicit val withSealedFieldType: Type[hearth.examples.exprsedge.WithSealedField] = WithSealedFieldTypeEE
    implicit val arithType: Type[hearth.examples.exprsedge.Arith] = ArithTypeEE
    dataMapOf(
      List(
        "Long" -> semiQuotedAtRuntime(Expr.semiQuote(Long.MinValue)),
        "Byte" -> semiQuotedAtRuntime(Expr.semiQuote(Byte.MinValue)),
        "Short" -> semiQuotedAtRuntime(Expr.semiQuote(Short.MinValue)),
        "Float" -> semiQuotedAtRuntime(Expr.semiQuote(1.5f)),
        "Char" -> semiQuotedAtRuntime(Expr.semiQuote('\n')),
        "Unit" -> semiQuotedAtRuntime(Expr.semiQuote(())),
        "String with escapes" -> semiQuotedAtRuntime(Expr.semiQuote("q\"n\nt\tuéb\\")),
        "BigInt" -> semiQuotedAtRuntime(Expr.semiQuote(BigInt("123456789012345678901234567890"))),
        "BigDecimal" -> semiQuotedAtRuntime(Expr.semiQuote(BigDecimal("-3.14159265358979323846"))),
        "Data" -> semiQuotedAtRuntime(
          Expr.semiQuote(Data.map("list" -> Data.list(Data(1), Data("a")), "flag" -> Data(true)))
        ),
        "empty List" -> semiQuotedAtRuntime(Expr.semiQuote(List.empty[String])),
        "None" -> semiQuotedAtRuntime(Expr.semiQuote(Option.empty[Int])),
        "Set" -> semiQuotedAtRuntime(Expr.semiQuote(Set(1, 2))),
        "Map" -> semiQuotedAtRuntime(Expr.semiQuote(Map("a" -> 1))),
        "Left" -> semiQuotedAtRuntime(Expr.semiQuote[Either[String, Int]](Left("error"))),
        "generic case class" -> semiQuotedAtRuntime(Expr.semiQuote(hearth.examples.exprsedge.Box(1))),
        "case class with collection fields" -> semiQuotedAtRuntime(
          Expr.semiQuote(hearth.examples.exprsedge.WithCollections(List("a", "b"), Some(1)))
        ),
        "case class with sealed field" -> semiQuotedAtRuntime(
          Expr.semiQuote(
            hearth.examples.exprsedge.WithSealedField("label", hearth.examples.expr_codecs.Shape.Origin)
          )
        ),
        "recursive sealed hierarchy" -> semiQuotedAtRuntime(
          Expr.semiQuote[hearth.examples.exprsedge.Arith](
            hearth.examples.exprsedge.Arith.Add(
              hearth.examples.exprsedge.Arith.Lit(1),
              hearth.examples.exprsedge.Arith.Add(
                hearth.examples.exprsedge.Arith.Lit(2),
                hearth.examples.exprsedge.Arith.Lit(3)
              )
            )
          )
        )
      )
    )
  }

  def testSemiQuoteWithFailingOverride: Expr[Data] = {
    implicit val stringType: Type[String] = StringTypeEE
    implicit val serverConfigType: Type[hearth.examples.expr_codecs.ServerConfig] = ServerConfigTypeEE
    val noOverride: Existential[QuoteOverride] = {
      implicit val anyType: Type[Any] = AnyTypeEE
      Existential[QuoteOverride, Any](QuoteOverride.none[Any])
    }
    val overrides: UntypedType => Existential[QuoteOverride] = { tpe =>
      if (tpe =:= UntypedType.fromTyped[String])
        Existential[QuoteOverride, String](QuoteOverride[String](_ => Left("strings are forbidden")))
      else noOverride
    }
    dataMapOf(
      List(
        "direct" -> semiQuotedAtRuntime(Expr.semiQuote("hello", overrides)),
        "nested" -> semiQuotedAtRuntime(
          Expr.semiQuote(hearth.examples.expr_codecs.ServerConfig("localhost", 8080), overrides)
        ),
        "not overridden" -> {
          implicit val intType: Type[Int] = IntTypeEE
          semiQuotedAtRuntime(Expr.semiQuote(42, overrides))
        }
      )
    )
  }

  // built-in ExprCodecs

  private def shownAtRuntime(expr: Expr[Any]): Expr[String] =
    Expr.quote(hearth.examples.exprsedge.RuntimeShow.show(Expr.splice(expr)))

  private def codecRoundtrip[A: ExprCodec](value: A): Expr[Data] = {
    val encoded = Expr(value)
    val decoded = Expr(Expr.unapply(encoded).fold("<not decoded>")(RuntimeShow.show))
    // Only the runtime value of the encoded tree is rendered, so it can be spliced as `Any` without a `Type[A]`.
    decodedAndRuntime(decoded, shownAtRuntime(encoded.asInstanceOf[Expr[Any]]))
  }

  private def decodedAndRuntime(decoded: Expr[String], runtime: Expr[String]): Expr[Data] =
    Expr.quote(
      Data.map(
        "decoded" -> Data(Expr.splice(decoded)),
        "runtime" -> Data(Expr.splice(runtime))
      )
    )

  def testBuiltInCodecEdgeCases: Expr[Data] = {
    implicit val intType: Type[Int] = IntTypeEE
    implicit val stringType: Type[String] = StringTypeEE
    implicit val optionIntType: Type[Option[Int]] = OptionIntTypeEE
    implicit val listIntType: Type[List[Int]] = ListIntTypeEE
    implicit val eitherType: Type[Either[String, Int]] = EitherStringIntTypeEE
    dataMapOf(
      List(
        "Int.MinValue" -> codecRoundtrip(Int.MinValue),
        "Long.MinValue" -> codecRoundtrip(Long.MinValue),
        "Byte.MinValue" -> codecRoundtrip(Byte.MinValue),
        "Short.MinValue" -> codecRoundtrip(Short.MinValue),
        "negative Float" -> codecRoundtrip(-1.5f),
        "negative Double" -> codecRoundtrip(-1.5),
        "Double.NaN" -> codecRoundtrip(Double.NaN),
        "Char newline" -> codecRoundtrip('\n'),
        "Char quote" -> codecRoundtrip('\''),
        "String with escapes" -> codecRoundtrip("q\"n\nt\tuéb\\"),
        "empty String" -> codecRoundtrip(""),
        "Class[String]" -> codecRoundtrip(classOf[String]),
        "ClassTag[String]" -> codecRoundtrip(scala.reflect.classTag[String]),
        "huge BigInt" -> codecRoundtrip(BigInt("-123456789012345678901234567890")),
        "precise BigDecimal" -> codecRoundtrip(BigDecimal("3.14159265358979323846")),
        "empty Array" -> codecRoundtrip(Array.empty[Int]),
        "Array of 3" -> codecRoundtrip(Array(1, 2, 3)),
        "Seq of 3" -> codecRoundtrip(Seq(1, 2, 3)),
        "empty Seq" -> codecRoundtrip(Seq.empty[Int]),
        "empty List" -> codecRoundtrip(List.empty[Int]),
        "empty Vector" -> codecRoundtrip(Vector.empty[Int]),
        "empty Set" -> codecRoundtrip(Set.empty[Int]),
        "empty Map" -> codecRoundtrip(Map.empty[Int, Int]),
        "None as Option" -> codecRoundtrip(Option.empty[Int]),
        "Right as Either" -> codecRoundtrip[Either[Int, Int]](Right(2)),
        "List of Options" -> codecRoundtrip(List[Option[Int]](Some(1), None)),
        "Map of Lists" -> codecRoundtrip(Map[String, List[Int]]("a" -> List(1, 2))),
        "Either of List" -> codecRoundtrip[Either[String, List[Int]]](Right(List(1))),
        "Option of Either" -> codecRoundtrip[Option[Either[String, Int]]](Some(Left("x")))
      )
    )
  }

  def testDataCodecRoundtrips: Expr[Data] =
    dataMapOf(
      List(
        "null" -> codecRoundtrip(Data()),
        "Int" -> codecRoundtrip(Data(1)),
        "Long" -> codecRoundtrip(Data(2L)),
        "Float" -> codecRoundtrip(Data(1.5f)),
        "Double" -> codecRoundtrip(Data(2.5)),
        "Boolean" -> codecRoundtrip(Data(true)),
        "String" -> codecRoundtrip(Data("text")),
        "list" -> codecRoundtrip(Data.list(Data(1), Data("a"))),
        "map" -> codecRoundtrip(Data.map("k" -> Data(1), "nested" -> Data.map("x" -> Data(false)))),
        "map with 6 keys" -> codecRoundtrip(
          Data.map("f" -> Data(1), "e" -> Data(2), "d" -> Data(3), "c" -> Data(4), "b" -> Data(5), "a" -> Data(6))
        )
      )
    )

  // ExprCodec.derived

  def testExprCodecDerivedAtRuntime[A: Type](expr: Expr[A]): Expr[Data] = {
    val codec: ExprCodec[A] = ExprCodec.derived[A]
    codec.fromExpr(expr) match {
      case Some(value) =>
        val decoded = Expr(RuntimeShow.show(value))
        val reLifted = codec.toExpr(value)
        Expr.quote(
          Data.map(
            "decoded" -> Data(Expr.splice(decoded)),
            "reLifted" -> Data(hearth.examples.exprsedge.RuntimeShow.show(Expr.splice(reLifted)))
          )
        )
      case None => Expr(Data.map("decoded" -> Data("<none>")))
    }
  }

  def testSemiQuoteRoundTripAtRuntime[A: Type](expr: Expr[A]): Expr[Data] =
    Expr.semiEval(expr) match {
      case Right(value) =>
        val decoded = Expr(RuntimeShow.show(value))
        val reLifted = Expr.semiQuote(value) match {
          case Right(quoted) => Expr.quote(hearth.examples.exprsedge.RuntimeShow.show(Expr.splice(quoted)))
          case Left(error)   => Expr(s"<failed: ${removeAnsiColors(error)}>")
        }
        Expr.quote(Data.map("decoded" -> Data(Expr.splice(decoded)), "reLifted" -> Data(Expr.splice(reLifted))))
      case Left(errors) => Expr(Data.map("decoded" -> Data(s"<failed: ${errors.toList.mkString(", ")}>")))
    }

  // Expr.singletonOf

  def testSingletonOfAtRuntime[A: Type]: Expr[Data] =
    Expr.singletonOf[A] match {
      case Some(singleton) => Expr.quote(Data(Expr.splice(singleton).toString))
      case None            => Expr(Data("<none>"))
    }

  // VarArgs

  def testVarArgsConversions[A: Type](args: VarArgs[A]): Expr[Data] =
    Expr(
      Data.map(
        "toIterable" -> Data(args.toIterable.size),
        "toSeq" -> Data(args.toSeq.size),
        "toList" -> Data(args.toList.size),
        "toVector" -> Data(args.toVector.size),
        "to(List)" -> Data(args.to(List).size),
        "toIterableOption" -> Data(args.toIterableOption.fold("<None>")(elements => s"Some(${elements.size})"))
      )
    )

  // FreshName

  def testFreshNames[A: Type](expr: Expr[A]): Expr[Data] = {
    def prefixOf(freshName: FreshName): Expr[Data] =
      ValDefs.createVal(expr, freshName).use { (ref: Expr[A]) =>
        val prefix = Expr(ref.plainPrint.takeWhile(_ != '$'))
        Expr.quote(Data(Expr.splice(prefix) + ":" + Expr.splice(ref).toString))
      }
    dataMapOf(
      List(
        "FromType" -> prefixOf(FreshName.FromType),
        "FromExpr" -> prefixOf(FreshName.FromExpr),
        "FromPrefix" -> prefixOf(FreshName.FromPrefix("custom")),
        "String" -> prefixOf("implicitly")
      )
    )
  }

  // MatchCase

  def testMatchCaseEqValueAgainst[A: Type](expr: Expr[A], expected: Expr[A]): Expr[String] = {
    implicit val stringType: Type[String] = StringTypeEE
    expr.matchOn[String](
      MatchCase.eqValue[A](expected, "matched").map(_ => Expr("matched!")),
      MatchCase.typeMatch[A]("other").map { other =>
        Expr.quote("other: " + Expr.splice(other).toString)
      }
    )
  }

  def testMatchCaseTypeTestMatch[A: Type, B: Type](expr: Expr[A]): Expr[String] = {
    implicit val stringType: Type[String] = StringTypeEE
    try
      expr.matchOn[String](
        MatchCase.typeTestMatch[A, B]("narrowed").map { narrowed =>
          Expr.quote("narrowed: " + Expr.splice(narrowed).toString)
        },
        MatchCase.typeMatch[A]("other").map(_ => Expr("other"))
      )
    catch {
      case _: AssertionError => Expr("<AssertionError>")
    }
  }

  def testDirectStyleWithoutRunSafe: Expr[Data] = {
    def outcome(thunk: => Any): Expr[Data] =
      try {
        val _ = thunk
        Expr(Data("<no error>"))
      } catch {
        case _: AssertionError => Expr(Data("<AssertionError>"))
      }
    val valDefs: Expr[Int] = fp.DirectStyle[ValDefs].scoped(_ => Expr(1)).close
    dataMapOf(
      List(
        "MatchCase" -> outcome {
          import MatchCase.unsafe.*
          fp.DirectStyle[MatchCase].scoped(_ => Expr(1))
        },
        "ValDefBuilder" -> outcome {
          import ValDefBuilder.unsafe.*
          fp.DirectStyle[ValDefBuilder[Expr[Int], Int, *]].scoped(_ => Expr(1))
        },
        "LambdaBuilder" -> outcome {
          import LambdaBuilder.unsafe.*
          fp.DirectStyle[LambdaBuilder[Int => *, *]].scoped(_ => Expr(1))
        },
        "ValDefs" -> Expr.quote(Data(Expr.splice(valDefs)))
      )
    )
  }

  // ValDefs

  def testValDefsEvaluationCount(kind: Expr[String], effect: Expr[Int], useIt: Expr[Boolean]): Expr[Int] = {
    implicit val intType: Type[Int] = IntTypeEE
    def body(x: Expr[Int]): Expr[Int] = Expr.quote(if (Expr.splice(useIt)) Expr.splice(x) + Expr.splice(x) else 0)
    kind.value match {
      case Some("val")  => ValDefs.createVal(effect, "x").use(body)
      case Some("lazy") => ValDefs.createLazy(effect, "x").use(body)
      case Some("def")  => ValDefs.createDef(effect, "x").use(body)
      case other        => Environment.reportErrorAndAbort(s"Unknown definition kind: $other")
    }
  }

  def testValDefsSamePrefixDoNotClash: Expr[Int] = {
    implicit val intType: Type[Int] = IntTypeEE
    ValDefs
      .createVal(Expr(1), "a")
      .tuple(ValDefs.createVal(Expr(2), "a"))
      .tuple(ValDefs.createLazy(Expr(3), "a"))
      .use { case ((first, second), third) =>
        Expr.quote(Expr.splice(first) * 100 + Expr.splice(second) * 10 + Expr.splice(third))
      }
  }

  // ValDefBuilder

  def testValDefBuilderRecursiveDef(n: Expr[Int]): Expr[Int] = {
    implicit val intType: Type[Int] = IntTypeEE
    ValDefBuilder
      .ofDef1[Int, Int]("factorial", "n")
      .buildWith { case (self, k) =>
        Expr.quote {
          if (Expr.splice(k) <= 1) 1
          else Expr.splice(k) * Expr.splice(self(Expr.quote(Expr.splice(k) - 1)))
        }
      }
      .use(factorial => factorial(n))
  }

  def testValDefBuilderMixedTypes: Expr[String] = {
    implicit val intType: Type[Int] = IntTypeEE
    implicit val stringType: Type[String] = StringTypeEE
    implicit val booleanType: Type[Boolean] = BooleanTypeEE
    ValDefBuilder
      .ofDef3[String, Int, Boolean, String]("render", "s", "n", "upper")
      .buildWith { case (_, (s, n, upper)) =>
        Expr.quote {
          val repeated = Expr.splice(s) * Expr.splice(n)
          if (Expr.splice(upper)) repeated.toUpperCase else repeated
        }
      }
      .use(render => render(Expr("ab"), Expr(2), Expr(true)))
  }

  // ValDefsCache

  def testValDefsCacheMutualRecursion(n: Expr[Int]): Expr[Data] = {
    implicit val intType: Type[Int] = IntTypeEE
    implicit val booleanType: Type[Boolean] = BooleanTypeEE
    implicit val stringType: Type[String] = StringTypeEE

    val evenBuilder = ValDefBuilder.ofDef1[Int, Boolean]("isEven", "n")
    val oddBuilder = ValDefBuilder.ofDef1[Int, Boolean]("isOdd", "n")

    var cache = ValDefsCache.empty
    val visibleBeforeDeclare = cache.get1Ary[Int, Boolean]("even").isDefined
    cache = evenBuilder.forwardDeclare(cache, "even")
    cache = oddBuilder.forwardDeclare(cache, "odd")
    val visibleAfterDeclare = cache.get1Ary[Int, Boolean]("even").isDefined
    val builtAfterDeclare = evenBuilder.isBuilt(cache, "even")

    val callEven = cache.get1Ary[Int, Boolean]("even").get
    val callOdd = cache.get1Ary[Int, Boolean]("odd").get

    cache = evenBuilder.buildCachedWith(cache, "even") { case (_, k) =>
      Expr.quote(if (Expr.splice(k) == 0) true else Expr.splice(callOdd(Expr.quote(Expr.splice(k) - 1))))
    }
    cache = oddBuilder.buildCachedWith(cache, "odd") { case (_, k) =>
      Expr.quote(if (Expr.splice(k) == 0) false else Expr.splice(callEven(Expr.quote(Expr.splice(k) - 1))))
    }

    val flags = Data.map(
      "visible before forwardDeclare" -> Data(visibleBeforeDeclare),
      "visible after forwardDeclare" -> Data(visibleAfterDeclare),
      "isBuilt after forwardDeclare" -> Data(builtAfterDeclare),
      "isBuilt after buildCachedWith" -> Data(evenBuilder.isBuilt(cache, "even")),
      "missing key" -> Data(cache.get1Ary[Int, Boolean]("missing").isDefined),
      "wrong parameter type" -> Data(cache.get1Ary[String, Boolean]("even").isDefined),
      "wrong return type" -> Data(cache.get1Ary[Int, Int]("even").isDefined),
      "wrong arity" -> Data(cache.get2Ary[Int, Int, Boolean]("even").isDefined)
    )
    val flagsExpr = Expr(flags)

    cache.toValDefs.use { _ =>
      Expr.quote {
        Data.map(
          "isEven(n)" -> Data(Expr.splice(callEven(n))),
          "isOdd(n)" -> Data(Expr.splice(callOdd(n))),
          "flags" -> Expr.splice(flagsExpr)
        )
      }
    }
  }

  /** Which of the cached definitions are emitted when the expression calls only `keptDef` (which calls `keptHelper`),
    * and its result.
    */
  def testUnreferencedCachedDefinitions(n: Expr[Int]): Expr[Data] = {
    implicit val intType: Type[Int] = IntTypeEE
    implicit val dataType: Type[Data] = DataTypeEE

    var cache = ValDefsCache.empty
    cache = ValDefBuilder.ofDef1[Int, Int]("keptHelper", "x").buildCachedWith(cache, "keptHelper") { case (_, x) =>
      Expr.quote(Expr.splice(x) * 2)
    }
    val keptHelper = cache.get1Ary[Int, Int]("keptHelper").get
    cache = ValDefBuilder.ofDef1[Int, Int]("keptDef", "x").buildCachedWith(cache, "keptDef") { case (_, x) =>
      keptHelper(Expr.quote(Expr.splice(x) + 1))
    }
    cache = ValDefBuilder.ofDef1[Int, Int]("droppedHelper", "x").buildCachedWith(cache, "droppedHelper") {
      case (_, x) => x
    }
    val droppedHelper = cache.get1Ary[Int, Int]("droppedHelper").get
    cache = ValDefBuilder.ofDef1[Int, Int]("droppedDef", "x").buildCachedWith(cache, "droppedDef") { case (_, x) =>
      droppedHelper(x)
    }
    cache = ValDefBuilder.ofLazy[Int]("droppedLazy").buildCachedWith(cache, "droppedLazy")(_ => Expr(1))
    val keptDef = cache.get1Ary[Int, Int]("keptDef").get

    val result = cache.toValDefs.use(_ => keptDef(n))
    val code = result.plainPrint
    val names = List("keptHelper", "keptDef", "droppedHelper", "droppedDef", "droppedLazy")
    val emitted = Expr(Data.list(names.filter(code.contains).map(Data(_))*))
    Expr.quote(Data.map("result" -> Data(Expr.splice(result)), "emitted" -> Expr.splice(emitted)))
  }

  def testValDefsCacheMLocal: Expr[Data] = {
    implicit val intType: Type[Int] = IntTypeEE

    val defBuilder = ValDefBuilder.ofDef1[Int, Int]("times10", "a")
    def times10(a: Expr[Int]): Expr[Int] = Expr.quote(Expr.splice(a) * 10)

    val cacheLocal = ValDefsCache.mlocal
    val program = for {
      _ <- cacheLocal.forwardDeclare("defKey", defBuilder)
      declared <- cacheLocal.get1Ary[Int, Int]("defKey")
      _ <- cacheLocal.buildCachedWith("defKey", defBuilder) { case (_, a) => times10(a) }
      call <- cacheLocal.get1Ary[Int, Int]("defKey")
      cache <- cacheLocal.get
    } yield (declared.isDefined, cache.toValDefs.use(_ => call.fold(Expr(0))(_(Expr(2)))))

    val (declaredVisible, result) = program.unsafe.runSync._2.fold(errors => throw errors.head, identity)

    val duplicateLocal = ValDefsCache.mlocal
    val duplicateBuild = for {
      _ <- duplicateLocal.buildCachedWith("defKey", defBuilder) { case (_, a) => times10(a) }
      _ <- duplicateLocal.buildCachedWith("defKey", defBuilder) { case (_, a) => times10(a) }
    } yield ()
    val duplicateOutcome = duplicateBuild.unsafe.runSync._2 match {
      case Left(errors) => errors.head.getClass.getSimpleName
      case Right(_)     => "<no error>"
    }

    dataMapOf(
      List(
        "visible after forwardDeclare" -> Expr(Data(declaredVisible)),
        "result" -> Expr.quote(Data(Expr.splice(result))),
        "building the same key twice" -> Expr(Data(duplicateOutcome))
      )
    )
  }

  // LambdaBuilder

  def testLambdaBuilderMixedTypes: Expr[String] = {
    implicit val intType: Type[Int] = IntTypeEE
    implicit val stringType: Type[String] = StringTypeEE
    val lambda: Expr[(String, Int) => String] = LambdaBuilder
      .of2[String, Int]("s", "n")
      .buildWith { case (s, n) => Expr.quote(Expr.splice(s) * Expr.splice(n)) }
    Expr.quote(Expr.splice(lambda)("ab", 3))
  }
}
