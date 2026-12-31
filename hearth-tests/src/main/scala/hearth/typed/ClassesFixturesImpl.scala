package hearth
package typed

import hearth.data.Data
import hearth.fp.data.NonEmptyVector
import hearth.fp.effect.MIO
import hearth.fp.syntax.*

@CrossMacroBundle
trait ClassesFixturesImpl { this: MacroCommons =>

  def testClass[A: Type](excluding: VarArgs[String]): Expr[Data] = {
    val excluded = excluding.toIterable.map {
      case Expr(excluding) => excluding
      case unmatched       =>
        Environment.reportErrorAndAbort(
          s"Excluded methods names must be a sequence of strings literals, got ${unmatched.prettyPrint}"
        )
    }.toSet

    val clazz = Class[A]

    val common = Data.map(
      "constructors" -> Data(clazz.constructors.map(renderConstructor(_))),
      "methods" -> Data(clazz.methods.filterNot(m => excluded(m.name)).sortBy(_.name).map(renderMethod(_)))
    )
    val asCaseClass = clazz.asCaseClass
      .map(cc =>
        Data.map(
          "primaryConstructor" -> renderConstructor(cc.primaryConstructor),
          "nonPrimaryConstructors" -> Data(cc.nonPrimaryConstructors.map(renderConstructor(_))),
          "caseFields" -> Data(cc.caseFields.map(renderMethod(_)))
        )
      )
      .getOrElse(Data("<no case class>"))
    val asEnum = clazz.asEnum
      .map(e =>
        Data.map(
          "directChildren" -> Data(
            e.directChildren
              .map { case (name, child) => s"$name: ${child.Underlying.plainPrint}" }
              .mkString("(", ", ", ")")
          ),
          "exhaustiveChildren" -> Data(
            e.exhaustiveChildren.fold("<no exhaustive children>")(
              _.toList
                .map { case (name, child) =>
                  s"$name: ${child.Underlying.plainPrint}"
                }
                .mkString("(", ", ", ")")
            )
          )
        )
      )
      .getOrElse(Data("<no enum>"))
    val asSingleton = clazz.asSingleton
      .map(s => Data.map("singletonExpr" -> Data(s.singletonExpr.plainPrint)))
      .getOrElse(Data("<no singleton>"))
    val asNamedTuple = clazz.asNamedTuple
      .map(nt =>
        Data.map(
          "fields" -> Data(nt.fields.map { case (name, tpe) => s"$name: ${tpe.plainPrint}" }.mkString("(", ", ", ")"))
        )
      )
      .getOrElse(Data("<no named tuple>"))
    val asJavaBean = clazz.asJavaBean
      .map(jb =>
        Data.map(
          "defaultConstructor" -> renderConstructor(jb.defaultConstructor)
        )
      )
      .getOrElse(Data("<no java bean>"))

    Expr(
      Data.map(
        "commons" -> common,
        "asSingleton" -> asSingleton,
        "asNamedTuple" -> asNamedTuple,
        "asCaseClass" -> asCaseClass,
        "asEnum" -> asEnum,
        "asJavaBean" -> asJavaBean
      )
    )
  }

  private def renderConstructor[A](constructor: Method): Data =
    renderParameters(constructor.totalParameters)

  private def renderMethod[A](method: Method): Data = Data.map(
    "name" -> Data(method.name),
    "parameters" -> renderParameters(method.totalParameters)
  )

  private def renderParameters[A](parameters: Parameters): Data =
    Data(
      parameters
        .map(params =>
          params.view.map { case (name, param) => s"$name: ${param.tpe.plainPrint}" }.mkString("(", ", ", ")")
        )
        .mkString
    )

  /** The type-name prefix (`Type.prettyPrint[A]`) of each reason is stripped, as it is printed differently on Scala 2
    * and Scala 3.
    */
  def testClassViewParseReasons[A: Type]: Expr[Data] = {
    val prefix = removeAnsiColors(Type.prettyPrint[A]) + " "
    def reasonOf[V](result: ClassViewResult[V]): Data = result match {
      case ClassViewResult.Compatible(_)     => Data("<compatible>")
      case ClassViewResult.Incompatible(why) =>
        val cleaned = removeAnsiColors(why)
        Data(if (cleaned.startsWith(prefix)) cleaned.drop(prefix.length) else cleaned)
    }
    Expr(
      Data.map(
        "asSingleton" -> reasonOf(SingletonValue.parse[A]),
        "asNamedTuple" -> reasonOf(NamedTuple.parse[A]),
        "asCaseClass" -> reasonOf(CaseClass.parse[A]),
        "asEnum" -> reasonOf(Enum.parse[A]),
        "asJavaBean" -> reasonOf(JavaBean.parse[A]),
        // Class.parse is the most general view and is always Compatible.
        "asClass" -> reasonOf(Class.parse[A])
      )
    )
  }

  private val booleanType: Type[Boolean] = Type.of[Boolean]
  private val intType: Type[Int] = Type.of[Int]
  private val stringType: Type[String] = Type.of[String]
  private val productType: Type[Product] = Type.of[Product]

  def testCaseClassConstructAndParConstruct[A: Type]: Expr[String] = Expr {
    CaseClass.parse[A].toOption.fold("<no case class>") { caseClass =>
      val makeArgument: Parameter => MIO[Expr_??] = field => {
        import field.tpe.Underlying as FieldType
        implicit val IntType: Type[Int] = intType
        implicit val StringType: Type[String] = stringType
        if (FieldType <:< Type[Int]) MIO.pure(Expr(0).as_??)
        else if (FieldType <:< Type[String]) MIO.pure(Expr(field.name).as_??)
        else MIO.fail(new Exception(s"Field $field.name has wrong type: ${field.tpe.plainPrint}"))
      }
      val sequential = caseClass.construct(makeArgument).map { result =>
        result.fold("<failed to construct sequentail>")(_.plainPrint)
      }
      val parallel = caseClass.parConstruct(makeArgument).map { result =>
        result.fold("<failed to construct parallel>")(_.plainPrint)
      }
      sequential
        .parMap2(parallel) { (sequential, parallel) =>
          s"sequential: $sequential, parallel: $parallel"
        }
        .unsafe
        .runSync
        ._2
        .fold(errors => s"<failed to construct: ${errors.mkString(", ")}>", identity)
    }
  }

  def testSingletonExpr[A: Type]: Expr[String] = Expr {
    SingletonValue.parse[A].toOption.fold("<no singleton>") { singleton =>
      s"singletonExpr: ${singleton.singletonExpr.plainPrint}"
    }
  }

  def testCaseClassCaseFieldValuesAt[A: Type](expr: Expr[A]): Expr[String] = Expr {
    CaseClass.parse[A].toOption.fold("<no case class>") { caseClass =>
      caseClass
        .caseFieldValuesAt(expr)
        .toList
        .sortBy(_._1)
        .map { case (name, value) =>
          s"$name: ${value.plainPrint}"
        }
        .mkString("(", ", ", ")")
    }
  }

  /** The names of the case fields available at the call site, in the order `caseFieldValuesAt` returns them. */
  def testCaseClassCaseFieldNamesInOrder[A: Type](expr: Expr[A]): Expr[String] = Expr {
    CaseClass.parse[A].toOption.fold("<no case class>") { caseClass =>
      caseClass.caseFieldValuesAt(expr, visibility = AtCallSite).keys.mkString("(", ", ", ")")
    }
  }

  /** The names of the case fields, in order. */
  def testCaseClassCaseFieldNames[A: Type]: Expr[String] = Expr(
    CaseClass.parse[A].toOption.fold("<no case class>")(_.caseFields.map(_.name).mkString("(", ", ", ")"))
  )

  /** The methods of `A` that claim to be a case field or a constructor argument, with those flags. */
  def testCaseFieldAndConstructorArgumentFlags[A: Type]: Expr[Data] = Expr(
    Data(
      Type[A].methods
        .filter(m => m.isCaseField || m.isConstructorArgument || m.asUntyped.constructorArgumentIndex.isDefined)
        .map { m =>
          Data.map(
            "name" -> Data(m.name),
            "isCaseField" -> Data(m.isCaseField),
            "isConstructorArgument" -> Data(m.isConstructorArgument),
            "constructorArgumentIndex" -> Data(m.asUntyped.constructorArgumentIndex.fold("<none>")(_.toString))
          )
        }
    )
  )

  /** The names of all case fields, in the order `caseFieldValuesAt` returns them. */
  def testCaseClassAllCaseFieldNamesInOrder[A: Type](expr: Expr[A]): Expr[String] = Expr {
    CaseClass.parse[A].toOption.fold("<no case class>") { caseClass =>
      caseClass.caseFieldValuesAt(expr, visibility = Anywhere).keys.mkString("(", ", ", ")")
    }
  }

  def testCaseClassCaseFieldValuesAtCallSite[A: Type](expr: Expr[A]): Expr[String] = Expr {
    CaseClass.parse[A].toOption.fold("<no case class>") { caseClass =>
      caseClass
        .caseFieldValuesAt(expr, visibility = AtCallSite)
        .toList
        .sortBy(_._1)
        .map { case (name, value) =>
          s"$name: ${value.plainPrint}"
        }
        .mkString("(", ", ", ")")
    }
  }

  def testCaseClassCaseFieldValuesAtEverywhere[A: Type](expr: Expr[A]): Expr[String] = Expr {
    CaseClass.parse[A].toOption.fold("<no case class>") { caseClass =>
      caseClass
        .caseFieldValuesAt(expr, visibility = Everywhere)
        .toList
        .sortBy(_._1)
        .map { case (name, value) =>
          s"$name: ${value.plainPrint}"
        }
        .mkString("(", ", ", ")")
    }
  }

  /** `Anywhere` has to be passed explicitly, since the default is `AtCallSite`. */
  def testCaseClassCaseFieldValuesAtAnywhere[A: Type](expr: Expr[A]): Expr[String] = Expr {
    CaseClass.parse[A].toOption.fold("<no case class>") { caseClass =>
      caseClass
        .caseFieldValuesAt(expr, visibility = Anywhere)
        .toList
        .sortBy(_._1)
        .map { case (name, value) =>
          s"$name: ${value.plainPrint}"
        }
        .mkString("(", ", ", ")")
    }
  }

  /** Renders only the parameter-name shape (e.g. `(i)(s)`), so the result is the same on Scala 2 and Scala 3. */
  def testCaseClassCopyMethod[A: Type]: Expr[Data] = {
    def describe(visibility: Accessible)(cc: CaseClass[A]): Data =
      cc.copyMethod(visibility) match {
        case None       => Data("<none>")
        case Some(copy) => Data(copy.asUntyped.parameters.map(_.keys.mkString("(", ", ", ")")).mkString)
      }
    Expr(
      CaseClass.parse[A].toOption.fold(Data("<no case class>")) { cc =>
        Data.map(
          "atCallSite" -> describe(AtCallSite)(cc),
          "everywhere" -> describe(Everywhere)(cc),
          "anywhere" -> describe(Anywhere)(cc)
        )
      }
    )
  }

  /** Only `Int` fields get a value, so the remaining ones exercise `copy`'s default arguments (the original values). */
  def testCaseClassCopyRoundTrip[A: Type](instance: Expr[A]): Expr[String] = {
    implicit val IntType: Type[Int] = intType
    CaseClass.parse[A].toOption.flatMap(cc => cc.copyMethod().map(cc -> _)) match {
      case None            => Expr("<no copy>")
      case Some((_, copy)) =>
        copy.fold(
          onInstance = _ => instance.as_??,
          onTypes = _ => Map.empty,
          onValues = av =>
            av.parameters.flatten.flatMap { case (name, parameter) =>
              import parameter.tpe.Underlying as FieldType
              if (FieldType <:< Type[Int]) List(name -> Expr(99).as_??) else Nil
            }.toMap
        ) match {
          case Right(result) =>
            import result.{Underlying, value}
            Expr.quote(Expr.splice(value).toString)
          case Left(error) => Expr(s"<failed: $error>")
        }
    }
  }

  /** Each case passes the matched value to a local `def` whose parameter has the type of the matched child. */
  def testEnumMatchOnWithTypedHelper[A: Type](expr: Expr[A]): Expr[String] =
    Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
      implicit val StringType: Type[String] = stringType
      enumm
        .matchOn(expr) { matched =>
          import matched.{Underlying as Subtype, value as matchedExpr}
          val name = Expr(Subtype.shortName)
          MIO.pure(Expr.quote {
            def helper(child: Subtype): String = if (child == null) "null" else Expr.splice(name)
            helper(Expr.splice(matchedExpr))
          })
        }
        .map(_.getOrElse(Expr("<failed to perform exhaustive match>")))
        .unsafe
        .runSync
        ._2
        .fold(errors => Expr(s"<failed to construct: ${errors.mkString(", ")}>"), identity)
    }

  def testEnumMatchOnAndParMatchOn[A: Type](expr: Expr[A]): Expr[String] =
    Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
      implicit val StringType: Type[String] = stringType
      val handle: Expr_??<:[A] => MIO[Expr[String]] = matched => {
        import matched.{Underlying as Subtype, value as matchedExpr}
        MIO.pure(Expr(s"subtype name: ${Subtype.plainPrint}, expr: ${matchedExpr.plainPrint}"))
      }
      val sequential = enumm
        .matchOn(expr)(handle)
        .map(_.getOrElse(Expr("<failed to perform exhaustive match>")))
      val parallel = enumm
        .parMatchOn(expr)(handle)
        .map(_.getOrElse(Expr("<failed to perform exhaustive match>")))
      sequential
        .parMap2(parallel) { (sequential, parallel) =>
          Expr.quote {
            s"sequential: ${Expr.splice(sequential)}, parallel: ${Expr.splice(parallel)}"
          }
        }
        .unsafe
        .runSync
        ._2
        .fold(errors => Expr(s"<failed to construct: ${errors.mkString(", ")}>"), identity)
    }

  def testEnumParseDiagnostic[A: Type]: Expr[String] = Expr(
    Enum
      .parse[A]
      .toEither
      .fold(
        error => removeAnsiColors(error),
        enumm => s"parsed with children: ${enumm.directChildren.keys.mkString(", ")}"
      )
  )

  /** Handlers built from nested [[Expr.quote]]s splicing the matched expression must not leak splice ownership across
    * case boundaries.
    */
  def testEnumParMatchOnNestedQuote[A: Type](expr: Expr[A], suffix: Expr[String]): Expr[String] =
    Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
      implicit val StringType: Type[String] = stringType
      val handle: Expr_??<:[A] => MIO[Expr[String]] = matched => {
        import matched.{Underlying as Subtype, value as matchedExpr}
        MIO.pure(Expr.quote {
          Expr.splice(matchedExpr).toString + Expr.splice(suffix)
        })
      }
      enumm
        .parMatchOn(expr)(handle)
        .map(_.getOrElse(Expr("<failed to perform exhaustive match>")))
        .unsafe
        .runSync
        ._2
        .fold(errors => Expr(s"<failed to construct: ${errors.mkString(", ")}>"), identity)
    }

  def testDependentEnumDiagnostic[A: Type]: Expr[String] = Expr {
    Enum.parse[A].toOption.fold("<no enum>") { enumm =>
      val childInfo = enumm.directChildren.toList.map { case (name, child) =>
        import child.Underlying as A0
        val isVal = Type.isVal[A0]
        val isObject = Type.isObject[A0]
        val isCaseClass = Type.isCaseClass[A0]
        val isCaseObject = Type.isCaseObject[A0]
        val isCaseVal = Type.isCaseVal[A0]
        val singletonExpr = Expr.singletonOf[A0]
        val hasSingleton = singletonExpr.isDefined
        val singletonPrint = singletonExpr.fold("<none>")(_.plainPrint)
        val typePrint = Type.plainPrint[A0]
        val prettyPrint = removeAnsiColors(Type.prettyPrint[A0])
        s"child=$name: type=$typePrint, pretty=$prettyPrint, isVal=$isVal, isObject=$isObject, " +
          s"isCaseClass=$isCaseClass, isCaseObject=$isCaseObject, isCaseVal=$isCaseVal, " +
          s"hasSingleton=$hasSingleton, singletonPrint=$singletonPrint"
      }
      childInfo.mkString("\n")
    }
  }

  def testCaseClassDefaultValues[A: Type]: Expr[String] = Expr {
    CaseClass.parse[A].toOption.fold("<no case class>") { caseClass =>
      caseClass.primaryConstructor.parameters.flatten.toList
        .map { case (name, param) =>
          val defaultStr = if (param.hasDefault) {
            param.defaultValue match {
              case Some(_) => "resolved"
              case None    => "<default missing>"
            }
          } else "<no default>"
          s"$name: hasDefault=${param.hasDefault}, default=$defaultStr"
        }
        .mkString(", ")
    }
  }

  def testNamedTupleConstructAndFields[A: Type]: Expr[String] = Expr {
    NamedTuple.parse[A].toOption.fold("<no named tuple>") { namedTuple =>
      val fieldsStr = namedTuple.fields
        .map { case (name, tpe) => s"$name: ${tpe.plainPrint}" }
        .mkString("(", ", ", ")")

      val makeArgument: CaseClass.ConstructField[MIO] =
        CaseClass.ConstructField[MIO] { field =>
          import field.tpe.Underlying as FieldType
          implicit val IntType: Type[Int] = intType
          implicit val StringType: Type[String] = stringType
          if (FieldType <:< Type[Int]) MIO.pure(Expr(0).as_??)
          else if (FieldType <:< Type[String]) MIO.pure(Expr(field.name).as_??)
          else MIO.fail(new Exception(s"Field ${field.name} has wrong type: ${field.tpe.plainPrint}"))
        }
      val constructed = namedTuple.construct(makeArgument).map { result =>
        result.fold("<failed to construct>")(_.plainPrint)
      }
      constructed.unsafe.runSync._2
        .fold(
          errors => s"fields: $fieldsStr, construct: <failed: ${errors.mkString(", ")}>",
          constructStr => s"fields: $fieldsStr, construct: $constructStr"
        )
    }
  }

  def testCaseClassDefaultValuesAtRuntime[A: Type]: Expr[String] = {
    implicit val StringType: Type[String] = stringType
    CaseClass.parse[A].toOption.fold(Expr("<no case class>")) { caseClass =>
      val defaults: List[Expr[String]] = caseClass.primaryConstructor.parameters.flatten.toList.collect {
        case (name, param) if param.hasDefault =>
          param.defaultValue match {
            case Some(defaultMethod) =>
              defaultMethod.fold(
                onInstance = _ => Expr("<instance is not needed>").as_??,
                onTypes = _ => Map.empty,
                onValues = _ => Map.empty
              ) match {
                case Right(default) =>
                  import default.{Underlying as Default, value as defaultExpr}
                  val prefix = Expr(s"$name = ")
                  Expr.quote(Expr.splice(prefix) + Expr.splice(defaultExpr).toString)
                case Left(error) => Expr(s"$name: $error")
              }
            case None => Expr(s"$name: <default missing>")
          }
      }
      defaults
        .reduceOption((a, b) => Expr.quote(Expr.splice(a) + ", " + Expr.splice(b)))
        .getOrElse(Expr("<no defaults>"))
    }
  }

  def testCaseClassConstructRoundTrip[A: Type]: Expr[String] = {
    implicit val StringType: Type[String] = stringType
    CaseClass.parse[A].toOption.fold(Expr("<no case class>")) { caseClass =>
      val makeArgument: CaseClass.ConstructField[MIO] =
        CaseClass.ConstructField[MIO] { field =>
          import field.tpe.Underlying as FieldType
          implicit val IntType: Type[Int] = intType
          implicit val StringType: Type[String] = stringType
          if (FieldType <:< Type[Int]) MIO.pure(Expr(42).as_??)
          else if (FieldType <:< Type[String]) MIO.pure(Expr("hello").as_??)
          else MIO.fail(new Exception(s"Unsupported type: ${field.tpe.plainPrint}"))
        }
      caseClass.construct(makeArgument).unsafe.runSync._2 match {
        case Right(Some(constructedExpr)) =>
          val fieldValues = caseClass.caseFieldValuesAt(constructedExpr)
          val parts: List[Expr[String]] = fieldValues.toList.map { case (name, fieldExpr) =>
            import fieldExpr.{Underlying, value}
            val nameExpr = Expr(name)
            Expr.quote {
              Expr.splice(nameExpr) + "=" + Expr.splice(value).toString
            }
          }
          if (parts.isEmpty) Expr("<no fields>")
          else
            parts.reduceLeft { (acc, part) =>
              Expr.quote(Expr.splice(acc) + ", " + Expr.splice(part))
            }
        case Right(None)  => Expr("<not constructible>")
        case Left(errors) => Expr(s"<failed: ${errors.mkString(", ")}>")
      }
    }
  }

  private val seqIntType: Type[Seq[Int]] = Type.of[Seq[Int]]

  def testVarargCaseClassConstruct[A: Type](expected: Expr[A]): Expr[Data] = {
    implicit val SeqIntType: Type[Seq[Int]] = seqIntType
    CaseClass.parse[A].toOption.fold(Expr(Data("<no case class>"))) { caseClass =>
      val signature = caseClass.primaryConstructor.totalParameters.flatten
        .map { case (name, param) => s"$name: ${param.tpe.plainPrint}${if (param.isVararg) " (vararg)" else ""}" }
        .mkString("(", ", ", ")")
      val fields = caseClass.caseFields
        .map(field => s"${field.name}: ${field.knownReturning.fold("<unknown>")(_.plainPrint)}")
        .mkString("(", ", ", ")")
      val makeArgument: Parameter => MIO[Expr_??] = param =>
        if (param.isVararg) MIO.pure(Expr.quote(Seq(1, 2, 3)).as_??)
        else MIO.fail(new Exception(s"Expected only a vararg parameter, got ${param.name}: ${param.tpe.plainPrint}"))
      caseClass.construct(makeArgument).unsafe.runSync._2 match {
        case Right(Some(constructedExpr)) =>
          val signatureExpr = Expr(signature)
          val fieldsExpr = Expr(fields)
          Expr.quote {
            Data.map(
              "primaryConstructor" -> Data(Expr.splice(signatureExpr)),
              "caseFields" -> Data(Expr.splice(fieldsExpr)),
              "constructedEqualsExpected" -> Data(Expr.splice(constructedExpr) == Expr.splice(expected))
            )
          }
        case Right(None)  => Expr(Data("<not constructible>"))
        case Left(errors) => Expr(Data(s"<failed: ${errors.mkString(", ")}>"))
      }
    }
  }

  /** Rebuilds `expected` with `construct`, passing it the values `caseFieldValuesAt` reads from `expected`, then reads
    * every field back from the rebuilt value.
    */
  def testCaseClassRebuild[A: Type](expected: Expr[A]): Expr[Data] = {
    implicit val StringType: Type[String] = stringType
    CaseClass.parse[A].toOption.fold(Expr(Data("<no case class>"))) { caseClass =>
      val primaryConstructor = caseClass.primaryConstructor.totalParameters
        .map(_.view.map { case (name, param) => s"$name: ${param.tpe.plainPrint}" }.mkString("(", ", ", ")"))
        .mkString
      val caseFields = caseClass.caseFields
        .map(field => s"${field.name}: ${field.knownReturning.fold("<unknown>")(_.plainPrint)}")
        .mkString("(", ", ", ")")
      val expectedFields = caseClass.caseFieldValuesAt(expected)
      caseClass.construct(param => MIO.pure(expectedFields(param.name))).unsafe.runSync._2 match {
        case Right(Some(constructed)) =>
          val fieldValues = caseClass
            .caseFieldValuesAt(constructed)
            .toList
            .map { case (name, fieldExpr) =>
              import fieldExpr.{Underlying, value}
              val nameExpr = Expr(name)
              Expr.quote(Expr.splice(nameExpr) + "=" + Expr.splice(value).toString)
            }
            .reduceOption((acc, part) => Expr.quote(Expr.splice(acc) + ", " + Expr.splice(part)))
            .getOrElse(Expr("<no fields>"))
          val primaryConstructorExpr = Expr(primaryConstructor)
          val caseFieldsExpr = Expr(caseFields)
          Expr.quote {
            Data.map(
              "primaryConstructor" -> Data(Expr.splice(primaryConstructorExpr)),
              "caseFields" -> Data(Expr.splice(caseFieldsExpr)),
              "fieldValues" -> Data(Expr.splice(fieldValues)),
              "constructedEqualsExpected" -> Data(Expr.splice(constructed) == Expr.splice(expected))
            )
          }
        case Right(None)  => Expr(Data("<not constructible>"))
        case Left(errors) => Expr(Data(s"<failed: ${errors.mkString(", ")}>"))
      }
    }
  }

  /** Rebuilds `expected` with `NamedTuple.construct`, passing it the elements of `expected` (a named tuple is its value
    * tuple at runtime), then reads every element back from the rebuilt value.
    */
  @scala.annotation.nowarn("msg=is never used")
  def testNamedTupleRebuild[A: Type](expected: Expr[A]): Expr[Data] = {
    implicit val StringType: Type[String] = stringType
    implicit val IntType: Type[Int] = intType
    implicit val ProductType: Type[Product] = productType
    NamedTuple.parse[A].toOption.fold(Expr(Data("<no named tuple>"))) { namedTuple =>
      val fields = namedTuple.fields.map { case (name, tpe) => s"$name: ${tpe.plainPrint}" }.mkString("(", ", ", ")")
      def element(tuple: Expr[A], index: Int): Expr[Any] = {
        val indexExpr = Expr(index)
        Expr.quote(Expr.splice(tuple).asInstanceOf[Product].productElement(Expr.splice(indexExpr)))
      }
      // bind to vals: the exprs below are referenced once per field, and splicing a big inline argument
      // (e.g. a 23-field tuple literal) into every field would blow the 64 KB method limit in one expansion
      ValDefs.createVal[A](expected, FreshName.FromPrefix("expected")).use { expectedRef =>
        val makeArgument: Parameter => MIO[Expr_??] = param => {
          import param.tpe.Underlying as Field
          val value = element(expectedRef, param.index)
          MIO.pure(Expr.quote(Expr.splice(value).asInstanceOf[Field]).as_??)
        }
        namedTuple.construct(CaseClass.ConstructField[MIO](makeArgument)).unsafe.runSync._2 match {
          case Right(Some(constructed)) =>
            ValDefs.createVal[A](constructed, FreshName.FromPrefix("constructed")).use { constructedRef =>
              val fieldValues = namedTuple.fields.zipWithIndex
                .map { case ((name, _), index) =>
                  val nameExpr = Expr(name)
                  val value = element(constructedRef, index)
                  Expr.quote(Expr.splice(nameExpr) + "=" + Expr.splice(value).toString)
                }
                .reduceOption((acc, part) => Expr.quote(Expr.splice(acc) + ", " + Expr.splice(part)))
                .getOrElse(Expr("<no fields>"))
              val fieldsExpr = Expr(fields)
              Expr.quote {
                Data.map(
                  "fields" -> Data(Expr.splice(fieldsExpr)),
                  "fieldValues" -> Data(Expr.splice(fieldValues)),
                  "constructedEqualsExpected" -> Data(Expr.splice(constructedRef) == Expr.splice(expectedRef))
                )
              }
            }
          case Right(None)  => Expr(Data("<not constructible>"))
          case Left(errors) => Expr(Data(s"<failed: ${errors.mkString(", ")}>"))
        }
      }
    }
  }

  /** The singleton children of `A`, as `Enum` lists them, referenced in the generated code. */
  def testEnumChildrenSingletonsRoundTrip[A: Type]: Expr[String] = {
    implicit val StringType: Type[String] = stringType
    Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
      val names: List[Expr[String]] = enumm.directChildren.toList.flatMap { case (_, child) =>
        import child.Underlying as Child
        Expr.singletonOf[Child].map(singleton => Expr.quote(Expr.splice(singleton).toString))
      }
      names
        .reduceOption((a, b) => Expr.quote(Expr.splice(a) + ", " + Expr.splice(b)))
        .getOrElse(Expr("<no singletons>"))
    }
  }

  def testSingletonRoundTrip[A: Type]: Expr[String] =
    SingletonValue.parse[A].toOption.fold(Expr("<no singleton>")) { singleton =>
      Expr.quote {
        Expr.splice(singleton.singletonExpr).toString
      }
    }

  def testJavaBeanConstructRoundTrip[A: Type]: Expr[String] = {
    implicit val StringType: Type[String] = stringType
    JavaBean.parse[A].toOption.fold(Expr("<no java bean>")) { javaBean =>
      val setField: (String, Parameter) => MIO[Expr_??] = (_, input) => {
        import input.tpe.Underlying as FieldType
        implicit val BooleanType: Type[Boolean] = booleanType
        implicit val IntType: Type[Int] = intType
        implicit val StringType: Type[String] = stringType
        if (FieldType <:< Type[Boolean]) MIO.pure(Expr(true).as_??)
        else if (FieldType <:< Type[Int]) MIO.pure(Expr(42).as_??)
        else if (FieldType <:< Type[String]) MIO.pure(Expr("hello").as_??)
        else MIO.fail(new Exception(s"Unsupported type: ${input.tpe.plainPrint}"))
      }
      javaBean.constructWithSetters(setField).unsafe.runSync._2 match {
        case Right(Some(constructedExpr)) =>
          Expr.quote {
            Expr.splice(constructedExpr).toString
          }
        case Right(None)  => Expr("<not constructible>")
        case Left(errors) => Expr(s"<failed: ${errors.mkString(", ")}>")
      }
    }
  }

  @scala.annotation.nowarn("msg=is never used")
  def testNamedTupleConstructRoundTrip[A: Type]: Expr[String] = {
    implicit val IntType: Type[Int] = intType
    implicit val StringType: Type[String] = stringType
    implicit val ProductType: Type[Product] = productType
    NamedTuple.parse[A].toOption.fold(Expr("<no named tuple>")) { namedTuple =>
      val makeArgument: CaseClass.ConstructField[MIO] =
        CaseClass.ConstructField[MIO] { field =>
          import field.tpe.Underlying as FieldType
          implicit val IntType: Type[Int] = intType
          implicit val StringType: Type[String] = stringType
          if (FieldType <:< Type[Int]) MIO.pure(Expr(42).as_??)
          else if (FieldType <:< Type[String]) MIO.pure(Expr("hello").as_??)
          else MIO.fail(new Exception(s"Unsupported type: ${field.tpe.plainPrint}"))
        }
      namedTuple.construct(makeArgument).unsafe.runSync._2 match {
        case Right(Some(constructedExpr)) =>
          val fields = namedTuple.primaryConstructor.parameters.flatten.toList
          // bind to a val: the constructed expr is referenced once per field, and splicing a wide
          // construction into every field would blow the 64 KB method limit in one expansion
          ValDefs.createVal[A](constructedExpr, FreshName.FromPrefix("constructed")).use { constructedRef =>
            val parts: List[Expr[String]] = fields.map { case (name, param) =>
              val nameExpr = Expr(name)
              val idx = Expr(param.index)
              Expr.quote {
                val product = Expr.splice(constructedRef).asInstanceOf[Product]
                Expr.splice(nameExpr) + "=" + product.productElement(Expr.splice(idx)).toString
              }
            }
            if (parts.isEmpty) Expr("<no fields>")
            else
              parts.reduceLeft { (acc, part) =>
                Expr.quote(Expr.splice(acc) + ", " + Expr.splice(part))
              }
          }
        case Right(None)  => Expr("<not constructible>")
        case Left(errors) => Expr(s"<failed: ${errors.mkString(", ")}>")
      }
    }
  }

  def testJavaBeanConstructWithSettersAndParConstructWithSetters[A: Type]: Expr[String] = Expr {
    JavaBean.parse[A].toOption.fold("<no java bean>") { javaBean =>
      val setField: (String, Parameter) => MIO[Expr_??] = (name, input) => {
        import input.tpe.Underlying as FieldType
        implicit val BooleanType: Type[Boolean] = booleanType
        implicit val IntType: Type[Int] = intType
        implicit val StringType: Type[String] = stringType
        if (FieldType <:< Type[Boolean]) MIO.pure(Expr(true).as_??)
        else if (FieldType <:< Type[Int]) MIO.pure(Expr(0).as_??)
        else if (FieldType <:< Type[String]) MIO.pure(Expr(name).as_??)
        else MIO.fail(new Exception(s"Field $name has wrong type: ${input.tpe.plainPrint}"))
      }
      val sequential = javaBean.constructWithSetters(setField).map { result =>
        result.fold("<failed to construct with setters>")(_.plainPrint)
      }
      val parallel = javaBean.parConstructWithSetters(setField).map { result =>
        result.fold("<failed to construct with setters>")(_.plainPrint)
      }
      sequential
        .parMap2(parallel) { (sequential, parallel) =>
          s"sequential:\n$sequential\nparallel:\n$parallel"
        }
        .unsafe
        .runSync
        ._2
        .fold(errors => s"<failed to construct: ${errors.mkString(", ")}>", identity)
    }
  }

  // --- Class views edge cases ---

  def testClassViewKind[A: Type]: Expr[String] = Expr(Class[A] match {
    case _: SingletonValue[?] => "SingletonValue"
    case _: NamedTuple[?]     => "NamedTuple"
    case _: CaseClass[?]      => "CaseClass"
    case _: Enum[?]           => "Enum"
    case _: JavaBean[?]       => "JavaBean"
    case _                    => "Class"
  })

  def testClassMethodOverloads[A: Type](name: Expr[String]): Expr[Data] = {
    val methodName = Expr
      .unapply(name)
      .getOrElse(Environment.reportErrorAndAbort(s"Method name must be a string literal, got ${name.prettyPrint}"))
    Expr(Data(Class[A].method(methodName).map(method => renderParameters(method.totalParameters))))
  }

  def testCaseClassSummary[A: Type]: Expr[Data] = Expr(
    CaseClass.parse[A].toOption.fold(Data("<no case class>")) { cc =>
      Data.map(
        "primaryConstructor" -> renderConstructor(cc.primaryConstructor),
        "nonPrimaryConstructors" -> Data(cc.nonPrimaryConstructors.map(renderConstructor(_))),
        "caseFields" -> Data(
          cc.caseFields.map(field => Data(s"${field.name}: ${field.knownReturning.fold("<unknown>")(_.plainPrint)}"))
        )
      )
    }
  )

  private def constructValueFor(field: Parameter): MIO[Expr_??] = {
    import field.tpe.Underlying as FieldType
    implicit val IntType: Type[Int] = intType
    implicit val StringType: Type[String] = stringType
    implicit val BooleanType: Type[Boolean] = booleanType
    if (FieldType =:= Type[Int]) MIO.pure(Expr(42).as_??)
    else if (FieldType =:= Type[String]) MIO.pure(Expr("hello").as_??)
    else if (FieldType =:= Type[Boolean]) MIO.pure(Expr(true).as_??)
    else MIO.fail(new Exception(s"Unsupported type of ${field.name}: ${field.tpe.plainPrint}"))
  }

  private def joinStrings(parts: List[Expr[String]])(implicit StringType: Type[String]): Expr[String] =
    parts match {
      case Nil          => Expr("<no fields>")
      case head :: tail =>
        tail.foldLeft(head)((acc, part) => Expr.quote(Expr.splice(acc) + ", " + Expr.splice(part)))
    }

  /** Constructs `A` sequentially and in parallel (Int = 42, String = "hello", Boolean = true), and reads the case
    * fields of the constructed value back, all evaluated at runtime.
    */
  def testCaseClassRuntimeRoundTrip[A: Type]: Expr[String] = {
    implicit val StringType: Type[String] = stringType
    val makeArgument: Parameter => MIO[Expr_??] = constructValueFor
    CaseClass.parse[A].toOption.fold(Expr("<no case class>")) { cc =>
      val sequential = cc.construct(makeArgument).unsafe.runSync._2
      val parallel = cc.parConstruct(makeArgument).unsafe.runSync._2
      (sequential, parallel) match {
        case (Right(Some(seqExpr)), Right(Some(parExpr))) =>
          val fields = joinStrings(cc.caseFieldValuesAt(seqExpr).toList.map { case (name, fieldExpr) =>
            import fieldExpr.{Underlying, value}
            val nameExpr = Expr(name)
            Expr.quote(Expr.splice(nameExpr) + "=" + Expr.splice(value).toString)
          })
          Expr.quote {
            Expr.splice(seqExpr).toString + " | " + Expr.splice(parExpr).toString + " | " + Expr.splice(fields)
          }
        case (Right(None), Right(None)) => Expr("<not constructible>")
        case (seqResult, parResult)     =>
          def render(result: Either[hearth.fp.data.NonEmptyVector[Throwable], Option[Expr[A]]]): String =
            result.fold(_.toList.map(_.getMessage).mkString(", "), _.fold("<none>")(_ => "<some>"))
          Expr(s"<failed: sequential: ${render(seqResult)}, parallel: ${render(parResult)}>")
      }
    }
  }

  def testCaseClassConstructVisibility[A: Type]: Expr[Data] = {
    val makeArgument: CaseClass.ConstructField[MIO] = CaseClass.ConstructField[MIO](constructValueFor)
    def constructAt(visibility: Accessible)(cc: CaseClass[A]): Data =
      cc.construct(makeArgument, visibility).unsafe.runSync._2 match {
        case Right(Some(_)) => Data("<constructed>")
        case Right(None)    => Data("<inaccessible>")
        case Left(errors)   => Data(s"<failed: ${errors.toList.map(_.getMessage).mkString(", ")}>")
      }
    Expr(CaseClass.parse[A].toOption.fold(Data("<no case class>")) { cc =>
      Data.map(
        "atCallSite" -> constructAt(AtCallSite)(cc),
        "everywhere" -> constructAt(Everywhere)(cc),
        "anywhere" -> constructAt(Anywhere)(cc)
      )
    })
  }

  def testCaseClassConstructErrorAggregation[A: Type]: Expr[Data] = {
    val failing: Parameter => MIO[Expr_??] = field => MIO.fail(new Exception(s"no value for ${field.name}"))
    def render(result: Either[hearth.fp.data.NonEmptyVector[Throwable], Option[Expr[A]]]): Data =
      result.fold(errors => Data(errors.toList.map(e => Data(e.getMessage))), _ => Data("<no errors>"))
    Expr(CaseClass.parse[A].toOption.fold(Data("<no case class>")) { cc =>
      Data.map(
        "construct" -> render(cc.construct(failing).unsafe.runSync._2),
        "parConstruct" -> render(cc.parConstruct(failing).unsafe.runSync._2)
      )
    })
  }

  def testEnumChildren[A: Type]: Expr[Data] = Expr(
    Enum.parse[A].toOption.fold(Data("<no enum>")) { enumm =>
      Data.map(
        "directChildren" -> Data(enumm.directChildren.toList.map { case (name, child) =>
          Data(s"$name: ${child.Underlying.plainPrint}")
        }),
        "exhaustiveChildren" -> enumm.exhaustiveChildren.fold(Data("<no exhaustive children>"))(children =>
          Data(children.toList.map { case (name, child) => Data(s"$name: ${child.Underlying.plainPrint}") })
        )
      )
    }
  )

  def testChildrenInOrder[A: Type]: Expr[Data] = {
    def names(order: ChildrenOrder): Data =
      Type.directChildrenInOrder[A](order).fold(Data("<no children>"))(children => Data(children.map(c => Data(c._1))))
    Expr(
      Data.map(
        "declarationWhenAvailable" -> names(ChildrenOrder.DeclarationWhenAvailable),
        "byName" -> names(ChildrenOrder.ByName),
        "byName (extension method)" -> Type[A]
          .directChildrenInOrder(ChildrenOrder.ByName)
          .fold(Data("<no children>"))(children => Data(children.map(c => Data(c._1))))
      )
    )
  }

  /** Every branch prints the child type it was generated for and the matched value, so the runtime result shows which
    * case caught the value.
    */
  /** Names and values of the fields of the matched subtype, each assigned to a variable of the field's type. */
  def testEnumMatchOnFieldsRuntime[A: Type](expr: Expr[A]): Expr[String] =
    Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
      implicit val StringType: Type[String] = stringType
      enumm
        .matchOn[MIO, String](expr) { matched =>
          import matched.{Underlying as Subtype, value as matchedExpr}
          val fields = CaseClass.parse[Subtype].toOption.toList.flatMap(_.caseFieldValuesAt(matchedExpr).toList)
          MIO.pure(
            fields
              .map { case (name, field) =>
                import field.{Underlying as Field, value as fieldExpr}
                Expr.quote {
                  val value: Field = Expr.splice(fieldExpr)
                  Expr.splice(Expr(name)) + "=" + value.toString
                }
              }
              .reduceOption((a, b) => Expr.quote(Expr.splice(a) + ", " + Expr.splice(b)))
              .getOrElse(Expr("<no fields>"))
          )
        }
        .map(_.getOrElse(Expr("<no match>")))
        .unsafe
        .runSync
        ._2
        .fold(errors => Expr(s"<failed: ${errors.toList.map(_.getMessage).mkString(", ")}>"), identity)
    }

  /** Matches on the subtypes of the nested sealed types, instead of on these types. */
  def testEnumMatchOnLeavesRuntime[A: Type](expr: Expr[A]): Expr[String] =
    Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
      implicit val StringType: Type[String] = stringType
      enumm
        .matchOn[MIO, String](expr, enumm.cases.expandAll) {
          case Enum.Matched.Subtype(subtype, matched) =>
            import matched.{Underlying as Leaf, value as matchedExpr}
            MIO.pure(Expr.quote(Expr.splice(Expr(subtype.name)) + ": " + Expr.splice(matchedExpr).toString))
          case Enum.Matched.Group(_, _) => MIO.pure(Expr("<group>"))
        }
        .map(_.fold(reason => Expr(reason), identity))
        .unsafe
        .runSync
        ._2
        .fold(errors => Expr(s"<failed: ${errors.toList.map(_.getMessage).mkString(", ")}>"), identity)
    }

  /** Fields of `::` found in the type of a field of another `::`, as a derivation for a recursive type finds it. */
  def testFieldsOfNestedCons[A: Type](list: Expr[Any]): Expr[String] = {
    def cons(list: ??): ?? =
      Type.directChildren(using list.Underlying).get.collectFirst { case ("::", child) => child.Underlying.as_?? }.get
    def next(cons: ??): ?? =
      CaseClass
        .parse(using cons.Underlying)
        .toOption
        .get
        .primaryConstructor
        .totalParameters
        .flatten
        .toMap
        .apply("next")
        .tpe
    def fields[B: Type]: Expr[String] = CaseClass
      .parse[B]
      .toOption
      .get
      .caseFieldValuesAt(Expr.quote(Expr.splice(list).asInstanceOf[B]))
      .toList
      .map { case (name, field) =>
        import field.{Underlying as Field, value as fieldExpr}
        Expr.quote(Expr.splice(Expr(s"$name: ${Field.plainPrint} = ")) + Expr.splice(fieldExpr).toString)
      }
      .reduce((a, b) => Expr.quote(Expr.splice(a) + ", " + Expr.splice(b)))
    fields(using cons(next(cons(Type[A].as_??))).Underlying)
  }

  def testSubtypesAreTheSameEachTime[A: Type]: Expr[Boolean] = {
    def subtypes: List[??<:[A]] = Type.directChildrenList[A].toList.flatten.map(_._2)
    Expr(subtypes.zip(subtypes).forall { case (first, second) => first.Underlying =:= second.Underlying })
  }

  def testEnumMatchOnRuntime[A: Type](expr: Expr[A]): Expr[String] =
    Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
      implicit val StringType: Type[String] = stringType
      val handle: Expr_??<:[A] => MIO[Expr[String]] = matched => {
        import matched.{Underlying as Subtype, value as matchedExpr}
        val childName = Expr(Subtype.plainPrint)
        MIO.pure(Expr.quote(Expr.splice(childName) + ": " + Expr.splice(matchedExpr).toString))
      }
      val sequential = enumm.matchOn(expr)(handle).map(_.getOrElse(Expr("<no match>")))
      val parallel = enumm.parMatchOn(expr)(handle).map(_.getOrElse(Expr("<no match>")))
      sequential
        .parMap2(parallel)((seq, par) => Expr.quote(Expr.splice(seq) + " / " + Expr.splice(par)))
        .unsafe
        .runSync
        ._2
        .fold(errors => Expr(s"<failed: ${errors.toList.map(_.getMessage).mkString(", ")}>"), identity)
    }

  /** Cases listed by [[Enum.Cases]] for the policies that macros use, they need no value. */
  def testEnumCases[A: Type]: Expr[Data] = Expr(
    Enum.parse[A].toOption.fold(Data("<no enum>")) { enumm =>
      def render(cases: Enum.Cases[A]): Data = Data(cases.toList.map(enumCase => Data(enumCase.toString)))
      val cases = enumm.casesInOrder(ChildrenOrder.ByName)
      Data.map(
        "direct" -> render(cases),
        "withoutInstance" -> render(cases.expandWhere(!hasInstance(_))),
        "leaves" -> render(cases.expandAll),
        "expandedTwice" -> Data(cases.expandAll.expandAll == cases.expandAll)
      )
    }
  )

  def testEnumCasesGrouping[A: Type]: Expr[Data] = Expr(
    Enum.parse[A].toOption.fold(Data("<no enum>")) { enumm =>
      val direct = enumm.casesInOrder(ChildrenOrder.ByName)
      def grouped(names: String*)(cases: Enum.Cases[A]): Enum.Cases[A] =
        cases.groupWhere(subtype => if (names.contains(subtype.Underlying.shortName)) Some("group") else None)
      val singletonsFirst = direct.groupWhere { subtype =>
        import subtype.Underlying as Subtype
        if (SingletonValue.parse[Subtype].toOption.isDefined) Some("group") else None
      }
      val added = grouped("Dog")(singletonsFirst)
      Data.map(
        "expandable" -> Data(
          direct.toList.flatMap(_.subtypes.toList).filter(_.canBeExpanded).map(subtype => Data(subtype.toString))
        ),
        "added to a group" -> Data(added.toString),
        "requested subtype leaves its group" -> Data(
          added.withCasesFor(added.toList.last.subtypes.toList.take(1).map(_.tpe.Underlying.as_??)).toString
        ),
        "expanded next to a group" -> Data(added.expandAll.toList.size),
        "equal when split the same way" -> Data(
          added == grouped("Dog")(singletonsFirst) && added.hashCode == grouped("Dog")(singletonsFirst).hashCode
        ),
        "different when grouped" -> Data(added != direct && direct != singletonsFirst)
      )
    }
  )

  /** Non-abstract sealed classes are not supported, unless they are case classes: these are handled field by field. */
  def testEnumMatchOnWithRemainders[A: Type](expr: Expr[A], skipUnsupported: Expr[Boolean]): Expr[String] = {
    val unsupported = skipUnsupported match {
      case Expr(true) => Enum.RemainderPolicy.Skip
      case _          => Enum.RemainderPolicy.Fail
    }
    matchOnCases[A](expr)(_.expandAll.withRemainders { tpe =>
      import tpe.Underlying as SealedClass
      if (CaseClass.parse[SealedClass].toOption.isDefined) Enum.RemainderPolicy.Handle else unsupported
    }) {
      case Enum.Matched.Subtype(subtype, matched) if subtype.isRemainder =>
        import matched.{Underlying as SealedClass, value as matchedExpr}
        val fields = CaseClass.parse[SealedClass].toOption.toList.flatMap(_.caseFieldValuesAt(matchedExpr).keys)
        Expr(s"${Type[SealedClass].shortName} with fields: ${fields.mkString(", ")}")
      case Enum.Matched.Subtype(_, matched) =>
        import matched.{Underlying as Subtype, value as matchedExpr}
        describeMatched[Subtype](matchedExpr)
      case Enum.Matched.Group(_, _) => Expr("<unexpected group>")
    }
  }

  /** What to do without a `match` is decided in `MIO`: the program can recover, or combine the reason with other
    * errors.
    */
  def testEnumMatchOnFailureInMio[A: Type](expr: Expr[A]): Expr[Data] =
    Enum.parse[A].toOption.fold(Expr(Data("<no enum>"))) { enumm =>
      implicit val StringType: Type[String] = stringType
      var handled = 0
      val result = enumm.parMatchOn[MIO, String](expr, enumm.cases.expandAll) { _ =>
        handled += 1
        MIO.pure(Expr("handled"))
      }
      val recovered = result.map(_.fold(_ => "recovered", _ => "matched")).unsafe.runSync._2
      val combined =
        result.flatMap(orFail(_)).parTuple(MIO.fail(new Exception("other error")): MIO[Unit]).unsafe.runSync._2
      Expr(
        Data.map(
          "recovered" -> Data(recovered.fold(_ => "<failed>", identity)),
          "combined" -> Data(
            combined.fold(_.toList, _ => Nil).map(error => Data(error.getMessage.takeWhile(_ != ':')))
          ),
          "handled cases" -> Data(handled),
          "same reason without a match" -> Data(
            result.unsafe.runSync._2.toOption.flatMap(_.left.toOption) == enumm.cases.expandAll.unsupportedReason
          )
        )
      )
    }

  /** Each group has an instance of a class from the other one, which has to be matched before that class. */
  def testEnumCasesWithImpossibleGroups[A: Type]: Expr[String] =
    try
      Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
        val cases = enumm.casesInOrder(ChildrenOrder.ByName).expandAll
        Expr(cases.groupWhere { subtype =>
          val name = subtype.Underlying.shortName
          Some(if (name == "Child1" || name == "Parent2") "first" else "second")
        }.toString)
      }
    catch { case error: AssertionError => Expr(removeAnsiColors(error.getMessage)) }

  def testMatchCaseAnyOf(value: Expr[Int], stable: Expr[Int], compared: Expr[Int]): Expr[String] = {
    implicit val IntType: Type[Int] = Type.of[Int]
    implicit val StringType: Type[String] = stringType
    def isAnyOf(values: Expr[Int]*): MatchCase[Expr[Int]] = MatchCase.anyOf[Int, Expr[Int]](
      NonEmptyVector.fromVector(values.toVector.map(MatchCase.eqValue(_, "alternative"))).get,
      "matched"
    )
    try {
      val nested =
        MatchCase.anyOf[Int, Expr[Int]](NonEmptyVector(isAnyOf(stable, Expr(2)), isAnyOf(Expr(3))), "matched")
      val result = value.matchOn[String](
        nested.map(matched => Expr.quote("any of: " + Expr.splice(matched).toString)),
        MatchCase.typeMatch[Int]("other").map(other => Expr.quote("other: " + Expr.splice(other).toString))
      )
      hearth.fp.ignore(isAnyOf(compared))
      result
    } catch { case error: AssertionError => Expr(removeAnsiColors(error.getMessage).takeWhile(_ != ':')) }
  }

  private def instanceType[B: Type]: Type[examples.enumcases.Instance[B]] =
    Type.of[examples.enumcases.Instance[B]]

  private def describeWithInstance[B: Type](value: Expr[B]): Option[Expr[String]] = {
    implicit val InstanceType: Type[examples.enumcases.Instance[B]] = instanceType[B]
    Expr.summonImplicit[examples.enumcases.Instance[B]].toOption.map { instance =>
      Expr.quote(Expr.splice(instance).describe(Expr.splice(value)))
    }
  }

  private def hasInstance(tpe: ??<:[?]): Boolean = {
    import tpe.Underlying as Subtype
    Expr.summonImplicit(using instanceType[Subtype]).toOption.isDefined
  }

  def testEnumCaseOf[A: Type, B: Type]: Expr[Data] = Expr(
    Enum.parse[A].toOption.fold(Data("<no enum>")) { enumm =>
      def render(cases: Enum.Cases[A]): Data = Data(cases.caseOf[B].fold("<none>")(_.toString))
      Data.map(
        "direct" -> render(enumm.casesInOrder(ChildrenOrder.ByName)),
        "leaves" -> render(enumm.casesInOrder(ChildrenOrder.ByName).expandAll),
        "grouped" -> render(enumm.casesInOrder(ChildrenOrder.ByName).expandAll.groupWhere(_ => Some("all")))
      )
    }
  )

  /** Nested sealed types with an instance are handled by it, other ones are replaced by their children. */
  def testEnumMatchOnWithInstances[A: Type](expr: Expr[A]): Expr[String] =
    matchOnCases[A](expr)(_.expandWhere(!hasInstance(_)).withRemainders(_ => Enum.RemainderPolicy.Handle)) {
      case Enum.Matched.Subtype(_, matched) =>
        import matched.{Underlying as Subtype, value as matchedExpr}
        describeWithInstance[Subtype](matchedExpr).getOrElse(describeMatched[Subtype](matchedExpr))
      case Enum.Matched.Group(_, _) => Expr("<unexpected group>")
    }

  /** Leaves, with `First` and `Second` handled as a whole, whatever their place in the hierarchy. */
  def testEnumMatchOnWithCasesFor[A: Type, First: Type, Second: Type](expr: Expr[A]): Expr[String] =
    matchOnCases[A](expr)(_.expandAll.withCasesFor(List(Type[First].as_??, Type[Second].as_??))) {
      case Enum.Matched.Subtype(_, matched) =>
        import matched.{Underlying as Subtype, value as matchedExpr}
        describeMatched[Subtype](matchedExpr)
      case Enum.Matched.Group(_, _) => Expr("<unexpected group>")
    }

  /** Subtypes of `Common` in one group, singletons in another one, everything else has its own case. */
  def testEnumMatchOnWithGroups[A: Type, Common: Type](expr: Expr[A]): Expr[String] =
    matchOnCases[A](expr)(_.expandAll.groupWhere { subtype =>
      import subtype.Underlying as Subtype
      if (Type[Subtype] <:< Type[Common]) Some("common")
      else if (SingletonValue.parse[Subtype].toOption.isDefined) Some("singletons")
      else None
    }) {
      case Enum.Matched.Subtype(_, matched) =>
        import matched.{Underlying as Subtype, value as matchedExpr}
        describeMatched[Subtype](matchedExpr)
      case group @ Enum.Matched.Group(grouped, value) =>
        val name = Expr(grouped.name)
        group.valueAs[Common] match {
          case Some(common) =>
            Expr.quote {
              val asCommon: Common = Expr.splice(common)
              Expr.splice(name) + " as common: " + asCommon.toString
            }
          case None => Expr.quote(Expr.splice(name) + ": " + Expr.splice(value).toString)
        }
    }

  /** Subtypes of `Common` are handled with an instance for their union, if the language has such a type. */
  def testEnumMatchOnWithUnionInstance[A: Type, Common: Type](expr: Expr[A]): Expr[String] =
    matchOnCases[A](expr)(_.expandAll.groupWhere { subtype =>
      import subtype.Underlying as Subtype
      if (Type[Subtype] <:< Type[Common]) Some("common") else None
    }) {
      case Enum.Matched.Subtype(_, matched) =>
        import matched.{Underlying as Subtype, value as matchedExpr}
        describeMatched[Subtype](matchedExpr)
      case group: Enum.Matched.Group[A @unchecked] =>
        group.valueAsUnion.fold(Expr("<no union types>")) { union =>
          import union.{Underlying as Union, value as unionExpr}
          describeWithInstance[Union](unionExpr).getOrElse(Expr("<no instance>"))
        }
    }

  /** Children with even and odd indices are grouped separately, so the order of groups matters if any children overlap.
    */
  def testEnumMatchOnWithAlternatingGroups[A: Type](expr: Expr[A]): Expr[String] =
    try {
      var index = -1
      matchOnCases[A](expr)(_.groupWhere { _ =>
        index += 1
        Some(if (index % 2 == 0) "even" else "odd")
      }) {
        case Enum.Matched.Group(group, value) =>
          val name = Expr(group.name)
          Expr.quote(Expr.splice(name) + ": " + Expr.splice(value).toString)
        case Enum.Matched.Subtype(_, _) => Expr("<unexpected subtype>")
      }
    } catch { case error: AssertionError => Expr(removeAnsiColors(error.getMessage)) }

  def testEnumMatchedValueNames[A: Type](expr: Expr[A]): Expr[String] =
    matchOnCases[A](expr)(identity) {
      case Enum.Matched.Subtype(_, matched) => Expr(matched.value.plainPrint)
      case Enum.Matched.Group(_, value)     => Expr(value.plainPrint)
    }

  private def describeMatched[Subtype: Type](matched: Expr[Subtype]): Expr[String] = {
    val name = Expr(Type[Subtype].shortName)
    Expr.quote {
      val asSubtype: Subtype = Expr.splice(matched)
      Expr.splice(name) + ": " + asSubtype.toString
    }
  }

  protected def orFail[B](result: Either[String, B]): MIO[B] =
    result.fold(reason => MIO.fail(new Exception(removeAnsiColors(reason))), MIO.pure(_))

  protected def matchOnCases[A: Type](
      expr: Expr[A]
  )(split: Enum.Cases[A] => Enum.Cases[A])(handle: Enum.Matched[A] => Expr[String]): Expr[String] =
    Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
      implicit val StringType: Type[String] = stringType
      val cases = split(enumm.cases)
      val sequential = enumm.matchOn(expr, cases)(matched => MIO.pure(handle(matched))).flatMap(orFail(_))
      val parallel = enumm.parMatchOn(expr, cases)(matched => MIO.pure(handle(matched))).flatMap(orFail(_))
      sequential
        .parMap2(parallel) { (seq, par) =>
          Expr.quote {
            val sequentialResult = Expr.splice(seq)
            val parallelResult = Expr.splice(par)
            if (sequentialResult == parallelResult) sequentialResult else sequentialResult + " != " + parallelResult
          }
        }
        .unsafe
        .runSync
        ._2
        .fold(errors => Expr(s"<failed: ${errors.toList.map(_.getMessage).mkString(", ")}>"), identity)
    }

  /** The type of the `match` is chosen only after all the cases were handled. */
  def testEnumParMatchCases[A: Type](expr: Expr[A]): Expr[Any] =
    Enum.parse[A].toOption.fold(Expr("<no enum>").asInstanceOf[Expr[Any]]) { enumm =>
      implicit val StringType: Type[String] = stringType
      implicit val IntType: Type[Int] = Type.of[Int]
      implicit val AnyType: Type[Any] = Type.of[Any]
      enumm
        .parMatchCases[MIO, Int](enumm.cases.expandAll)(matched => MIO.pure(matched.toString.length * 0 + 1))
        .flatMap(orFail(_))
        .map { matchCases =>
          val count = matchCases.size
          if (count > 2) expr.matchOn[String](matchCases.map(_.map(one => Expr(s"$one of $count")))).upcast[Any]
          else expr.matchOn[Int](matchCases.map(_.map(one => Expr(one)))).upcast[Any]
        }
        .unsafe
        .runSync
        ._2
        .fold(
          errors => Expr(s"<failed: ${errors.toList.map(_.getMessage).mkString(", ")}>").asInstanceOf[Expr[Any]],
          identity
        )
    }

  /** Each case uses the matched value where the child's own type is expected. */
  def testEnumMatchOnAsChild[A: Type](expr: Expr[A]): Expr[String] =
    Enum.parse[A].toOption.fold(Expr("<no enum>")) { enumm =>
      implicit val StringType: Type[String] = stringType
      enumm
        .matchOn(expr) { matched =>
          import matched.{Underlying as Subtype, value as matchedExpr}
          MIO.pure(Expr.quote {
            val asChild: Subtype = Expr.splice(matchedExpr)
            asChild.toString
          })
        }
        .map(_.getOrElse(Expr("<no match>")))
        .unsafe
        .runSync
        ._2
        .fold(errors => Expr(s"<failed: ${errors.toList.map(_.getMessage).mkString(", ")}>"), identity)
    }

  def testJavaBeanSummary[A: Type]: Expr[Data] = Expr(
    JavaBean.parse[A].toOption.fold(Data("<no java bean>")) { bean =>
      Data.map(
        "defaultConstructor" -> renderConstructor(bean.defaultConstructor),
        "beanGetters" -> Data(bean.beanGetters.map(_.name).sorted.map(Data(_))),
        "beanSetters" -> Data(bean.beanSetters.sortBy(_.name).map(m => renderMethod(m)))
      )
    }
  )

  def testJavaBeanConstructWithoutSettersRoundTrip[A: Type]: Expr[String] = {
    implicit val StringType: Type[String] = stringType
    JavaBean.parse[A].toOption.fold(Expr("<no java bean>")) { bean =>
      bean.constructWithoutSetters() match {
        case Some(constructed) => Expr.quote(Expr.splice(constructed).toString)
        case None              => Expr("<inaccessible>")
      }
    }
  }

  def testJavaBeanConstructVisibility[A: Type]: Expr[Data] = Expr(
    JavaBean.parse[A].toOption.fold(Data("<no java bean>")) { bean =>
      def at(visibility: Accessible): Data =
        Data(bean.constructWithoutSetters(visibility).fold("<inaccessible>")(_ => "<constructed>"))
      Data.map("atCallSite" -> at(AtCallSite), "everywhere" -> at(Everywhere), "anywhere" -> at(Anywhere))
    }
  )

  def testJavaBeanSetterErrorAggregation[A: Type]: Expr[Data] = {
    val failing: (String, Parameter) => MIO[Expr_??] = (name, _) => MIO.fail(new Exception(s"no value for $name"))
    def render(result: Either[hearth.fp.data.NonEmptyVector[Throwable], Option[Expr[A]]]): Data =
      result.fold(errors => Data(errors.toList.map(_.getMessage).sorted.map(Data(_))), _ => Data("<no errors>"))
    Expr(JavaBean.parse[A].toOption.fold(Data("<no java bean>")) { bean =>
      Data.map(
        "constructWithSetters (number of errors)" -> Data(
          bean.constructWithSetters(failing).unsafe.runSync._2.fold(_.toList.size, _ => 0)
        ),
        "parConstructWithSetters" -> render(bean.parConstructWithSetters(failing).unsafe.runSync._2),
        "parConstructWithSetters(SetField)" -> render(
          bean.parConstructWithSetters(JavaBean.SetField[MIO](failing)).unsafe.runSync._2
        )
      )
    })
  }
}
