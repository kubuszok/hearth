package hearth
package typed

import hearth.data.Data

@CrossMacroBundle
trait AnnotationsFixturesImpl { this: MacroCommons =>

  /** With `separatingWritten` the written argument and the default, otherwise only what the annotation's value is. */
  private def renderParsed(annotation: Expr_??, separatingWritten: Boolean): Data =
    Annotations.parse(annotation) match {
      case Right(parsed) =>
        def render(evaluated: Either[String, Option[Any]]): Data = evaluated match {
          case Right(Some(value)) => Data(value.toString)
          case Right(None)        => Data("<none>")
          case Left(error)        => Data(s"<error: $error>")
        }
        val arguments = parsed.arguments.toList.map { case (name, argument) =>
          val evaluated =
            if (separatingWritten) "value" -> render(argument.value.value)
            else "valueOrDefault" -> render(argument.value.valueOrDefault.map(Some(_)))
          name -> Data.map(
            "type" -> Data(argument.Underlying.plainPrint),
            evaluated,
            "default" -> render(argument.value.default)
          )
        }
        Data.map("type" -> Data(parsed.tpe.plainPrint), "arguments" -> Data.map(arguments*))
      case Left(error) => Data(s"<error: $error>")
    }

  private def isExample(annotation: Expr_??): Boolean =
    annotation.Underlying.plainPrint.startsWith("hearth.examples.parsed_annotations.")

  /** Every annotation of `A` and of the parameters of its primary constructor, parsed: the written argument and the
    * default of every parameter.
    */
  def testParsedAnnotations[A: Type]: Expr[Data] = parsedAnnotations[A](separatingWritten = true)

  /** Every annotation of `A` and of the parameters of its primary constructor, parsed: the value (written or default)
    * and the default of every parameter.
    */
  def testParsedAnnotationValues[A: Type]: Expr[Data] = parsedAnnotations[A](separatingWritten = false)

  private def parsedAnnotations[A: Type](separatingWritten: Boolean): Expr[Data] = {
    def parseAll(annotations: List[Expr_??]): Data =
      Data.list(annotations.filter(isExample).map(renderParsed(_, separatingWritten))*)
    val parameters = Type[A].primaryConstructor.toList.flatMap(_.totalParameters.flatten)
    val entries = ("<type>" -> parseAll(Type[A].annotations)) :: parameters.map { case (name, parameter) =>
      name -> parseAll(parameter.annotations)
    }
    Expr(Data.map(entries*))
  }

  /** Reads the arguments of `@withDefaults` on the parameter `name` of `A`, the way a derivation macro would. */
  def testParsedAnnotationArgumentLookup[A: Type](nameExpr: Expr[String]): Expr[Data] = {
    implicit val StringType: Type[String] = Type.of[String]
    val name = nameExpr.value.get
    implicit val AnyType: Type[Any] = Type.of[Any]
    implicit val WithDefaultsType: Type[hearth.examples.parsed_annotations.withDefaults] =
      Type.of[hearth.examples.parsed_annotations.withDefaults]
    val parameter = Type[A].primaryConstructor.flatMap(_.totalParameters.flatten.toMap.get(name)).get
    val parsed = parameter.annotationsOfType[hearth.examples.parsed_annotations.withDefaults] match {
      case List(withDefaults) => Annotations.parse(withDefaults)
      case other              => Left(s"Expected exactly one annotation, got ${other.size}")
    }
    def describe(result: Either[String, Any]): Data =
      result.fold(error => Data(s"<error: $error>"), v => Data(v.toString))
    Expr(
      Data.map(
        "isOfType" -> Data(parsed.toOption.exists(_.isOfType[hearth.examples.parsed_annotations.withDefaults])),
        "name" -> describe(parsed.flatMap(_.argument[String]("name")).flatMap(_.valueOrDefault)),
        "weightAsAny" -> describe(parsed.flatMap(_.argument[Any]("weight")).flatMap(_.valueOrDefault)),
        "weightAsString" -> describe(parsed.flatMap(_.argument[String]("weight"))),
        "missing" -> describe(parsed.flatMap(_.argument[String]("missing")))
      )
    )
  }

  def testParsedNonConstructorCall: Expr[Data] = {
    implicit val IntType: Type[Int] = Type.of[Int]
    Expr(Data(Annotations.parse(Expr(42).as_??).fold(identity, _.toString)))
  }

  /** Parses the annotations of the first constructor parameter of `A` matched by their supertype `Ann`. */
  def testParsedAnnotationsMatchedBySupertype[A: Type, Ann: Type]: Expr[Data] = {
    val parameter = Type[A].primaryConstructor.flatMap(_.totalParameters.flatten.headOption).get._2
    Expr(Data.list(parameter.annotationsOfType[Ann].map { annotation =>
      Annotations.parse(annotation) match {
        case Right(parsed) =>
          Data.map(
            "type" -> Data(parsed.tpe.plainPrint),
            "arguments" -> Data.map(parsed.arguments.toList.map { case (name, argument) =>
              name -> Data(argument.value.valueOrDefault.fold(identity, _.toString))
            }*)
          )
        case Left(error) => Data(s"<error: $error>")
      }
    }*))
  }

  /** Annotations of `A`, of its primary constructor's parameters, and of its methods `method`, `name` and `describe`.
    */
  def testAnnotationSources[A: Type]: Expr[Data] = {
    val methodNames = List("method", "name", "describe")
    def names(annotations: List[Expr_??]): Data = Data.list(annotations.map(a => Data(a.Underlying.shortName))*)
    def parameters(method: Method): Data = Data.map(method.totalParameters.flatten.map { case (name, parameter) =>
      name -> Data.map(
        "annotations" -> names(parameter.annotations),
        "inheritedAnnotations" -> names(parameter.inheritedAnnotations)
      )
    }*)
    Expr(
      Data.map(
        "type" -> names(Type.annotations[A]),
        "constructor" -> Type[A].primaryConstructor.fold(Data("<none>"))(parameters),
        "methods" -> Data.map(methodNames.flatMap { methodName =>
          Type[A].methods.find(_.name == methodName).map { method =>
            methodName -> Data.map(
              "annotations" -> names(method.annotations),
              "inheritedAnnotations" -> names(method.inheritedAnnotations),
              "parameters" -> parameters(method)
            )
          }
        }*)
      )
    )
  }

  /** The annotations of `A`'s primary constructor's parameters spliced into the expansion, rendered at runtime as
    * `parameter: AnnotationClass, ...` (parameters separated by `; `).
    */
  def testSplicedConstructorAnnotations[A: Type]: Expr[String] = {
    implicit val AnyType: Type[Any] = Type.of[Any]
    implicit val StringType: Type[String] = Type.of[String]
    def joined(parts: List[Expr[String]], separator: String): Expr[String] =
      parts
        .reduceOption((a, b) => Expr.quote(Expr.splice(a) + Expr.splice(Expr(separator)) + Expr.splice(b)))
        .getOrElse(Expr(""))
    val parameters =
      Type[A].primaryConstructor.toList.flatMap(_.totalParameters.flatten.toList).map { case (name, parameter) =>
        val classes = parameter.annotations.map { annotation =>
          val value = annotation.value.asUntyped.asTyped[Any]
          Expr.quote(Expr.splice(value).getClass.getSimpleName)
        }
        val annotations = joined(classes, ", ")
        Expr.quote(Expr.splice(Expr(name)) + ": " + Expr.splice(annotations))
      }
    joined(parameters, "; ")
  }

  /** `inheritedAnnotationsOfType[Ann]` of `A`'s primary constructor's parameters, and of its methods `name` and
    * `describe` and their parameters.
    */
  def testInheritedAnnotationsOfType[A: Type, Ann: Type]: Expr[Data] = {
    def names(annotations: List[Expr[Ann]]): Data =
      Data.list(annotations.map(a => Data(Annotations.parse(a).fold(e => s"<error: $e>", _.tpe.Underlying.shortName)))*)
    def parameters(method: Method): Data = Data.map(method.totalParameters.flatten.map { case (name, parameter) =>
      name -> names(parameter.inheritedAnnotationsOfType[Ann])
    }*)
    Expr(
      Data.map(
        "constructor" -> Type[A].primaryConstructor.fold(Data("<none>"))(parameters),
        "methods" -> Data.map(List("name", "describe").flatMap { methodName =>
          Type[A].methods.find(_.name == methodName).map { method =>
            methodName -> Data.map(
              "inheritedAnnotationsOfType" -> names(method.inheritedAnnotationsOfType[Ann]),
              "parameters" -> parameters(method)
            )
          }
        }*)
      )
    )
  }
}
