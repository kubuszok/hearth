package hearth
package typed

import hearth.data.Data

final class AnnotationsSpec extends MacroSuite {

  private val Pkg = "hearth.examples.parsed_annotations"

  // The value an annotation holds for a parameter it does not mention can only be told from a written one on Scala 3
  // and Scala 2 up to 2.13.16: since 2.13.17 the compiler stores the default value in the annotation.
  private def argument(tpe: String, value: String, default: String): Data = Data.map(
    "type" -> Data(tpe),
    "valueOrDefault" -> Data(if (value == "<none>") default else value),
    "default" -> Data(default)
  )

  private def annotation(tpe: String, arguments: (String, Data)*): Data =
    Data.map("type" -> Data(tpe), "arguments" -> Data.map(arguments*))

  private def withDefaults(name: Data, weight: Data, enabled: Data): Data =
    annotation(s"$Pkg.withDefaults", "name" -> name, "weight" -> weight, "enabled" -> enabled)

  group("typed.Exprs.Annotations.parse") {
    import AnnotationsFixtures.*

    test("splits annotations into their types and the value (written or default) of every parameter") {
      val defaultName = argument("java.lang.String", "<none>", "default-name")
      val defaultWeight = argument("scala.Int", "<none>", "10")
      val defaultEnabled = argument("scala.Boolean", "<none>", "true")
      def withVarargs(names: String) = annotation(
        s"$Pkg.withVarargs",
        "prefix" -> argument("java.lang.String", "p", "<none>"),
        "names" -> argument("scala.collection.immutable.Seq[java.lang.String]", names, "<none>")
      )
      testParsedAnnotationValues[examples.parsed_annotations.Annotated] <==> Data.map(
        "<type>" -> Data.list(
          annotation(
            s"$Pkg.plain",
            "name" -> argument("java.lang.String", "type-level", "<none>"),
            "weight" -> argument("scala.Int", "1", "<none>")
          )
        ),
        "a" -> Data.list(
          annotation(
            s"$Pkg.plain",
            "name" -> argument("java.lang.String", "a", "<none>"),
            "weight" -> argument("scala.Int", "1", "<none>")
          )
        ),
        "b" -> Data.list(withDefaults(defaultName, defaultWeight, defaultEnabled)),
        "c" -> Data.list(
          withDefaults(
            argument("java.lang.String", "reordered", "default-name"),
            argument("scala.Int", "30", "10"),
            defaultEnabled
          )
        ),
        "d" -> Data.list(
          withDefaults(argument("java.lang.String", "positional", "default-name"), defaultWeight, defaultEnabled)
        ),
        "e" -> Data.list(withDefaults(defaultName, defaultWeight, argument("scala.Boolean", "false", "true"))),
        "f" -> Data.list(withVarargs("List(x, y)")),
        "g" -> Data.list(withVarargs("List()")),
        "h" -> Data.list(
          annotation(
            s"$Pkg.generic[scala.Int]",
            "value" -> argument("scala.Int", "42", "<none>"),
            "fallback" -> argument("scala.Option[scala.Int]", "<none>", "None")
          )
        ),
        "i" -> Data.list(
          annotation(
            s"$Pkg.generic[java.lang.String]",
            "value" -> argument("java.lang.String", "s", "<none>"),
            "fallback" -> argument("scala.Option[java.lang.String]", "Some(t)", "None")
          )
        ),
        "j" -> Data.list(annotation(s"$Pkg.secondary", "name" -> argument("java.lang.String", "secondary", "<none>"))),
        "k" -> Data.list(annotation(s"$Pkg.secondary", "weight" -> argument("scala.Int", "7", "<none>")))
      )
    }

    test("looks up an argument by its parameter name and the type it is expected to have") {
      testParsedAnnotationArgumentLookup[examples.parsed_annotations.Annotated]("c") <==> Data.map(
        "isOfType" -> Data(true),
        "name" -> Data("reordered"),
        "weightAsAny" -> Data("30"),
        "weightAsString" -> Data(
          s"<error: Parameter `weight` of annotation $Pkg.withDefaults has type scala.Int, which is not a subtype of java.lang.String>"
        ),
        "missing" -> Data(
          s"<error: Annotation $Pkg.withDefaults has no parameter `missing`, its parameters are: name, weight, enabled>"
        )
      )
      testParsedAnnotationArgumentLookup[examples.parsed_annotations.Annotated]("b") <==> Data.map(
        "isOfType" -> Data(true),
        "name" -> Data("default-name"),
        "weightAsAny" -> Data("10"),
        "weightAsString" -> Data(
          s"<error: Parameter `weight` of annotation $Pkg.withDefaults has type scala.Int, which is not a subtype of java.lang.String>"
        ),
        "missing" -> Data(
          s"<error: Annotation $Pkg.withDefaults has no parameter `missing`, its parameters are: name, weight, enabled>"
        )
      )
    }

    test("refuses an expression that is not a constructor call") {
      testParsedNonConstructorCall <==> Data("Annotation scala.Int is not a constructor call: 42")
    }

    test("parses an annotation matched by its supertype as the annotation it is") {
      testParsedAnnotationsMatchedBySupertype[
        examples.parsed_annotations.AnnotatedWithDerivedAnnotation,
        examples.parsed_annotations.baseAnnotation
      ] <==> Data.list(
        Data.map(
          "type" -> Data(s"$Pkg.derivedAnnotation"),
          "arguments" -> Data.map("id" -> Data("5"), "label" -> Data("derived"))
        )
      )
    }
  }
}
