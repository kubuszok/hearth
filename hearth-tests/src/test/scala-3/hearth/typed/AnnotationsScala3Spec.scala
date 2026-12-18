package hearth
package typed

import hearth.data.Data

final class AnnotationsScala3Spec extends MacroSuite {

  private val Pkg = "hearth.examples.parsed_annotations"

  private def argument(tpe: String, value: String, default: String): Data =
    Data.map("type" -> Data(tpe), "value" -> Data(value), "default" -> Data(default))

  private def annotation(tpe: String, arguments: (String, Data)*): Data =
    Data.map("type" -> Data(tpe), "arguments" -> Data.map(arguments*))

  private def withDefaults(name: Data, weight: Data, enabled: Data): Data =
    annotation(s"$Pkg.withDefaults", "name" -> name, "weight" -> weight, "enabled" -> enabled)

  group("typed.Exprs.Annotations.parse on Scala 3") {
    import AnnotationsFixtures.*

    test("tells the written arguments from the ones left to their defaults") {
      val defaultName = argument("java.lang.String", "<none>", "default-name")
      val defaultWeight = argument("scala.Int", "<none>", "10")
      val defaultEnabled = argument("scala.Boolean", "<none>", "true")
      def withVarargs(names: String) = annotation(
        s"$Pkg.withVarargs",
        "prefix" -> argument("java.lang.String", "p", "<none>"),
        "names" -> argument("scala.collection.immutable.Seq[java.lang.String]", names, "<none>")
      )
      testParsedAnnotations[examples.parsed_annotations.Annotated] <==> Data.map(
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

    test("parses the arguments of every parameter list") {
      testParsedAnnotations[examples.parsed_annotations.AnnotatedWithSecondList] <==> Data.map(
        "<type>" -> Data.list(),
        "a" -> Data.list(
          Data.map(
            "type" -> Data(s"$Pkg.twoLists"),
            "arguments" -> Data.map(
              "first" -> argument("java.lang.String", "first", "<none>"),
              "second" -> argument("scala.Int", "<none>", "2")
            )
          )
        ),
        "b" -> Data.list(
          Data.map(
            "type" -> Data(s"$Pkg.twoLists"),
            "arguments" -> Data.map(
              "first" -> argument("java.lang.String", "first", "<none>"),
              "second" -> argument("scala.Int", "3", "2")
            )
          )
        )
      )
    }

    test("parses a sequence passed to a vararg parameter") {
      testParsedAnnotations[examples.parsed_annotations.AnnotatedWithSpreadVararg] <==> Data.map(
        "<type>" -> Data.list(),
        "a" -> Data.list(
          Data.map(
            "type" -> Data(s"$Pkg.withVarargs"),
            "arguments" -> Data.map(
              "prefix" -> argument("java.lang.String", "p", "<none>"),
              "names" -> argument("scala.collection.immutable.Seq[java.lang.String]", "List(s1, s2)", "<none>")
            )
          )
        )
      )
    }

    test("parses a named argument that is not a literal, which the compiler stores in a local value") {
      testParsedAnnotations[examples.parsed_annotations.AnnotatedWithComputedNamedArgument] <==> Data.map(
        "<type>" -> Data.list(),
        "a" -> Data.list(
          Data.map(
            "type" -> Data(s"$Pkg.withDefaults"),
            "arguments" -> Data.map(
              "name" -> argument("java.lang.String", "<none>", "default-name"),
              "weight" -> argument("scala.Int", "4", "10"),
              "enabled" -> argument("scala.Boolean", "<none>", "true")
            )
          )
        )
      )
    }
  }
}
