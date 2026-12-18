package hearth
package typed

import hearth.data.Data

final class AnnotationsScala2Spec extends MacroSuite {

  private val Pkg = "hearth.examples.parsed_annotations"

  private def argument(tpe: String, value: String, default: String): Data =
    Data.map("type" -> Data(tpe), "value" -> Data(value), "default" -> Data(default))

  group("typed.Exprs.Annotations.parse on Scala 2") {
    import AnnotationsFixtures.*

    test("parses the arguments of a parameter list after the first one as defaults, since the compiler drops them") {
      val twoLists = Data.list(
        Data.map(
          "type" -> Data(s"$Pkg.twoLists"),
          "arguments" -> Data.map(
            "first" -> argument("java.lang.String", "first", "<none>"),
            "second" -> argument("scala.Int", "<none>", "2")
          )
        )
      )
      testParsedAnnotations[examples.parsed_annotations.AnnotatedWithSecondList] <==> Data.map(
        "<type>" -> Data.list(),
        "a" -> twoLists,
        "b" -> twoLists
      )
    }

  }
}
