package hearth
package typed

import hearth.data.Data

/** Since 2.13.17 the compiler keeps every argument of an annotation, storing the default value of the parameters the
  * annotation does not mention.
  */
final class AnnotationsScala2NextLtsSpec extends MacroSuite {

  private val Pkg = "hearth.examples.parsed_annotations"

  private def argument(tpe: String, value: String, default: String): Data =
    Data.map("type" -> Data(tpe), "value" -> Data(value), "default" -> Data(default))

  group("typed.Exprs.Annotations.parse on Scala 2.13.17+") {
    import AnnotationsFixtures.*

    test("parses the default values the compiler stores for the parameters an annotation does not mention as written") {
      testParsedAnnotations[examples.parsed_annotations.AnnotatedWithComputedNamedArgument] <==> Data.map(
        "<type>" -> Data.list(),
        "a" -> Data.list(
          Data.map(
            "type" -> Data(s"$Pkg.withDefaults"),
            "arguments" -> Data.map(
              "name" -> argument("java.lang.String", "default-name", "default-name"),
              "weight" -> argument("scala.Int", "4", "10"),
              "enabled" -> argument("scala.Boolean", "true", "true")
            )
          )
        )
      )
    }
  }
}
