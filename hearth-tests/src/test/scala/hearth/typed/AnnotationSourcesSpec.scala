package hearth
package typed

import hearth.data.Data
import hearth.examples.annotationsources.*

/** Macro implementation is in [[AnnotationsFixturesImpl]] */
final class AnnotationSourcesSpec extends MacroSuite {

  import AnnotationsFixtures.{testAnnotationSources, testInheritedAnnotationsOfType}

  private def names(values: String*): Data = Data.list(values.map(Data(_))*)
  private def annotated(annotations: Data, inherited: Data = names()): Data =
    Data.map("annotations" -> annotations, "inheritedAnnotations" -> inherited)

  group("annotations of types, methods and parameters") {

    test("come in declaration order, without the compiler's internal annotations") {
      testAnnotationSources[InDeclarationOrder] <==> Data.map(
        "type" -> names("First", "Second", "Third"),
        "constructor" -> Data.map("a" -> annotated(names("Third", "First"))),
        "methods" -> Data.map(
          "method" -> Data.map(
            "annotations" -> names("Second", "First"),
            "inheritedAnnotations" -> names(),
            "parameters" -> Data.map("b" -> annotated(names("Third", "Second")))
          )
        )
      )
    }

    test("of a case class field include the ones the compiler puts on its underlying field (@transient)") {
      testAnnotationSources[WithTransientField] <==> Data.map(
        "type" -> names(),
        "constructor" -> Data.map(
          "a" -> annotated(names("transient")),
          "b" -> annotated(names("First"))
        ),
        "methods" -> Data.map()
      )
    }

    test("of a case class field include the ones moved to its field or accessor by meta-annotations, once") {
      testAnnotationSources[WithMetaAnnotations] <==> Data.map(
        "type" -> names(),
        "constructor" -> Data.map(
          "a" -> annotated(names("First")),
          "b" -> annotated(names("Second")),
          "c" -> annotated(names("Third"))
        ),
        "methods" -> Data.map()
      )
    }

    test("of the members a field or a method overrides are its inherited annotations") {
      testAnnotationSources[Dog] <==> Data.map(
        "type" -> names(),
        "constructor" -> Data.map("name" -> annotated(names(), names("First", "Second"))),
        "methods" -> Data.map(
          "name" -> Data.map(
            "annotations" -> names(),
            "inheritedAnnotations" -> names("First", "Second"),
            "parameters" -> Data.map()
          ),
          "describe" -> Data.map(
            "annotations" -> names(),
            "inheritedAnnotations" -> names(),
            "parameters" -> Data.map("loud" -> annotated(names(), names("Third")))
          )
        )
      )
    }
    test("inheritedAnnotationsOfType keeps only the inherited annotations that are subtypes of the given type") {
      testInheritedAnnotationsOfType[Dog, First] <==> Data.map(
        "constructor" -> Data.map("name" -> names("First")),
        "methods" -> Data.map(
          "name" -> Data.map("inheritedAnnotationsOfType" -> names("First"), "parameters" -> Data.map()),
          "describe" -> Data.map("inheritedAnnotationsOfType" -> names(), "parameters" -> Data.map("loud" -> names()))
        )
      )
      testInheritedAnnotationsOfType[Dog, Third] <==> Data.map(
        "constructor" -> Data.map("name" -> names()),
        "methods" -> Data.map(
          "name" -> Data.map("inheritedAnnotationsOfType" -> names(), "parameters" -> Data.map()),
          "describe" -> Data.map(
            "inheritedAnnotationsOfType" -> names(),
            "parameters" -> Data.map("loud" -> names("Third"))
          )
        )
      )
      testInheritedAnnotationsOfType[Dog, scala.annotation.StaticAnnotation] <==> Data.map(
        "constructor" -> Data.map("name" -> names("First", "Second")),
        "methods" -> Data.map(
          "name" -> Data.map("inheritedAnnotationsOfType" -> names("First", "Second"), "parameters" -> Data.map()),
          "describe" -> Data.map(
            "inheritedAnnotationsOfType" -> names(),
            "parameters" -> Data.map("loud" -> names("Third"))
          )
        )
      )
    }
  }
}
