package hearth
package typed
package annotationorder

import hearth.data.Data

final class AnnotationsOfLaterDefinitionsSpec extends MacroSuite {

  group("annotations of a class type checked after the file expanding the macro") {

    test("are read from a method before anything else about it") {
      AUsesAnnotatedLater.readFirst <==> Data.map(
        "untyped" -> Data.list(Data("hearth.examples.methods.ExampleAnnotation")),
        "typed" -> Data.list(Data("hearth.examples.methods.ExampleAnnotation"))
      )
    }

    test("are read from the type, a method, its parameters and the constructor parameters") {
      def parameter(name: String): Data = Data.map(
        "name" -> Data(name),
        "hasExampleAnnotation" -> Data(true),
        "exampleAnnotation2Args" -> Data.list(),
        "parentAnnotations" -> Data(0),
        "childAnnotations" -> Data(0)
      )
      AUsesAnnotatedLater.annotations <==> Data.map(
        "type" -> Data.map(
          "hasExampleAnnotation" -> Data(false),
          "hasExampleAnnotation2" -> Data(true),
          "exampleAnnotation2Args" -> Data.list(Data.list(Data("3"))),
          "parentAnnotations" -> Data(0),
          "childAnnotations" -> Data(0)
        ),
        "method" -> Data.map(
          "hasExampleAnnotation" -> Data(true),
          "hasExampleAnnotation2" -> Data(false),
          "exampleAnnotation2Args" -> Data.list(),
          "parentAnnotations" -> Data(0),
          "childAnnotations" -> Data(0),
          "parameters" -> Data.list(parameter("arg"))
        ),
        "constructor" -> Data.list(parameter("a"))
      )
    }

    test("of the constructor parameters are only the written ones, typed, also when spliced") {
      AUsesAnnotatedLater.sources <==> Data.map(
        "type" -> Data.list(Data("ExampleAnnotation2")),
        "constructor" -> Data.map(
          "a" -> Data.map(
            "annotations" -> Data.list(Data("ExampleAnnotation")),
            "inheritedAnnotations" -> Data.list()
          )
        ),
        "methods" -> Data.map()
      )
      AUsesAnnotatedLater.spliced <==> "a: ExampleAnnotation"
      AUsesAnnotatedLater.accessor <==> Data.map("untyped" -> Data.list(), "typed" -> Data.list())
    }
  }
}
