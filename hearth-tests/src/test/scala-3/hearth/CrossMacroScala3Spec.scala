package hearth

import hearth.examples.adapters.*

final class CrossMacroScala3Spec extends MacroSuite {

  group("@CrossMacro in Scala 3-only sources") {

    test("generates an entry point in a top-level extension block") {
      AdapterSubject("t").describeTopLevel("top") <==>
        "top: AdapterSubject(t) (hearth.examples.adapters.AdapterSubject)"
    }

    test("generates an entry point in an extension block of an object, keeping its other methods") {
      import CrossMacroScala3Fixtures.*
      List(1, 2).describeInExtension <==> "1, 2 (scala.Int)"
      hearth.data.Data(List(1, 2).notAnEntryPoint) <==> hearth.data.Data(2)
    }

    test("keeps a context function type of a parameter (A ?=> B, not A => B)") {
      CrossMacroScala3Fixtures.withSeparator(summon[AdapterConfig].separator + "!") <==> "|!"
    }

    test("generates an inline given") {
      import CrossMacroScala3Fixtures.given
      summon[AdapterShow[Int]].show(1) <==> "scala.Int(1)"
    }
  }
}
