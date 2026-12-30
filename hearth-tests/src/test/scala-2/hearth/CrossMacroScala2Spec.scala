package hearth

import hearth.data.Data
import hearth.examples.adapters.*

/** `Expr.macroReceiver` reads `c.prefix`, which only Scala 2 has (on Scala 3 an entry point in an implicit class
  * becomes an extension method, which takes the receiver as a parameter).
  */
final class CrossMacroScala2Spec extends MacroSuite {

  group("@CrossMacro in a file importing scala.language.experimental.macros") {

    test("generates macro entry points using the user's import") {
      import hearth.examples.adaptersimport.*
      ImportingHolder.noParameters <==> Data("no parameters")
      ImportingHolder.phantom[Int] <==> Data("phantom")
    }
  }

  group("Expr.macroReceiver in a generated entry point") {
    import CrossMacroFixtures.*

    test("unwraps an implicit class created explicitly with new") {
      new AdapterReceiverOps(AdapterSubject("a")).describeReceiver("explicit") <==>
        "explicit: AdapterSubject(a) (hearth.examples.adapters.AdapterSubject)"
    }

    test("reports a prefix that is not an application of the implicit class") {
      val errors = compileErrors(
        """{
          val ops = new hearth.CrossMacroFixtures.AdapterReceiverOps(hearth.examples.adapters.AdapterSubject("a"))
          ops.describeReceiver("stored")
        }"""
      )
      assert(
        errors.contains(
          "Expected the macro to be called on a value of type hearth.examples.adapters.AdapterSubject, but it was called on ops"
        ),
        errors
      )
    }
  }
}
