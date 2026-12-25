package hearth

import hearth.examples.adapters.*

/** `Expr.macroReceiver` reads `c.prefix`, which only Scala 2 has (Scala 3 extension methods take the receiver as a
  * parameter).
  */
final class MacroAdaptersScala2Spec extends MacroSuite {

  group("@MacroAdapters in a file without import scala.language.experimental.macros") {

    test("generates macro entry points in an object, a trait and a class with a companion") {
      import hearth.data.Data
      import hearth.examples.adaptersnoimport.*
      ObjectHolder.noParameters <==> Data("no parameters")
      TraitHolderInstance.noParameters <==> Data("no parameters")
      ClassHolder.instance.noParameters <==> Data("no parameters")
    }
  }

  group("Expr.macroReceiver") {
    import MacroAdaptersFixtures.*

    test("unwraps an implicit class created explicitly with new") {
      new AdapterReceiverOps(AdapterSubject("a")).describeReceiver("explicit") <==>
        "explicit: AdapterSubject(a) (hearth.examples.adapters.AdapterSubject)"
    }

    test("reports a prefix that is not an application of the implicit class") {
      val errors = compileErrors(
        """{
          val ops = new hearth.MacroAdaptersFixtures.AdapterReceiverOps(hearth.examples.adapters.AdapterSubject("a"))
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
