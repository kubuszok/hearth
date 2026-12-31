package hearth
package macrowiring

import hearth.data.Data

/** Every supported way of wiring a macro entry point to Hearth's shared macro logic, each calling the same
  * [[MacroWiringFixturesImpl]], so they all have to give the same results on every Scala version and platform.
  *
  * The generated entry points are tested in depth (every parameter shape, holders, errors) by the `CrossMacro*Spec`s.
  */
final class MacroWiringSpec extends MacroSuite {

  group("hand-written adapters: a shared trait with a Scala 2 bundle class and Scala 3 inline defs") {
    import MacroWiringHandWritten.*

    test("blackbox macro (def ... = macro / inline def)") {
      val forty = 40
      describe("value") <==> "\"value\" : java.lang.String"
      describe(forty + 2) <==> "forty.+(2) : scala.Int"
      Data(forty) <==> Data(40)
    }

    test("whitebox macro (whitebox.Context bundle / transparent inline def) narrows the result type") {
      val narrowed: String = describeNarrowed("value")
      narrowed <==> "\"value\" : java.lang.String"
    }

    test("receiver of an implicit class (Expr.macroReceiver) / extension method") {
      "value".describeReceiver <==> "\"value\" : java.lang.String"
    }

    test("implicit macro in a companion object, found in implicit scope") {
      implicitly[WiringShow[HandWrittenSubject]].show(HandWrittenSubject(1)) <==>
        "HandWrittenSubject(1) shown as hearth.macrowiring.HandWrittenSubject"
    }
  }

  group("hand-written platform-only macros: MacroCommonsScala2 / MacroCommonsScala3 without a shared trait") {

    test("blackbox macro") {
      MacroWiringPlatformOnly.describe("value") <==> "\"value\" : java.lang.String"
    }
  }

  group("generated entry points: @CrossMacroBundle trait with @CrossMacro defs in one shared file") {
    import MacroWiringGenerated.*

    test("blackbox macro") {
      val forty = 40
      describe("value") <==> "\"value\" : java.lang.String"
      describe(forty + 2) <==> "forty.+(2) : scala.Int"
      Data(forty) <==> Data(40)
    }

    test("whitebox macro (.whitebox) narrows the result type") {
      val narrowed: String = describeNarrowed("value")
      narrowed <==> "\"value\" : java.lang.String"
    }

    test("receiver of an implicit class") {
      "value".describeReceiver <==> "\"value\" : java.lang.String"
    }

    test("this of the holder, with the holder's type parameters") {
      new WiringBuilder[Int]("builder").describeThis("label") <==> "label of builder (scala.Int)"
    }

    test("implicit macro in a companion object, found in implicit scope") {
      implicitly[WiringShow[GeneratedSubject]].show(GeneratedSubject(1)) <==>
        "GeneratedSubject(1) shown as hearth.macrowiring.GeneratedSubject"
    }
  }

  group("hand-written and generated entry points mixed in one object, calling the same bundle trait") {

    test("both give the same result") {
      MacroWiringMixed.handWritten("value") <==> "\"value\" : java.lang.String"
      MacroWiringMixed.generated("value") <==> "\"value\" : java.lang.String"
    }
  }
}
