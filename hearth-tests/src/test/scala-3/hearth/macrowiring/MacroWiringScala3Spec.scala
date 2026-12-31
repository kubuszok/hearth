package hearth
package macrowiring

/** The ways of wiring a macro entry point that only Scala 3 sources can write: givens and `extension` blocks. */
final class MacroWiringScala3Spec extends MacroSuite {

  test("hand-written inline given") {
    import MacroWiringHandWrittenScala3.given
    summon[WiringShow[Short]].show(1.toShort) <==> "1 shown as scala.Short"
  }

  group("generated entry points") {
    import MacroWiringGeneratedScala3.*

    test("method of an extension block") {
      "value".describeExtension <==> "\"value\" : java.lang.String"
    }

    test("given") {
      import MacroWiringGeneratedScala3.given
      summon[WiringShow[Long]].show(1L) <==> "1 shown as scala.Long"
    }
  }
}
