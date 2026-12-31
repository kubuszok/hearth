package hearth
package macrowiring

// Generated entry points that only Scala 3 sources can declare: in an `extension` block and as a `given`.
object MacroWiringGeneratedScala3 {

  extension [A](value: A) {

    @CrossMacro
    def describeExtension: String = CrossMacroBundle[MacroWiringFixturesImpl](_.describe[A](value))
  }

  @CrossMacro
  given generatedGiven[A]: WiringShow[A] = CrossMacroBundle[MacroWiringFixturesImpl](_.deriveShow[A])
}
