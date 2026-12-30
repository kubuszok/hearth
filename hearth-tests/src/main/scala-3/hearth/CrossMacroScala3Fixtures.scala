package hearth

import hearth.examples.adapters.{AdapterShow, AdapterSubject}

// Entry points that only Scala 3 sources can write: in `extension` blocks (top-level and in an object) and givens.

extension [A](value: A) {

  @CrossMacro
  def describeTopLevel(label: String): String =
    CrossMacroBundle[CrossMacroFixturesBundle](_.describeReceiver[A](value, label))
}

object CrossMacroScala3Fixtures {

  extension [A](list: List[A]) {

    def notAnEntryPoint: Int = list.size

    @CrossMacro
    def describeInExtension: String = CrossMacroBundle[CrossMacroFixturesBundle](_.describeList[A](list))
  }

  @CrossMacro
  given derivedGiven[A]: AdapterShow[A] = CrossMacroBundle[CrossMacroFixturesBundle](_.derivedShow[A])

  def subject: AdapterSubject = AdapterSubject("given")
}
