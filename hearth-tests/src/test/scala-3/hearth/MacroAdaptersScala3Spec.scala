package hearth

import hearth.data.Data

final class MacroAdaptersScala3Spec extends MacroSuite {

  group("@MacroAdapters on Scala 3") {

    test("keeps a transparent inline def transparent") {
      val result: Data = MacroAdaptersFixtures.transparentResult
      result <==> Data("no parameters")
    }
  }
}
