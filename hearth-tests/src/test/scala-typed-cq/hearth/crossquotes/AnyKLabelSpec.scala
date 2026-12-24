package hearth
package crossquotes

import hearth.data.Data

/** The `AnyK1`/`AnyK2` labels stand for the real constructor in `Type.of` with Scala 2 and the typed Scala 3
  * cross-quotes only.
  */
final class AnyKLabelSpec extends MacroSuite {

  group("Type.of with an AnyK2 label") {

    test("uses the constructor of a Type.Ctor2[AnyK2] evidence declared in a match case or in a lambda") {
      CtorEngineFixtures.testAnyKLabelInLambda[Map[Boolean, Long]] <==> Data.map(
        "in a match" -> Data(
          "hearth.examples.kinds.HigherKinded2[scala.collection.immutable.Map]"
        ),
        "in a lambda" -> Data(
          "hearth.examples.kinds.HigherKinded2[scala.collection.immutable.Map]"
        )
      )
    }
  }
}
