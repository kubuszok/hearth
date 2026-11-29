package hearth
package typed

import hearth.data.Data
import hearth.typed.access.ObjectPrivate

/** Macro implementation is in [[TypesFixturesImpl]] */
final class AccessModifiersScala2Spec extends MacroSuite {

  group("typed.Methods") {

    group("method Method.isAvailable(AtCallSite) of object-private members") {

      test("treats private[this] and protected[this] like private and protected") {
        // As on Scala 3, which infers `private[this]` for plain `private` definitions.
        val inside = Data.map("privateThisDef" -> Data(true), "protectedThisDef" -> Data(true))
        new ObjectPrivate.Owner().fromMethod <==> inside
        ObjectPrivate.Owner.fromCompanionObject <==> inside
        ObjectPrivate.Elsewhere.fromElsewhere <==> Data.map(
          "privateThisDef" -> Data(false),
          "protectedThisDef" -> Data(false)
        )
      }
    }
  }
}
