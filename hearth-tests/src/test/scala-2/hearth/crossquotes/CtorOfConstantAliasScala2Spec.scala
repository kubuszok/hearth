package hearth
package crossquotes

import hearth.data.Data

/** Scala 2 only: `Type.CtorN.of[F]` for an alias that ignores its type parameters (`type F[A] = Any`) written directly
  * in a macro bundle class, where `Type[A]` is `c.WeakTypeTag[A]`.
  */
final class CtorOfConstantAliasScala2Spec extends MacroSuite {

  group("Cross-Quotes (Scala 2): Type.CtorN.of in a macro bundle class") {

    test("Type.Ctor1/Ctor2/CtorK1.of an alias of Any build constructors applying to Any") {
      CtorOfConstantAliasFixtures.testConstantAliasCtors <==> Data.map(
        "Ctor1" -> Data("scala.Any"),
        "Ctor2" -> Data("scala.Any"),
        "CtorK1" -> Data("scala.Any")
      )
    }
  }
}
