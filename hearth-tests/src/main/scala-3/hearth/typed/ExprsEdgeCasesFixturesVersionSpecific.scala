package hearth
package typed

import hearth.data.Data

@CrossMacroBundle
private[typed] trait ExprsEdgeCasesFixturesScala3Impl { this: MacroCommonsScala3 =>

  def testIArrayRoundtrip: Expr[Data] = {
    given scala.quoted.Quotes = quotes
    implicit val intType: Type[Int] = Type.of[Int]
    val encoded = Expr(IArray[Int](1, 2, 3))
    val decoded = Expr(Expr.unapply(encoded).fold("<not decoded>")(_.mkString("IArray(", ", ", ")")))
    '{
      Data.map(
        "decoded" -> Data($decoded),
        "runtime" -> Data($encoded.mkString("IArray(", ", ", ")"))
      )
    }
  }
}

trait ExprsEdgeCasesFixturesVersionSpecific {

  @CrossMacro
  def testIArrayRoundtrip: Data = CrossMacroBundle[ExprsEdgeCasesFixturesScala3Impl](_.testIArrayRoundtrip)
}
