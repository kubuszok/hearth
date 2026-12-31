package hearth
package crossquotes

import hearth.data.Data

/** Code that only the typed (symbol-aware) Scala 3 cross-quotes can compile: the untyped rewriting would also rewrite
  * the lookalike `Expr.quote`/`Expr.splice`/`Type.of` calls below.
  */
@CrossMacroBundle
trait CrossQuotesTypedFixturesImpl { this: MacroCommons =>

  private def lookalikeQuoteAndSplice: Int = {
    object Expr {
      def quote[A](a: => A): List[A] = List(a)
      def splice[A](a: A): A = a
    }
    Expr.quote(Expr.splice(20)).head + 1
  }

  private def lookalikeTypeOf: String = {
    object Type {
      def of[A]: String = "lookalike Type.of"
    }
    Type.of[Int]
  }

  def testLookalikes[A: Type](value: Expr[A]): Expr[Data] = {
    def quoteAndSplice = Expr(lookalikeQuoteAndSplice)
    def typeOf = Expr(lookalikeTypeOf)
    def real: Expr[String] = Expr.quote(Expr.splice(value).toString + "!")
    Expr.quote {
      Data.map(
        "lookalike Expr.quote/Expr.splice" -> Data(Expr.splice(quoteAndSplice)),
        "lookalike Type.of" -> Data(Expr.splice(typeOf)),
        "Cross-Quotes next to them" -> Data(Expr.splice(real))
      )
    }
  }
}
