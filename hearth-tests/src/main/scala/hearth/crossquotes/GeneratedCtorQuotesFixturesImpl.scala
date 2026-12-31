package hearth
package crossquotes

import hearth.data.Data
import hearth.examples.userctors.*

/** Generated user-defined type constructors used as evidences by Cross-Quotes (typed rewriting only). */
@CrossMacroBundle
trait GeneratedCtorQuotesFixturesImpl extends GeneratedCtorFixturesImpl { this: MacroCommons =>

  def testUserCtorsInQuotes: Expr[Data] = {
    implicit val G: CtorK2[Alg] = CtorK2.of[Alg]
    implicit val H: CtorKK[BiAlg] = CtorKK.of[BiAlg]
    usingUserCtors[Alg, BiAlg]
  }

  private def usingUserCtors[G[_[_], _], H[_[_], _[_]]](implicit G: CtorK2[G], H: CtorKK[H]): Expr[Data] = {
    implicit val Int: Type[Int] = Type.of[Int]
    val typeOf = Expr(Type.of[Either[G[Option, Int], H[Some, Option]]].plainPrint)
    val ofTypeParameter = Expr(CtorK2.of[G].apply[List, Int].plainPrint)
    val nested = Expr.quote {
      val inner: Option[H[Option, Some]] = None
      Expr.splice {
        val innerTypeOf = Expr(Type.of[H[Option, Some]].plainPrint)
        Expr.quote(Expr.splice(innerTypeOf) + " " + inner.isEmpty.toString)
      }
    }
    Expr.quote {
      val value: Option[G[Option, Int]] = None
      val lambda: H[List, List] => String = (_: H[List, List]) => "lambda"
      val anonymous = new ContainerK2[G] {
        def value: String = "anonymous class"
      }
      Data.map(
        "Type.of" -> Data(Expr.splice(typeOf)),
        "of a type parameter" -> Data(Expr.splice(ofTypeParameter)),
        "Expr.quote" -> Data(value.isEmpty),
        "lambda" -> Data(lambda.toString.nonEmpty),
        "anonymous class" -> Data(anonymous.value),
        "nested" -> Data(Expr.splice(nested))
      )
    }
  }
}
