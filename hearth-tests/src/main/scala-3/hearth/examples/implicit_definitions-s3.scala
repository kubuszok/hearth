package hearth
package examples
package implicitdefinitions

import scala.quoted.*

/** Summons an implicit with a macro, expanded where the code calling it is typed. */
object SummonedByMacro {

  inline def apply[A]: A = ${ summon[A] }

  private def summon[A: Type](using Quotes): Expr[A] =
    Expr.summon[A].getOrElse(quotes.reflect.report.errorAndAbort(s"No implicit ${Type.show[A]} found"))
}
