package hearth
package crossquotes

import scala.quoted.*

/** A plain macro (not using Hearth) defined in the same module as the fixtures calling it inside `Expr.quote`: it reads
  * the trees of its arguments, as configuration DSLs do.
  */
object ConfigDsl {

  /** Accepts only a string literal. */
  inline def describe(inline config: String): String = ${ describeImpl('config) }

  /** Accepts only a type that is not a type parameter. */
  inline def requireConcrete[A]: String = ${ requireConcreteImpl[A] }

  private def describeImpl(config: Expr[String])(using Quotes): Expr[String] = config.value match {
    case Some(value) => Expr(s"config: $value")
    case None        => quotes.reflect.report.errorAndAbort(s"Unsupported config: ${config.show}")
  }

  private def requireConcreteImpl[A: Type](using Quotes): Expr[String] = {
    import quotes.reflect.*
    val symbol = TypeRepr.of[A].typeSymbol
    if symbol.isTypeParam then report.errorAndAbort(s"Type parameter: ${symbol.name}")
    else Expr("concrete")
  }
}
