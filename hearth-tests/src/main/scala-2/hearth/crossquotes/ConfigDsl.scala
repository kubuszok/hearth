package hearth
package crossquotes

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** A plain macro (not using Hearth) defined in the same module as the fixtures calling it inside `Expr.quote`: it reads
  * the trees of its arguments, as configuration DSLs do.
  */
object ConfigDsl {

  /** Accepts only a string literal. */
  def describe(config: String): String = macro ConfigDslMacros.describeImpl

  /** Accepts only a type that is not a type parameter. */
  def requireConcrete[A]: String = macro ConfigDslMacros.requireConcreteImpl[A]
}

final private class ConfigDslMacros(val c: blackbox.Context) {
  import c.universe.*

  def describeImpl(config: c.Expr[String]): c.Expr[String] = config.tree match {
    case Literal(Constant(value: String)) => c.Expr[String](Literal(Constant(s"config: $value")))
    case other                            => c.abort(c.enclosingPosition, s"Unsupported config: ${showCode(other)}")
  }

  def requireConcreteImpl[A: c.WeakTypeTag]: c.Expr[String] = {
    val symbol = weakTypeOf[A].typeSymbol
    if (symbol.isType && symbol.asType.isParameter) c.abort(c.enclosingPosition, s"Type parameter: $symbol")
    else c.Expr[String](Literal(Constant("concrete")))
  }
}
