package hearth
package examples
package summoning

import scala.quoted.*

final case class Boxed[A](value: A)
object Boxed {

  given encoder[A](using item: Encoder[A]): Encoder[Boxed[A]] with {
    def encode(value: Boxed[A]): String = s"Boxed(${item.encode(value.value)})"
  }
}

/** Its only candidate is a macro that throws. */
trait Crashing[A]
object Crashing {

  inline given crashing[A]: Crashing[A] = ${ CrashingMacro.crash[A] }
}

object CrashingMacro {

  def crash[A: Type](using Quotes): Expr[Crashing[A]] =
    throw new IllegalStateException("the candidate's macro crashed")
}
