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

/** Its only candidate is inlined with definitions of its own: a `var` and a `lazy val`. */
trait Described[A] {

  def describe: String
}
object Described {

  def instance[A](description: String): Described[A] = new Described[A] {

    def describe: String = description
  }

  inline given described[A]: Described[A] = {
    var visits = 0
    visits += 1
    lazy val prefix = "described"
    instance[A](prefix + " " + visits + "!")
  }
}

/** Its instance needs a [[Described]] of the wrapped type, which is inlined during the implicit search. */
final class Wrapped[A](val value: A)
object Wrapped {

  given described[A](using inner: Described[A]): Described[Wrapped[A]] =
    Described.instance("wrapped " + inner.describe)
}
