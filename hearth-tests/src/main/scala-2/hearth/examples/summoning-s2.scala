package hearth
package examples
package summoning

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** Its only candidate is a macro that throws. */
trait Crashing[A]
object Crashing {

  implicit def crashing[A]: Crashing[A] = macro CrashingMacro.crash[A]
}

class CrashingMacro(val c: blackbox.Context) {

  def crash[A: c.WeakTypeTag]: c.Expr[Crashing[A]] =
    throw new IllegalStateException("the candidate's macro crashed")
}

/** Its only candidate is a macro expanding into definitions of its own: a `var`, a `lazy val` and an object. */
trait Described[A] {

  def describe: String
}
object Described {

  def instance[A](description: String): Described[A] = new Described[A] {

    def describe: String = description
  }

  implicit def described[A]: Described[A] = macro DescribedMacro.describe[A]
}

class DescribedMacro(val c: blackbox.Context) {
  import c.universe.*

  def describe[A: c.WeakTypeTag]: c.Tree =
    q"""{
      var visits = 0
      visits += 1
      lazy val prefix = "described"
      object Suffix { val value = "!" }
      _root_.hearth.examples.summoning.Described.instance[${weakTypeOf[A]}](prefix + " " + visits + Suffix.value)
    }"""
}

/** Its instance needs a [[Described]] of the wrapped type, which is expanded during the implicit search. */
final class Wrapped[A](val value: A)
object Wrapped {

  implicit def described[A](implicit inner: Described[A]): Described[Wrapped[A]] =
    Described.instance("wrapped " + inner.describe)
}
