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
