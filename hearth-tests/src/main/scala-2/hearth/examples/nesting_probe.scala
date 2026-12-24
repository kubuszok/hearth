package hearth
package examples
package nesting

import scala.language.experimental.macros

/** Provided by a macro which reports the macro expansions it is nested in. */
final case class NestingProbe[A](enclosingMacros: List[String])
object NestingProbe {

  implicit def probe[A]: NestingProbe[A] = macro EnvironmentFixtures.nestingProbeImpl[A]
}
