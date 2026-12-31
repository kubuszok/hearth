package hearth
package examples
package nesting

/** Provided by a macro which reports the macro expansions it is nested in. */
final case class NestingProbe[A](enclosingMacros: List[String])
object NestingProbe {

  @CrossMacro
  implicit def probe[A]: NestingProbe[A] = CrossMacroBundle[EnvironmentFixturesBundle](_.nestingProbe[A])
}
