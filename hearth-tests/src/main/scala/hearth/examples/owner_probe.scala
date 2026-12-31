package hearth
package examples
package owners

/** Provided by a macro which tells whether it is expanded inside the definition recorded in [[OwnerRecord]]. */
final case class OwnerProbe[A](insideRecordedOwner: Boolean)
object OwnerProbe {

  // Whitebox: Scala 2 expands a blackbox implicit macro only after the search that chose it has ended.
  @CrossMacro
  implicit def probe[A]: OwnerProbe[A] = CrossMacroBundle[EnvironmentFixturesBundle].whitebox(_.ownerProbe[A])
}
