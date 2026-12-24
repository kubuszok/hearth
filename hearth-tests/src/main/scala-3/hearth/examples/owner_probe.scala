package hearth
package examples
package owners

/** Provided by a macro which tells whether it is expanded inside the definition recorded in [[OwnerRecord]]. */
final case class OwnerProbe[A](insideRecordedOwner: Boolean)
object OwnerProbe {

  inline given probe[A]: OwnerProbe[A] = ${ EnvironmentFixtures.ownerProbeImpl[A] }
}
