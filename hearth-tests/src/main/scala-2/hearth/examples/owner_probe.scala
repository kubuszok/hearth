package hearth
package examples
package owners

import scala.language.experimental.macros
import scala.reflect.macros.whitebox

/** Provided by a macro which tells whether it is expanded inside the definition recorded in [[OwnerRecord]]. */
final case class OwnerProbe[A](insideRecordedOwner: Boolean)
object OwnerProbe {

  // Whitebox: Scala 2 expands a blackbox implicit macro only after the search that chose it has ended.
  implicit def probe[A]: OwnerProbe[A] = macro OwnerProbeFixtures.ownerProbeImpl[A]
}

final private class OwnerProbeFixtures(val c: whitebox.Context)
    extends MacroCommonsScala2
    with EnvironmentFixturesImpl {

  def ownerProbeImpl[A: c.WeakTypeTag]: c.Expr[OwnerProbe[A]] = ownerProbe[A]
}
