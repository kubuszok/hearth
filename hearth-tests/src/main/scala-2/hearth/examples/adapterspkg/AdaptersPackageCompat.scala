package hearth.examples.adapterspkg

import scala.language.experimental.macros

// The Scala 2 counterpart of the Scala 3 fixture: a holder mixed into its own package's package object.
@hearth.MacroAdapters
private[adapterspkg] trait AdaptersPackageCompat {

  def fromPackageObject: hearth.data.Data =
    hearth.MacroAdapters.forward[hearth.MacroAdaptersFixtures]("noParameters")
}
