package hearth.examples.adapterspkg

import hearth.data.Data

import scala.language.experimental.macros

// Mixed into this package's package object, which Scala 3 has to complete to resolve `hearth.MacroAdapters`.
@hearth.MacroAdapters
private[adapterspkg] trait AdaptersPackageCompat {

  def fromPackageObject: Data = hearth.MacroAdapters.forward[hearth.MacroAdaptersFixtures]("noParameters")
}
