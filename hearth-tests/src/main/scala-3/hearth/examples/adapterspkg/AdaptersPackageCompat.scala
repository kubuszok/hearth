package hearth.examples.adapterspkg

import hearth.data.Data

// Mixed into this package's package object, which Scala 3 has to complete to resolve `hearth.MacroAdapters`.
@hearth.MacroAdapters
private[adapterspkg] trait AdaptersPackageCompat {

  inline def fromPackageObject: Data = hearth.MacroAdapters.forward[hearth.MacroAdaptersFixtures]("noParameters")
}
