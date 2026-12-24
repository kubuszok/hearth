package hearth.examples.adapterspkg

// Mixed into this package's package object. Resolving `hearth` in `@hearth.MacroAdapters` goes through that package
// object's members, so typing the annotation here, before the package object, was a cyclic reference. With an import
// above the trait the cycle does not occur, hence the fully qualified names.
@hearth.MacroAdapters
private[adapterspkg] trait AdaptersPackageCompat {

  inline def fromPackageObject: hearth.data.Data =
    hearth.MacroAdapters.forward[hearth.MacroAdaptersFixtures]("noParameters")
}
