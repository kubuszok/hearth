package hearth

private[hearth] trait LanguageVersionCompanionCompat { this: LanguageVersion.type =>

  /** Against which version of Hearth the library was compiled. */
  val byHearth: LanguageVersion = LanguageVersion.Scala3
}

private[hearth] trait JDKVersionsCompanionCompat { this: JDKVersion.type =>

  inline def compiletimeJDKVersion: JDKVersion = ${ internal.runtime.VersionsMacrosProxy.compiletimeJDKVersion }
}

private[hearth] trait ScalaVersionsCompanionCompat { this: ScalaVersion.type =>

  inline def byCompileTime: ScalaVersion = ${ internal.runtime.VersionsMacrosProxy.scalaVersionByCompileTime }
}
