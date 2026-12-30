package hearth

private[hearth] trait LanguageVersionCompanionCompat { this: LanguageVersion.type =>

  /** Against which version of Hearth the library was compiled. */
  val byHearth: LanguageVersion = LanguageVersion.Scala2_13
}

import scala.language.experimental.macros

private[hearth] trait JDKVersionsCompanionCompat { this: JDKVersion.type =>

  def compiletimeJDKVersion: JDKVersion = macro internal.runtime.VersionsMacrosBundle.compiletimeJDKVersion
}

private[hearth] trait ScalaVersionsCompanionCompat { this: ScalaVersion.type =>

  def byCompileTime: ScalaVersion = macro internal.runtime.VersionsMacrosBundle.scalaVersionByCompileTime
}
