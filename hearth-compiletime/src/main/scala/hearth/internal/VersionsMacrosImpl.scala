package hearth
package internal

private[hearth] trait VersionsMacrosImpl { this: MacroCommons =>

  def scalaVersionByCompileTime: Expr[ScalaVersion] =
    Expr(Environment.currentScalaVersion)

  def compiletimeJDKVersion: Expr[JDKVersion] =
    Expr(Environment.currentJDKVersion)
}
