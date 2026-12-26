package hearth
package internal

private[hearth] trait VersionsMacrosImpl { this: MacroCommons =>

  def scalaVersionByJVMCompileTime: Expr[ScalaVersion] =
    Expr(Environment.currentScalaVersion)

  def jdkVersionByJVMCompileTime: Expr[JDKVersion] =
    Expr(Environment.currentJDKVersion)
}
