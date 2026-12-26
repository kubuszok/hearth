package hearth
package internal

import scala.reflect.macros.blackbox

final private[hearth] class VersionsMacros(val c: blackbox.Context) extends MacroCommonsScala2 with VersionsMacrosImpl {

  def scalaVersionByJVMCompileTimeImpl: c.Expr[ScalaVersion] =
    scalaVersionByJVMCompileTime

  def jdkVersionByJVMCompileTimeImpl: c.Expr[JDKVersion] =
    jdkVersionByJVMCompileTime
}
