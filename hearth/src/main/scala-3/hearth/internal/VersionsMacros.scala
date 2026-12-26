package hearth
package internal

import scala.quoted.*

final private[internal] class VersionsMacros(val q: Quotes) extends MacroCommonsScala3(using q), VersionsMacrosImpl

/** Macro implementations of `JDKVersion.compiletimeJDKVersion` and `ScalaVersion.byCompileTime` - not meant to be
  * called directly.
  */
object VersionsMacros {

  def compiletimeJDKVersionImpl(using q: Quotes): Expr[JDKVersion] = new VersionsMacros(q).jdkVersionByJVMCompileTime
  def byCompileTimeImpl(using q: Quotes): Expr[ScalaVersion] = new VersionsMacros(q).scalaVersionByJVMCompileTime
}
