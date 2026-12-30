package hearth
package internal
package runtime

import scala.reflect.macros.blackbox

/** The macros of [[JDKVersion]] and [[ScalaVersion]], implemented in hearth-compiletime - not meant to be used
  * directly.
  */
trait VersionsMacros {

  val c: blackbox.Context

  def compiletimeJDKVersion: c.Expr[JDKVersion]
  def scalaVersionByCompileTime: c.Expr[ScalaVersion]
}

/** Registered by hearth-compiletime as a `java.util.ServiceLoader` service. */
trait VersionsMacrosFactory {

  def apply(c0: blackbox.Context): VersionsMacros { val c: c0.type }
}

/** The bundle that the macros of [[JDKVersion]] and [[ScalaVersion]] point to: forwards to [[VersionsMacros]], loaded
  * once per macro class loader.
  */
final private[hearth] class VersionsMacrosBundle(val c: blackbox.Context) {

  private def macros: VersionsMacros { val c: VersionsMacrosBundle.this.c.type } =
    MacroImplementationLoader
      .instantiate(VersionsMacrosBundle.factory, VersionsMacrosBundle.macrosOf)(_(c))
      .fold(c.abort(c.enclosingPosition, _), identity)

  def compiletimeJDKVersion: c.Expr[JDKVersion] = macros.compiletimeJDKVersion
  def scalaVersionByCompileTime: c.Expr[ScalaVersion] = macros.scalaVersionByCompileTime
}
private[hearth] object VersionsMacrosBundle {

  private val macrosOf = "hearth.JDKVersion and hearth.ScalaVersion"

  private lazy val factory: Either[String, VersionsMacrosFactory] =
    MacroImplementationLoader.load(macrosOf)(
      java.util.ServiceLoader.load(classOf[VersionsMacrosFactory], classOf[VersionsMacrosFactory].getClassLoader)
    )
}
