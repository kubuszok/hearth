package hearth
package internal
package runtime

import scala.quoted.*

/** The macros of [[JDKVersion]] and [[ScalaVersion]], implemented in hearth-compiletime - not meant to be used
  * directly.
  */
trait VersionsMacros {

  def compiletimeJDKVersion: Expr[JDKVersion]
  def scalaVersionByCompileTime: Expr[ScalaVersion]
}

/** Registered by hearth-compiletime as a `java.util.ServiceLoader` service. */
trait VersionsMacrosFactory {

  def apply(q: Quotes): VersionsMacros
}

/** What the macros of [[JDKVersion]] and [[ScalaVersion]] splice: loads [[VersionsMacros]] once per macro class loader.
  * Not meant to be called directly.
  */
object VersionsMacrosProxy {

  private val macrosOf = "hearth.JDKVersion and hearth.ScalaVersion"

  private lazy val factory: Either[String, VersionsMacrosFactory] =
    MacroImplementationLoader.load(macrosOf)(
      java.util.ServiceLoader.load(classOf[VersionsMacrosFactory], classOf[VersionsMacrosFactory].getClassLoader)
    )

  private def macros(using q: Quotes): VersionsMacros =
    MacroImplementationLoader.instantiate(factory, macrosOf)(_(q)).fold(q.reflect.report.errorAndAbort(_), identity)

  def compiletimeJDKVersion(using Quotes): Expr[JDKVersion] = macros.compiletimeJDKVersion
  def scalaVersionByCompileTime(using Quotes): Expr[ScalaVersion] = macros.scalaVersionByCompileTime
}
