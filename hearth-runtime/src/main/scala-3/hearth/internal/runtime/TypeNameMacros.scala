package hearth
package internal
package runtime

import typename.TypeName

import scala.quoted.*

/** The macros of [[TypeName]], implemented in hearth-compiletime - not meant to be used directly. */
trait TypeNameMacros {

  def derived[A: Type]: Expr[TypeName[A]]
}

/** Registered by hearth-compiletime as a `java.util.ServiceLoader` service. */
trait TypeNameMacrosFactory {

  def apply(q: Quotes): TypeNameMacros
}

/** What `TypeName`'s macros splice: loads [[TypeNameMacros]] once per macro class loader - not meant to be called
  * directly.
  */
object TypeNameMacrosProxy {

  private val macrosOf = "hearth.typename.TypeName"

  private lazy val factory: Either[String, TypeNameMacrosFactory] =
    MacroImplementationLoader.load(macrosOf)(
      java.util.ServiceLoader.load(classOf[TypeNameMacrosFactory], classOf[TypeNameMacrosFactory].getClassLoader)
    )

  private def macros(using q: Quotes): TypeNameMacros =
    MacroImplementationLoader.instantiate(factory, macrosOf)(_(q)).fold(q.reflect.report.errorAndAbort(_), identity)

  def derived[A: Type](using Quotes): Expr[TypeName[A]] = macros.derived[A]
}
