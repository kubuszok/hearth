package hearth
package internal
package runtime

import typename.TypeName

import scala.reflect.macros.blackbox

/** The macros of [[TypeName]], implemented in hearth-compiletime - not meant to be used directly. */
trait TypeNameMacros {

  val c: blackbox.Context

  def derived[A: c.WeakTypeTag]: c.Expr[TypeName[A]]
}

/** Registered by hearth-compiletime as a `java.util.ServiceLoader` service. */
trait TypeNameMacrosFactory {

  def apply(c0: blackbox.Context): TypeNameMacros { val c: c0.type }
}

/** The bundle that `TypeName`'s macros point to: forwards to [[TypeNameMacros]], loaded once per macro class loader. */
final private[hearth] class TypeNameMacrosBundle(val c: blackbox.Context) {

  private def macros: TypeNameMacros { val c: TypeNameMacrosBundle.this.c.type } =
    MacroImplementationLoader
      .instantiate(TypeNameMacrosBundle.factory, TypeNameMacrosBundle.macrosOf)(_(c))
      .fold(c.abort(c.enclosingPosition, _), identity)

  def derived[A: c.WeakTypeTag]: c.Expr[TypeName[A]] = macros.derived[A]
}
private[hearth] object TypeNameMacrosBundle {

  private val macrosOf = "hearth.typename.TypeName"

  private lazy val factory: Either[String, TypeNameMacrosFactory] =
    MacroImplementationLoader.load(macrosOf)(
      java.util.ServiceLoader.load(classOf[TypeNameMacrosFactory], classOf[TypeNameMacrosFactory].getClassLoader)
    )
}
