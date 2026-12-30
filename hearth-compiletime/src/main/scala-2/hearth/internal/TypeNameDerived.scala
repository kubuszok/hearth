package hearth
package internal

import typename.TypeName

import scala.reflect.macros.blackbox

final private[internal] class TypeNameDerived[C <: blackbox.Context](val c: C)
    extends MacroCommonsScala2
    with TypeNameMacrosImpl
    with runtime.TypeNameMacros {

  def derived[A: c.WeakTypeTag]: c.Expr[TypeName[A]] = deriveTypeName[A]
}

/** Registered as the implementation of the macros of `TypeName` - not meant to be used directly. */
final class TypeNameMacrosFactoryImpl extends runtime.TypeNameMacrosFactory {

  def apply(c0: blackbox.Context): runtime.TypeNameMacros { val c: c0.type } = new TypeNameDerived[c0.type](c0)
}
