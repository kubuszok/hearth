package hearth
package internal

import typename.TypeName

import hearth.internal.runtime.{TypeNameMacros, TypeNameMacrosFactory}

import scala.quoted.*

final private[internal] class TypeNameDerived(q: Quotes)
    extends MacroCommonsScala3(using q),
      TypeNameMacrosImpl,
      TypeNameMacros {

  def derived[A: Type]: Expr[TypeName[A]] = deriveTypeName[A]
}

/** Registered as the implementation of the macros of `TypeName` - not meant to be used directly. */
final class TypeNameMacrosFactoryImpl extends TypeNameMacrosFactory {

  def apply(q: Quotes): TypeNameMacros = new TypeNameDerived(q)
}
