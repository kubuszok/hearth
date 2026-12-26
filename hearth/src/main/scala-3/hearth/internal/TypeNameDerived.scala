package hearth
package internal

import typename.TypeName

import scala.quoted.*

final private[internal] class TypeNameDerived(q: Quotes) extends MacroCommonsScala3(using q), TypeNameMacros

/** Macro implementation of `TypeName.derived` - not meant to be called directly. */
object TypeNameDerived {

  def derived[A: Type](using q: Quotes): Expr[TypeName[A]] =
    new TypeNameDerived(q).deriveTypeName[A]
}
