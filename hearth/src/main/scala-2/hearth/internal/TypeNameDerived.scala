package hearth
package internal

import typename.TypeName

import scala.reflect.macros.blackbox

final private[hearth] class TypeNameDerived(val c: blackbox.Context) extends MacroCommonsScala2 with TypeNameMacros {

  def derivedImpl[A: c.WeakTypeTag]: c.Expr[TypeName[A]] = deriveTypeName[A]
}
