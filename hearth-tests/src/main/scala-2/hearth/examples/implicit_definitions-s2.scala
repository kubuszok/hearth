package hearth
package examples
package implicitdefinitions

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** Summons an implicit with a macro, expanded where the code calling it is typed. */
object SummonedByMacro {

  def apply[A]: A = macro SummonedByMacroImpl.summon[A]
}

class SummonedByMacroImpl(val c: blackbox.Context) {

  def summon[A: c.WeakTypeTag]: c.Tree = {
    val found = c.inferImplicitValue(c.weakTypeOf[A])
    if (found.isEmpty) c.abort(c.enclosingPosition, s"No implicit ${c.weakTypeOf[A]} found")
    else found
  }
}
