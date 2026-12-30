package hearth
package typename

import scala.language.experimental.macros

private[typename] trait TypeNameCompanion {

  implicit def derived[A]: TypeName[A] = macro internal.runtime.TypeNameMacrosBundle.derived[A]
}
