package hearth
package typed
package access
package sub

import hearth.data.Data
import hearth.typed.TypesFixtures.testMethodsAvailableAtCallSite

object FromSubpackage {
  def fromSubpackage: Data = testMethodsAvailableAtCallSite[AccessModifiers.Owner]
}
