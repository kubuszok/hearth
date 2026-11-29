package hearth
package typed
package elsewhere

import hearth.data.Data
import hearth.typed.TypesFixtures.testMethodsAvailableAtCallSite

object FromOtherPackage {
  def fromOtherPackage: Data = testMethodsAvailableAtCallSite[access.AccessModifiers.Owner]
}
