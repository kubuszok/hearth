package hearth
package typed
package access

import hearth.data.Data
import hearth.typed.TypesFixtures.testMethodsAvailableAtCallSite

@scala.annotation.nowarn
object ObjectPrivate {

  class Owner {
    private[this] def privateThisDef: Int = 1
    protected[this] def protectedThisDef: Int = 1

    def fromMethod: Data = testMethodsAvailableAtCallSite[Owner]
  }
  object Owner {
    def fromCompanionObject: Data = testMethodsAvailableAtCallSite[Owner]
  }

  object Elsewhere {
    def fromElsewhere: Data = testMethodsAvailableAtCallSite[Owner]
  }
}
