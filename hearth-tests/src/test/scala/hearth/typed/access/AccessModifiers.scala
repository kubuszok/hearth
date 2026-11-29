package hearth
package typed
package access

import hearth.data.Data
import hearth.typed.TypesFixtures.testMethodsAvailableAtCallSite

/** Members of every access kind, asked about from places where Scala allows or refuses to refer to them. */
@scala.annotation.nowarn
object AccessModifiers {

  class Owner {
    def publicDef: Int = 1
    private def privateDef: Int = 1
    protected def protectedDef: Int = 1
    private[access] def packagePrivateDef: Int = 1
    protected[access] def packageProtectedDef: Int = 1
    private[AccessModifiers] def enclosingObjectPrivateDef: Int = 1

    def fromMethod: Data = testMethodsAvailableAtCallSite[Owner]
    val fromVal: Data = testMethodsAvailableAtCallSite[Owner]
    lazy val fromLazyVal: Data = testMethodsAvailableAtCallSite[Owner]
    def fromLambda: Data = (() => testMethodsAvailableAtCallSite[Owner])()
    def fromLocalMethod: Data = {
      def local: Data = testMethodsAvailableAtCallSite[Owner]
      local
    }

    object NestedObject {
      def fromNestedObject: Data = testMethodsAvailableAtCallSite[Owner]
    }
    class NestedClass {
      def fromNestedClass: Data = testMethodsAvailableAtCallSite[Owner]
    }
  }
  object Owner {
    def fromCompanionObject: Data = testMethodsAvailableAtCallSite[Owner]

    object NestedInCompanion {
      def fromObjectNestedInCompanion: Data = testMethodsAvailableAtCallSite[Owner]
    }
  }

  object ObjectOwner {
    def publicDef: Int = 1
    private def privateDef: Int = 1
    protected def protectedDef: Int = 1
    private[access] def packagePrivateDef: Int = 1
    protected[access] def packageProtectedDef: Int = 1
    private[AccessModifiers] def enclosingObjectPrivateDef: Int = 1

    def fromMethod: Data = testMethodsAvailableAtCallSite[ObjectOwner.type]

    object NestedObject {
      def fromNestedObject: Data = testMethodsAvailableAtCallSite[ObjectOwner.type]
    }
  }
  class ObjectOwner {
    def fromCompanionClass: Data = testMethodsAvailableAtCallSite[ObjectOwner.type]
  }

  class Subclass extends Owner {
    def fromSubclass: Data = testMethodsAvailableAtCallSite[Owner]
  }

  object Sibling {
    def fromSibling: Data = testMethodsAvailableAtCallSite[Owner]
  }

  class Outer {
    class Inner {
      def publicDef: Int = 1
      private def privateDef: Int = 1
      protected def protectedDef: Int = 1
      private[Outer] def outerPrivateDef: Int = 1
    }

    def fromOuter: Data = testMethodsAvailableAtCallSite[Inner]
  }
}

object OutsideOfEnclosingObject {
  def fromOutside: Data = testMethodsAvailableAtCallSite[AccessModifiers.Owner]
}
