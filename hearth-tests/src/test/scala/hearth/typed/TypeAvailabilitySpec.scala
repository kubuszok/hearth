package hearth
package typed

import hearth.data.Data
import hearth.examples.intersections.And

/** Macro implementation is in [[TypesFixturesImpl]] */
final class TypeAvailabilitySpec extends MacroSuite {

  import TypeAvailabilitySpec.*

  private val atCallSiteOnly = Data.map(
    "Everywhere" -> Data(false),
    "AtCallSite" -> Data(true),
    "Anywhere" -> Data(true)
  )

  group("typed.Types") {

    group("method Type.isAvailable(AtCallSite) of a non-public type") {

      test("is true for a private type referred to from a method of its owner") {
        PrivateTypesOwner.privateClassFromMethod <==> atCallSiteOnly
        PrivateTypesOwner.privateSealedTraitFromMethod <==> atCallSiteOnly
      }

      test("is true for a package-private type referred to from a method of its owner") {
        PrivateTypesOwner.packagePrivateClassFromMethod <==> atCallSiteOnly
      }

      test("is true for a private type referred to from a val of its owner") {
        PrivateTypesOwner.privateClassFromVal <==> atCallSiteOnly
      }

      test("is true for a private type referred to from an object nested in its owner") {
        PrivateTypesOwner.Nested.privateClassFromNested <==> atCallSiteOnly
      }

      test("is true for a private type of an object referred to from its companion class") {
        new PrivateTypesOwner().privateClassFromCompanion <==> atCallSiteOnly
      }

      test("is true for a protected type referred to from its owner, but not from a subclass of its owner") {
        new ProtectedTypesOwner().protectedClassFromOwner <==> atCallSiteOnly
        new ProtectedTypesOwnerSubclass().protectedClassFromSubclass <==> Data.map(
          "Everywhere" -> Data(false),
          "AtCallSite" -> Data(false),
          "Anywhere" -> Data(true)
        )
      }
    }

    group("method Type.isAvailable of an intersection") {

      test("is true where all of its members are available") {
        TypesFixtures.testAvailability[And[PublicTrait, OtherPublicTrait]] <==> Data.map(
          "Everywhere" -> Data(true),
          "AtCallSite" -> Data(true),
          "Anywhere" -> Data(true)
        )
        PrivateTypesOwner.intersectionWithPrivateTraitFromMethod <==> atCallSiteOnly
      }
    }
  }
}
object TypeAvailabilitySpec {

  trait PublicTrait
  trait OtherPublicTrait

  object PrivateTypesOwner {
    private class PrivateClass
    sealed private trait PrivateSealedTrait
    private[typed] class PackagePrivateClass

    def privateClassFromMethod: Data = TypesFixtures.testAvailability[PrivateClass]
    def privateSealedTraitFromMethod: Data = TypesFixtures.testAvailability[PrivateSealedTrait]
    def packagePrivateClassFromMethod: Data = TypesFixtures.testAvailability[PackagePrivateClass]
    def intersectionWithPrivateTraitFromMethod: Data =
      TypesFixtures.testAvailability[And[PublicTrait, PrivateSealedTrait]]

    val privateClassFromVal: Data = TypesFixtures.testAvailability[PrivateClass]

    object Nested {
      def privateClassFromNested: Data = TypesFixtures.testAvailability[PrivateClass]
    }
  }
  class PrivateTypesOwner {
    def privateClassFromCompanion: Data = TypesFixtures.testAvailability[PrivateTypesOwner.PrivateClass]
  }

  class ProtectedTypesOwner {
    protected class ProtectedClass

    def protectedClassFromOwner: Data = TypesFixtures.testAvailability[ProtectedClass]
  }
  class ProtectedTypesOwnerSubclass extends ProtectedTypesOwner {
    def protectedClassFromSubclass: Data = TypesFixtures.testAvailability[ProtectedClass]
  }
}
