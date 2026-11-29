package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[TypesFixturesImpl]] */
final class TypeAvailabilityScala3Spec extends MacroSuite {

  import TypeAvailabilityScala3Spec.*

  private val atCallSiteOnly = Data.map(
    "Everywhere" -> Data(false),
    "AtCallSite" -> Data(true),
    "Anywhere" -> Data(true)
  )

  group("typed.Types") {

    group("method Type.isAvailable(AtCallSite) of a non-public Scala 3 enum") {

      test("is true for a private enum and its cases referred to from a method of the enum's owner") {
        PrivateEnumOwner.privateEnumFromMethod <==> atCallSiteOnly
        PrivateEnumOwner.privateEnumCaseFromMethod <==> atCallSiteOnly
      }

      test("is true for a package-private enum case referred to from a method of the enum's owner") {
        PrivateEnumOwner.packagePrivateEnumCaseFromMethod <==> atCallSiteOnly
      }
    }

    group("method Type.isAvailable(AtCallSite) of a top-level private type") {

      test("is true in its own file and in other files of its package") {
        access.FromTheSameFile.fromTheSameFile <==> atCallSiteOnly
        access.FromAnotherFile.fromAnotherFile <==> atCallSiteOnly
      }
    }
  }
}
object TypeAvailabilityScala3Spec {

  object PrivateEnumOwner {
    private enum PrivateEnum {
      case Case1, Case2
    }
    private[typed] enum PackagePrivateEnum {
      case Case1
    }

    def privateEnumFromMethod: Data = TypesFixtures.testAvailability[PrivateEnum]
    def privateEnumCaseFromMethod: Data = TypesFixtures.testAvailability[PrivateEnum.Case1.type]
    def packagePrivateEnumCaseFromMethod: Data = TypesFixtures.testAvailability[PackagePrivateEnum.Case1.type]
  }
}
