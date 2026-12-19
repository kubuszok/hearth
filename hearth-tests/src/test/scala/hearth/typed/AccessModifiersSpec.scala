package hearth
package typed

import hearth.data.Data
import hearth.typed.access.*

/** Macro implementation is in [[TypesFixturesImpl]] */
final class AccessModifiersSpec extends MacroSuite {

  private def availability(
      privateDef: Boolean,
      protectedDef: Boolean,
      packagePrivateDef: Boolean,
      packageProtectedDef: Boolean,
      enclosingObjectPrivateDef: Boolean
  ): Data = Data.map(
    "publicDef" -> Data(true),
    "privateDef" -> Data(privateDef),
    "protectedDef" -> Data(protectedDef),
    "packagePrivateDef" -> Data(packagePrivateDef),
    "packageProtectedDef" -> Data(packageProtectedDef),
    "enclosingObjectPrivateDef" -> Data(enclosingObjectPrivateDef)
  )

  private val everything = availability(
    privateDef = true,
    protectedDef = true,
    packagePrivateDef = true,
    packageProtectedDef = true,
    enclosingObjectPrivateDef = true
  )

  group("typed.Methods") {

    group("method Method.visibilityString") {
      import TypesFixtures.{testCaseFieldVisibilities, testMethodVisibilities}

      test("is the visibility modifier as written in the source") {
        testMethodVisibilities[AccessModifiers.Owner] <==> Data.map(
          "publicDef" -> Data("public"),
          "privateDef" -> Data("private"),
          "protectedDef" -> Data("protected"),
          "packagePrivateDef" -> Data("private[access]"),
          "packageProtectedDef" -> Data("protected[access]"),
          "enclosingObjectPrivateDef" -> Data("private[AccessModifiers]")
        )
      }

      test("is the declared visibility of a non-public case field, also where it is read by a synthetic accessor") {
        def field(visibility: String, isPrivate: Boolean, privateWithin: String = "<none>") =
          Data.map(
            "visibility" -> Data(visibility),
            "isPrivate" -> Data(isPrivate),
            "privateWithin" -> Data(privateWithin)
          )
        testCaseFieldVisibilities[examples.classes.ExampleCaseClassWithClassPrivateField] <==> Data.list(
          field("public", isPrivate = false),
          field("private", isPrivate = true)
        )
        testCaseFieldVisibilities[examples.classes.ExampleCaseClassWithPrivateField] <==> Data.list(
          field("public", isPrivate = false),
          field("private[hearth]", isPrivate = false, privateWithin = "hearth")
        )
      }
    }

    group("method Method.isAvailable(AtCallSite) of members of every access kind") {

      test("is true for all of them inside their owner class") {
        val owner = new AccessModifiers.Owner
        owner.fromMethod <==> everything
        owner.fromVal <==> everything
        owner.fromLazyVal <==> everything
        owner.fromLambda <==> everything
        owner.fromLocalMethod <==> everything
        owner.NestedObject.fromNestedObject <==> everything
        new owner.NestedClass().fromNestedClass <==> everything
      }

      test("is true for all of them inside the companion object of their owner class") {
        AccessModifiers.Owner.fromCompanionObject <==> everything
        AccessModifiers.Owner.NestedInCompanion.fromObjectNestedInCompanion <==> everything
      }

      test("is true for all of them inside their owner object and its companion class") {
        AccessModifiers.ObjectOwner.fromMethod <==> everything
        AccessModifiers.ObjectOwner.NestedObject.fromNestedObject <==> everything
        new AccessModifiers.ObjectOwner().fromCompanionClass <==> everything
      }

      test("is false for private and protected members in a subclass of their owner") {
        // A protected member could be selected in a subclass only on a value of the subclass' type.
        new AccessModifiers.Subclass().fromSubclass <==> availability(
          privateDef = false,
          protectedDef = false,
          packagePrivateDef = true,
          packageProtectedDef = true,
          enclosingObjectPrivateDef = true
        )
      }

      test("is false for private and protected members outside their owner, but inside the qualifying object") {
        AccessModifiers.Sibling.fromSibling <==> availability(
          privateDef = false,
          protectedDef = false,
          packagePrivateDef = true,
          packageProtectedDef = true,
          enclosingObjectPrivateDef = true
        )
      }

      test("is true only for package-qualified members outside the qualifying object, in the same package") {
        val packageOnly = availability(
          privateDef = false,
          protectedDef = false,
          packagePrivateDef = true,
          packageProtectedDef = true,
          enclosingObjectPrivateDef = false
        )
        OutsideOfEnclosingObject.fromOutside <==> packageOnly
        access.sub.FromSubpackage.fromSubpackage <==> packageOnly
      }

      test("is true only for public members in another package") {
        elsewhere.FromOtherPackage.fromOtherPackage <==> availability(
          privateDef = false,
          protectedDef = false,
          packagePrivateDef = false,
          packageProtectedDef = false,
          enclosingObjectPrivateDef = false
        )
      }

      test("is false for private and protected members of an inner class referred to from its outer class") {
        new AccessModifiers.Outer().fromOuter <==> Data.map(
          "publicDef" -> Data(true),
          "privateDef" -> Data(false),
          "protectedDef" -> Data(false),
          "outerPrivateDef" -> Data(true)
        )
      }

      test("follows Java rules for members of a Java class") {
        // Java's `protected` includes the package. Private methods of Java classes are not listed at all.
        examples.access.FromJavaPackage.fromJavaPackage <==> Data.map(
          "publicDef" -> Data(true),
          "protectedDef" -> Data(true),
          "packagePrivateDef" -> Data(true)
        )
        TypesFixtures.testMethodsAvailableAtCallSite[examples.access.ExampleJavaAccess] <==> Data.map(
          "publicDef" -> Data(true),
          "protectedDef" -> Data(false),
          "packagePrivateDef" -> Data(false)
        )
      }
    }
  }
}
