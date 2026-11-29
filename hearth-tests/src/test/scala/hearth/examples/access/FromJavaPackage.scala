package hearth
package examples
package access

import hearth.data.Data
import hearth.typed.TypesFixtures.testMethodsAvailableAtCallSite

object FromJavaPackage {
  def fromJavaPackage: Data = testMethodsAvailableAtCallSite[ExampleJavaAccess]

  // Java's `protected` and package-private members can be referred to from the same package.
  def references(access: ExampleJavaAccess): Int = access.protectedDef() + access.packagePrivateDef()
}
