package hearth
package typed
package annotationorder

import hearth.data.Data

// This file is type checked before the one declaring `AnnotatedLater`: the macro reads its annotations before the
// compiler has completed its members.
object AUsesAnnotatedLater {
  val readFirst: Data = MethodsFixtures.testAnnotationsReadFirst[AnnotatedLater]("total")
  val annotations: Data = MethodsFixtures.testAnnotationsOfType[AnnotatedLater]("total")
}
