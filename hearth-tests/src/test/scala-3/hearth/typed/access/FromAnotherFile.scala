package hearth
package typed
package access

import hearth.data.Data
import hearth.typed.TypesFixtures.testAvailability

// A top-level `private` definition can be referred to from the whole package, not only from its own file.
object FromAnotherFile {
  def fromAnotherFile: Data = testAvailability[TopLevelPrivateClass]
}
