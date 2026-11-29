package hearth
package typed
package access

import hearth.data.Data
import hearth.typed.TypesFixtures.testAvailability

private class TopLevelPrivateClass

object FromTheSameFile {
  def fromTheSameFile: Data = testAvailability[TopLevelPrivateClass]
}
