package hearth
package typed

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, ObjectInputStream, ObjectOutputStream}

/** Before the lazy vals were moved to holder objects, a lambda reading them captured `scala.runtime.LazyRef`s, which
  * are serializable: so must be the holders it captures now.
  */
final class ExprsLazyValHoldersJvmSpec extends MacroSuite {

  private def roundTrip[A](value: A): A = {
    val bytes = new ByteArrayOutputStream()
    val out = new ObjectOutputStream(bytes)
    out.writeObject(value)
    out.close()
    new ObjectInputStream(new ByteArrayInputStream(bytes.toByteArray)).readObject().asInstanceOf[A]
  }

  test("a lambda capturing the holder objects of 40 cached lazy vals can be serialized") {
    val lambda = ExprsFixtures.testLazyValHoldersInLambda40
    // Used first: until then the holders are not created, and there would be nothing to serialize.
    lambda() ==> (0 until 40).sum
    roundTrip(lambda)() ==> (0 until 40).sum
  }
}
