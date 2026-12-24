package hearth
package examples
package implicits

trait Codec[A]

trait CodecLowPriority {
  implicit def listCodec[A](implicit item: Codec[A]): Codec[List[A]] = new Codec[List[A]] {}
  implicit def overriddenCodec: Codec[Long] = new Codec[Long] {}
  def notImplicitInParent: Int = 1
}

trait CodecInstances extends CodecLowPriority {
  implicit val intCodec: Codec[Int] = new Codec[Int] {}
  implicit lazy val stringCodec: Codec[String] = new Codec[String] {}
  implicit object BooleanCodec extends Codec[Boolean]
}

final class CodecUser(val name: String) {
  implicit def userCodec: Codec[CodecUser] = new Codec[CodecUser] {}
  def plain: Int = 1
  def overloaded(a: Int): Int = a
  def overloaded(a: String): String = a
}
object CodecUser extends CodecInstances {
  implicit override def overriddenCodec: Codec[Long] = new Codec[Long] {}
  implicit def derived[A]: Codec[A] = new Codec[A] {}
  implicit private def hiddenCodec: Codec[Double] = new Codec[Double] {}
  def plainHelper(a: Int): Codec[Int] = if (a > 0) intCodec else intCodec
  def overloaded(a: Int, b: Int): Int = a + b
  val usesHidden: Codec[Double] = hiddenCodec
}

final case class CodecCaseClass(a: Int, private val b: String)
object CodecCaseClass {
  implicit def codec: Codec[CodecCaseClass] = new Codec[CodecCaseClass] {}
}
