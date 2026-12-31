package hearth
package examples
package givens

trait Show[A]

trait ShowLowPriority {
  given showList[A](using item: Show[A]): Show[List[A]] = new Show[List[A]] {}
}

object ShowInstances extends ShowLowPriority {
  given showInt: Show[Int] = new Show[Int] {}
  given Show[String] = new Show[String] {}
  implicit object ShowBoolean extends Show[Boolean]
  def notGiven: Show[Long] = new Show[Long] {}
}
