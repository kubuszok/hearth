package smoke

final case class Person(name: String, age: Int)

object SmokeTest {

  private def check[A](actual: A, expected: A): Unit =
    if (actual != expected) throw new AssertionError(s"expected: $expected, got: $actual")

  def main(args: Array[String]): Unit = {
    implicit val config: ShowConfig = ShowConfig(": ")
    check(Smoke.derived[Int].show(1), "Int: 1")
    check(Smoke.describe[Option[String]], "Option of java.lang.String")
    check(Smoke.describe[Either[Int, Long]], "Either of scala.Int and scala.Long")
    check(Smoke.describe[Person], "smoke.Person")
    check(Smoke.wrapInOption("a"), Some("a"))
    check(Smoke.fields[Person], "name,age")
    check(Smoke.listOf(1), List(1, 1))
    println("Cross-Quotes smoke test passed")
  }
}
