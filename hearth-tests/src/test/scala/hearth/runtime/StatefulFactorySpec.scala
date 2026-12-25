package hearth
package runtime

final class StatefulFactorySpec extends Suite {

  group("StatefulFactory") {

    def listFactory: StatefulFactory[Int, scala.collection.mutable.ListBuffer[Int], String] =
      new StatefulFactory[Int, scala.collection.mutable.ListBuffer[Int], String](
        () => scala.collection.mutable.ListBuffer.empty[Int],
        (buffer, item) => { buffer += item; () },
        buffer => buffer.mkString(",")
      )

    test("builds the result from the elements added to a builder, in order") {
      val builder = listFactory.newBuilder
      val _ = builder.addOne(1).addOne(2).addOne(3)
      builder.result() ==> "1,2,3"
    }

    test("builds the result from the elements of fromSpecific, in order") {
      listFactory.fromSpecific(List(3, 1, 2)) ==> "3,1,2"
      listFactory.fromSpecific(Nil) ==> ""
    }

    test("gives every builder its own state") {
      val factory = listFactory
      val first = factory.newBuilder
      val second = factory.newBuilder
      val _ = first.addOne(1)
      val _ = second.addOne(2)
      first.result() ==> "1"
      second.result() ==> "2"
    }

    test("starts a builder over with a fresh state on clear()") {
      val builder = listFactory.newBuilder
      val _ = builder.addOne(1)
      builder.clear()
      val _ = builder.addOne(2)
      builder.result() ==> "2"
    }

    test("ofResult builds a mutable collection which is the result itself") {
      val factory = StatefulFactory.ofResult[String, java.util.ArrayList[String]](
        () => new java.util.ArrayList[String],
        (list, item) => { list.add(item); () }
      )
      factory.fromSpecific(List("a", "b")) ==> java.util.Arrays.asList("a", "b")
      val builder = factory.newBuilder
      val _ = builder.addOne("c")
      builder.result() ==> java.util.Arrays.asList("c")
    }
  }
}
