package hearth
package typed

final class ReflectiveInvocationSpec extends MacroSuite {

  private val immutableList = java.util.List.of("a", "b")
  private val internalSize = immutableList.getClass.getMethod("size")

  group("object ReflectiveInvocation") {

    test("isAccessible accepts a public method of a public class of an exported package") {
      ReflectiveInvocation.isAccessible(classOf[java.util.List[?]].getMethod("size")) ==> true
      ReflectiveInvocation.isAccessible(classOf[String].getMethod("length")) ==> true
    }

    test("isAccessible rejects a public method declared by a non-public class") {
      ReflectiveInvocation.isAccessible(internalSize) ==> false
    }

    test("isAccessible rejects a private method") {
      ReflectiveInvocation.isAccessible(classOf[String].getDeclaredMethod("isLatin1")) ==> false
    }

    test("accessibleDeclarationOf finds the declaration of a public interface") {
      val declaration = ReflectiveInvocation.accessibleDeclarationOf(internalSize, immutableList.getClass)
      declaration.map(_.getDeclaringClass.getName) ==> Some("java.util.List")
    }

    test("accessibleDeclarationOf finds nothing for a method that no accessible type declares") {
      val hidden = classOf[String].getDeclaredMethod("isLatin1")
      ReflectiveInvocation.accessibleDeclarationOf(hidden, classOf[String]) ==> None
    }

    test("invoke calls a method of a non-public class through its accessible declaration") {
      ReflectiveInvocation.invoke(internalSize, immutableList, Nil) ==> 2
    }

    test("invoke calls a static method") {
      val toHexString = classOf[java.lang.Integer].getMethod("toHexString", classOf[Int])
      ReflectiveInvocation.invoke(toHexString, null, List(255)) ==> "ff"
    }

    test("invoke calls a private method of a class whose package is open") {
      val secret = classOf[ReflectiveInvocationSpec.WithPrivateMethod].getDeclaredMethod("secret")
      ReflectiveInvocation.invoke(secret, new ReflectiveInvocationSpec.WithPrivateMethod, Nil) ==> "secret"
    }

    group("javaVarargsArguments") {
      val format = classOf[String].getMethod("format", classOf[String], classOf[Array[Object]])
      val intStreamOf = classOf[java.util.stream.IntStream].getMethod("of", classOf[Array[Int]])

      def shown(args: Option[List[Any]]): Option[List[String]] = args.map(_.map {
        case array: Array[?] => array.mkString("Array(", ", ", ")")
        case other           => String.valueOf(other)
      })

      test("packs the variable arguments given one by one") {
        shown(ReflectiveInvocation.javaVarargsArguments(format, List("%s-%s", "a", "b"), spreadLast = false)) ==>
          Some(List("%s-%s", "Array(a, b)"))
        shown(ReflectiveInvocation.javaVarargsArguments(format, List("%s"), spreadLast = false)) ==>
          Some(List("%s", "Array()"))
      }

      test("packs the variable arguments given as a collection or an array") {
        shown(ReflectiveInvocation.javaVarargsArguments(format, List("%s-%s", List("a", "b")), spreadLast = true)) ==>
          Some(List("%s-%s", "Array(a, b)"))
        shown(
          ReflectiveInvocation.javaVarargsArguments(format, List("%s-%s", Array[Any]("a", "b")), spreadLast = true)
        ) ==> Some(List("%s-%s", "Array(a, b)"))
      }

      test("packs the variable arguments into an array of the primitive component type") {
        val packed = ReflectiveInvocation.javaVarargsArguments(intStreamOf, List(List(1, 2, 3)), spreadLast = true)
        packed.map(_.map(_.getClass)) ==> Some(List(classOf[Array[Int]]))
        shown(packed) ==> Some(List("Array(1, 2, 3)"))
      }

      test("rejects arguments that do not fit the method") {
        ReflectiveInvocation.javaVarargsArguments(format, List(1, "a"), spreadLast = false) ==> None
        ReflectiveInvocation.javaVarargsArguments(format, Nil, spreadLast = false) ==> None
        ReflectiveInvocation.javaVarargsArguments(intStreamOf, List("a"), spreadLast = false) ==> None
        ReflectiveInvocation.javaVarargsArguments(intStreamOf, List(null), spreadLast = false) ==> None
        ReflectiveInvocation.javaVarargsArguments(format, List("%s", "not a collection"), spreadLast = true) ==> None
      }

      test("rejects a method that is not varargs") {
        val valueOf = classOf[String].getMethod("valueOf", classOf[Object])
        ReflectiveInvocation.javaVarargsArguments(valueOf, List("a"), spreadLast = false) ==> None
      }
    }
  }
}
object ReflectiveInvocationSpec {

  final class WithPrivateMethod {
    @scala.annotation.nowarn
    private def secret: String = "secret"
  }
}
