package hearth
package typed

import hearth.examples.enumcases.*

import scala.reflect.TypeTest

final class EnumCasesScala3Spec extends MacroSuite {

  import ClassesFixtures.*

  group("Enum.{matchOn and parMatchOn} with cases, on Scala 3") {

    test("pass a group of classes typed as their union") {
      given Instance[Animal.Dog | Animal.Cat] with {
        def describe(value: Animal.Dog | Animal.Cat): String = s"dog or cat ${value.name}"
      }
      def code(value: Animal) = testEnumMatchOnWithUnionInstance[Animal, Named](value)
      code(Animal.Dog("rex")) <==> "dog or cat rex"
      code(Animal.Cat("tom", 9)) <==> "dog or cat tom"
      code(Animal.Ghost) <==> "Ghost: Ghost"
    }

    test("match a group of parameterless enum cases, also with lowercase names") {
      def code(value: examples.LowerEnum1) = testEnumMatchOnWithGroups[examples.LowerEnum1, Named](value)
      examples.LowerEnum1.values.toList.map(code) ==> examples.LowerEnum1.values.toList.map(v => s"singletons: $v")
    }

    test("match groups of union type's members") {
      def code(value: Int | String | Boolean | List[Int]) = testEnumMatchOnWithAlternatingGroups(value)
      code(1) <==> "even: 1"
      code("a") <==> "odd: a"
      code(true) <==> "even: true"
      code(List(1)) <==> "odd: List(1)"
    }

    test("match groups of union type's members discriminated with TypeTests") {
      type Numbers = List[Int]
      type Texts = List[String]
      given ints: TypeTest[Numbers | Texts | Int | String, Numbers] with {
        def unapply(x: Numbers | Texts | Int | String): Option[x.type & Numbers] = (x: Any) match {
          case (_: Int) :: _ => Some(x.asInstanceOf[x.type & Numbers])
          case _             => None
        }
      }
      given strings: TypeTest[Numbers | Texts | Int | String, Texts] with {
        def unapply(x: Numbers | Texts | Int | String): Option[x.type & Texts] = (x: Any) match {
          case (_: String) :: _ => Some(x.asInstanceOf[x.type & Texts])
          case _                => None
        }
      }
      def code(value: Numbers | Texts | Int | String) = testEnumMatchOnWithAlternatingGroups(value)
      List(code(List(1)), code(List("a")), code(1), code("b")).map(_.dropWhile(_ != ' ')) ==>
        List(" List(1)", " List(a)", " 1", " b")
    }
  }
}
