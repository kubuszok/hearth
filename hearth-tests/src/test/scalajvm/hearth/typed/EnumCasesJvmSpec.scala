package hearth
package typed

import hearth.examples.enumcases.*

import java.util.concurrent.TimeUnit

final class EnumCasesJvmSpec extends MacroSuite {

  import ClassesFixtures.*

  group("Enum.{matchOn and parMatchOn} with cases, for Java enums") {

    test("match the values one by one") {
      def sameRun(value: examples.enums.ExampleJavaEnum) = testEnumMatchOnWithInstances(value)
      def classFile(value: TimeUnit) = testEnumMatchOnWithInstances(value)
      examples.enums.ExampleJavaEnum.values.toList.map(sameRun(_).dropWhile(_ != ' ')) ==>
        examples.enums.ExampleJavaEnum.values.toList.map(value => s" $value")
      TimeUnit.values.toList.map(classFile(_).dropWhile(_ != ' ')) ==> TimeUnit.values.toList.map(value => s" $value")
    }

    test("match a group of all the values") {
      def sameRun(value: examples.enums.ExampleJavaEnum) =
        testEnumMatchOnWithGroups[examples.enums.ExampleJavaEnum, Named](value)
      def classFile(value: TimeUnit) = testEnumMatchOnWithGroups[TimeUnit, Named](value)
      examples.enums.ExampleJavaEnum.values.toList.map(sameRun) ==>
        examples.enums.ExampleJavaEnum.values.toList.map(value => s"singletons: $value")
      TimeUnit.values.toList.map(classFile) ==> TimeUnit.values.toList.map(value => s"singletons: $value")
    }

    test("match groups of some of the values") {
      def classFile(value: TimeUnit) = testEnumMatchOnWithAlternatingGroups(value)
      classFile(TimeUnit.NANOSECONDS) <==> "even: NANOSECONDS"
      classFile(TimeUnit.MICROSECONDS) <==> "odd: MICROSECONDS"
      classFile(TimeUnit.MILLISECONDS) <==> "even: MILLISECONDS"
    }
  }
}
