package hearth
package typed

/** Macro implementation is in [[ClassesFixturesImpl]] */
final class ClassNestedHierarchySpec extends MacroSuite {

  // Declared inside the class, unlike the fixtures in `hearth.examples`: here the companion `Shape` is a module that
  // is NOT static, so its case object's type must be reached through `ClassNestedHierarchySpec.this.Shape`.
  sealed trait Shape
  object Shape {
    case object Empty extends Shape
    final case class Square(side: Double) extends Shape
  }
  final case class Circle(r: Double) extends Shape

  test("Enum[A].matchOn should type the children of a sealed trait declared inside a class") {
    import ClassesFixtures.testEnumMatchOnWithTypedHelper

    def code(shape: Shape) = testEnumMatchOnWithTypedHelper(shape)

    code(Shape.Empty) <==> "Empty"
    code(Shape.Square(1.0)) <==> "Square"
    code(Circle(1.0)) <==> "Circle"
  }

  test("SingletonValue[A] should refer to a case object of a companion declared inside a class") {
    import ClassesFixtures.testSingletonRoundTrip

    testSingletonRoundTrip[Shape.Empty.type] <==> "Empty"
  }

  // Declared in a method body: the companion is a local object, which has no path through its owner.
  private def localHierarchySingletons(): String = {
    sealed trait LocalShape
    object LocalShape {
      case object LocalEmpty extends LocalShape
      val singletons: String = ClassesFixtures.testEnumChildrenSingletonsRoundTrip[LocalShape]
    }
    LocalShape.singletons
  }

  test("SingletonValue[A] of a child listed by Enum[A] should refer to a case object of a local companion") {
    localHierarchySingletons() <==> "LocalEmpty"
  }

  test("SingletonValue[A] of a child listed by Enum[A] should refer to a case object of a companion inside a class") {
    import ClassesFixtures.testEnumChildrenSingletonsRoundTrip

    testEnumChildrenSingletonsRoundTrip[Shape] <==> "Empty"
  }
}
