import hearth.crossquotes.LocalTypeParamsFixtures

sealed trait InEmptyPackageShape[A]
case class InEmptyPackageTopLevel[A](value: A) extends InEmptyPackageShape[A]
object InEmptyPackageShape {
  case class InObject[A](value: A) extends InEmptyPackageShape[A]
}

/** Defined in the empty package on purpose, its types can be referred to only from there. */
final class LocalTypeParamsInEmptyPackageSpec extends hearth.MacroSuite {

  test("subtypes in the empty package can be matched and constructed for type parameters of a generated method") {
    val functor = LocalTypeParamsFixtures.testEnumWithLocalParams[InEmptyPackageShape]

    functor.map(InEmptyPackageTopLevel(1): InEmptyPackageShape[Int])(_ + 1) ==> InEmptyPackageTopLevel(2)
    functor.map(InEmptyPackageShape.InObject(1): InEmptyPackageShape[Int])(_ + 1) ==> InEmptyPackageShape.InObject(2)
  }
}
