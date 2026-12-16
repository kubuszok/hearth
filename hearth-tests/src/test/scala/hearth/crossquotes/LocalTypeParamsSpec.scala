package hearth
package crossquotes

import hearth.examples.localparams.Shape

final class LocalTypeParamsSpec extends MacroSuite {

  test("subtypes declared in an object can be matched and constructed for type parameters of a generated method") {
    val functor = LocalTypeParamsFixtures.testEnumWithLocalParams[Shape]

    functor.map(Shape.One(1, "label"): Shape[Int])(_.toString + "!") ==> Shape.One("1!", "label")
    functor.map(Shape.Nested.Two(1, 2): Shape[Int])(_ + 1) ==> Shape.Nested.Two(2, 3)
    functor.map(Shape.Empty[Int](): Shape[Int])(_ + 1) ==> Shape.Empty()
    // a subtype which fixes the type argument is possible for an unknown one
    (functor.map(Shape.OnlyInt(1): Shape[Int])(_ + 1): Any) ==> Shape.OnlyInt(1)
  }
}
