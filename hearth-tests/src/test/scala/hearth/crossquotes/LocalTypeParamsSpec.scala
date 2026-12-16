package hearth
package crossquotes

import hearth.data.Data
import hearth.examples.localparams.{Pair, Shape}
import hearth.fp.instances.*

final class LocalTypeParamsSpec extends MacroSuite {

  test("subtypes declared in an object can be matched and constructed for type parameters of a generated method") {
    val functor = LocalTypeParamsFixtures.testEnumWithLocalParams[Shape]

    functor.map(Shape.One(1, "label"): Shape[Int])(_.toString + "!") ==> Shape.One("1!", "label")
    functor.map(Shape.Nested.Two(1, 2): Shape[Int])(_ + 1) ==> Shape.Nested.Two(2, 3)
    functor.map(Shape.Empty[Int](): Shape[Int])(_ + 1) ==> Shape.Empty()
    // a subtype which fixes the type argument is possible for an unknown one
    (functor.map(Shape.OnlyInt(1): Shape[Int])(_ + 1): Any) ==> Shape.OnlyInt(1)
  }

  test("a type parameter of a generated method is the same type on its own and as a type argument") {
    LocalTypeParamsFixtures.testLocalParamAsArgument <==> Data.map(
      "same" -> Data(true),
      "bounded" -> Data(true),
      "value" -> Data("List(a)")
    )
  }

  test("a higher-kinded type parameter of a generated method is the same type constructor in all types mentioning it") {
    LocalTypeParamsFixtures.testHigherKindedLocalParam <==> Data.map(
      "applied" -> Data(true),
      "applied to another type" -> Data(false),
      "matched" -> Data(true),
      "decomposed" -> Data(true),
      "value" -> Data("Some(1)")
    )
  }

  test("a method with a higher-kinded type parameter can be generated from its fields") {
    val traverse = LocalTypeParamsFixtures.testTraverseWithLocalParams[Pair]

    traverse.traverse[Option, Int, String](Pair(1, 2))(i => Some(i.toString)) ==> Some(Pair("1", "2"))
    traverse.traverse[Option, Int, String](Pair(1, 2))(i => if (i == 1) Some("1") else None) ==> None
  }
}
