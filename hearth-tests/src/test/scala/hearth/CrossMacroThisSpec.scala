package hearth

import hearth.data.Data
import hearth.examples.adapters.*

final class CrossMacroThisSpec extends MacroSuite {

  group("@CrossMacro entry points passing this of their holder") {

    test("pass this of a generic class, with its type parameters") {
      new CrossMacroBuilder[Int, String, Long](List(0)).describe("builder") <==>
        "builder: 0 (scala.Int, java.lang.String, scala.Long)"
    }

    test("pass this of builders returned by earlier calls") {
      new CrossMacroBuilder[Short, Byte, Char](Nil).withValue(1).withValue("two").withValue(3L).describe("chain") <==>
        "chain: 1,two,3 (scala.Short, scala.Byte, scala.Char)"
    }

    test("evaluate the object the macro is called on once") {
      var created = 0
      def builder() = { created += 1; new CrossMacroBuilder[Int, Int, Int](List("x")) }
      builder().describe("once") <==> "once: x (scala.Int, scala.Int, scala.Int)"
      Data(created) <==> Data(1)
    }

    test("pass this of a class with 22 type parameters of different types") {
      new CrossMacroWideHolder[
        Int,
        Long,
        Short,
        Byte,
        Char,
        Boolean,
        Float,
        Double,
        String,
        Option[String],
        BigInt,
        BigDecimal,
        Option[Int],
        List[Int],
        Vector[Int],
        Set[Int],
        Map[Int, Int],
        Either[String, Int],
        (Int, Int),
        AdapterSubject,
        AdapterConfig,
        scala.util.Try[Int]
      ]("wide").describe <==> "wide (" + List(
        "scala.Int",
        "scala.Long",
        "scala.Short",
        "scala.Byte",
        "scala.Char",
        "scala.Boolean",
        "scala.Float",
        "scala.Double",
        "java.lang.String",
        "scala.Option[java.lang.String]",
        "scala.math.BigInt",
        "scala.math.BigDecimal",
        "scala.Option[scala.Int]",
        "scala.collection.immutable.List[scala.Int]",
        "scala.collection.immutable.Vector[scala.Int]",
        "scala.collection.immutable.Set[scala.Int]",
        "scala.collection.immutable.Map[scala.Int, scala.Int]",
        "scala.util.Either[java.lang.String, scala.Int]",
        "scala.Tuple2[scala.Int, scala.Int]",
        "hearth.examples.adapters.AdapterSubject",
        "hearth.examples.adapters.AdapterConfig",
        "scala.util.Try[scala.Int]"
      ).mkString(", ") + ")"
    }

    test("pass this of a trait") {
      val holder = new CrossMacroThisTrait[Long] { val name = "trait holder" }
      holder.describeThis <==> "trait holder of scala.Long"
    }

    test("pass this of an object") {
      CrossMacroThisObject.describeThis <==> "object holder"
    }
  }

  group("@CrossMacro entry points in traits and bundles with self-types") {

    test("take a parameter typed with a type alias of the holder trait") {
      CrossMacroAliasApi.describeConfig(CrossMacroConfig[Either, Int, String]("config")) <==>
        "config scala.util.Either[scala.Int, scala.Int]: scala.Int -> java.lang.String"
    }

    test("call a bundle whose self-type mixes in other traits with `with`") {
      CrossMacroSelfTypeApi.answer <==> Data("from helpers")
    }
  }
}
