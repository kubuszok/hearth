package hearth

import hearth.data.Data
import hearth.examples.adapters.*

final class CrossMacroInheritedSpec extends MacroSuite {

  private val typeNames = List(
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
  ).mkString(", ")

  private val values =
    "1, 2, 3, 4, e, true, 1.5, 2.25, s, Some(o), 10, 1.5, Some(1), List(2), Vector(3), Set(4), Map(5 -> 6), Right(7), (8,9), AdapterSubject(x), AdapterConfig(|), Success(10)"

  group("@CrossMacro entry points calling methods that the @CrossMacroBundle trait inherits") {
    import CrossMacroInheritedFixtures.*

    test("call an inherited method without parameters") {
      inheritedNoParameters <==> Data("inherited")
    }

    test("pass 22 type parameters to an inherited method") {
      inheritedTypeParameters[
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
      ] <==> Data(typeNames)
    }

    test("pass 22 value parameters of different types to an inherited method") {
      inheritedManyParameters[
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
      ](
        1,
        2L,
        3.toShort,
        4.toByte,
        'e',
        true,
        1.5f,
        2.25,
        "s",
        Option("o"),
        BigInt(10),
        BigDecimal("1.5"),
        Option(1),
        List(2),
        Vector(3),
        Set(4),
        Map(5 -> 6),
        Right(7),
        (8, 9),
        AdapterSubject("x"),
        AdapterConfig("|"),
        scala.util.Success(10)
      ) <==> s"$values ($typeNames)"
    }

    test("give a Type.Ctor1 to an inherited method") {
      inheritedCtor[Option] <==> Data("scala.Option[scala.Int]")
    }

    test("pass varargs to an inherited method") {
      inheritedSum("sum", 1, 2, 3) <==> "sum: 6"
    }

    test("pass the receiver of an implicit class to an inherited method") {
      AdapterSubject("r").inheritedReceiver("subject") <==>
        "subject: AdapterSubject(r) (hearth.examples.adapters.AdapterSubject)"
    }
  }

  group("@CrossMacro entry points with many parameters, receivers used only as syntax and suppressed warnings") {
    import CrossMacroFixtures.*

    test("pass 22 value parameters of different types to a declared method") {
      manyParameters[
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
      ](
        1,
        2L,
        3.toShort,
        4.toByte,
        'e',
        true,
        1.5f,
        2.25,
        "s",
        Option("o"),
        BigInt(10),
        BigDecimal("1.5"),
        Option(1),
        List(2),
        Vector(3),
        Set(4),
        Map(5 -> 6),
        Right(7),
        (8, 9),
        AdapterSubject("x"),
        AdapterConfig("|"),
        scala.util.Success(10)
      ) <==> s"$values ($typeNames)"
    }

    test("leave out the receiver of an implicit class that is only syntax") {
      AdapterSubject.derivedFor[Int].show(3) <==> "scala.Int(3)"
    }

    test("keep @nowarn in a @CrossMacroBundle trait") {
      withSuppressedWarning <==> Data("suppressed")
    }
  }
}
