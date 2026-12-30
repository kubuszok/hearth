package hearth

import hearth.data.Data
import hearth.examples.adapters.*

// Kept apart from CrossMacroSpec, so that the compiler that cannot compile CrossMacroOtherModule skips only this test.
final class CrossMacroOtherModuleSpec extends MacroSuite {

  group("@CrossMacro entry points in another compilation than the bundle trait") {

    test("call a bundle class compiled in an earlier compilation") {
      implicit val config: AdapterConfig = AdapterConfig(" & ")
      CrossMacroOtherModule.typeParameters[Int, String, Long] <==> Data.list(
        Data("scala.Int"),
        Data("java.lang.String"),
        Data("scala.Long")
      )
      CrossMacroOtherModule.implicitConfig("x") <==> "x & x"
      val refined: Data = CrossMacroOtherModule.whiteboxResult[Int, Int, Int]
      refined <==> Data.list(Data("scala.Int"), Data("scala.Int"), Data("scala.Int"))
    }
  }
}
