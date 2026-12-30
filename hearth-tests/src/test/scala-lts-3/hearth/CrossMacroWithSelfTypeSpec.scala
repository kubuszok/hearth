package hearth

import hearth.data.Data

final class CrossMacroWithSelfTypeSpec extends MacroSuite {

  test("@CrossMacroBundle mixes in the traits of a self-type written with `with`") {
    CrossMacroWithSelfTypeApi.answer <==> Data("from helpers")
  }
}
