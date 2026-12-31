package hearth
package typed

import hearth.data.Data

object FlatCodeFixtures {

  @CrossMacro
  def testMatchOnValues(name: String, dynamic: String): Data =
    CrossMacroBundle[FlatCodeFixturesImpl](_.testMatchOnValues(name, dynamic))

  @CrossMacro
  def testMatchOnValuesInChunks(name: String, dynamic: String): Data =
    CrossMacroBundle[FlatCodeFixturesImpl](_.testMatchOnValuesInChunks(name, dynamic))

  @CrossMacro
  def testMatchOnValuesOfMany(name: String, count: Int): Data =
    CrossMacroBundle[FlatCodeFixturesImpl](_.testMatchOnValuesOfMany(name, count))

  @CrossMacro
  def testMatchOnIntValues(key: Int, count: Int): Data =
    CrossMacroBundle[FlatCodeFixturesImpl](_.testMatchOnIntValues(key, count))

  @CrossMacro
  def testMatchOnCharValues(key: Char): Data = CrossMacroBundle[FlatCodeFixturesImpl](_.testMatchOnCharValues(key))

  @CrossMacro
  def testFoldRightChunked(isTarget: Int => Boolean, count: Int): Data =
    CrossMacroBundle[FlatCodeFixturesImpl](_.testFoldRightChunked(isTarget, count))

  @CrossMacro
  def testConcatLists(count: Int): List[Int] = CrossMacroBundle[FlatCodeFixturesImpl](_.testConcatLists(count))

  @CrossMacro
  def testListOfVarArgs(count: Int): List[Int] = CrossMacroBundle[FlatCodeFixturesImpl](_.testListOfVarArgs(count))
}
