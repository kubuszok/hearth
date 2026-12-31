package hearth
package std

import hearth.data.Data

object StdExtensionsFixtures {

  @CrossMacro
  def testIsCollection[A](value: A): Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsCollection[A](value))

  @CrossMacro
  def testIsOption[A](value: A): Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsOption[A](value))

  @CrossMacro
  def testIsEither[A](value: A): Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsEither[A](value))

  @CrossMacro
  def testIsValueType[A](value: A): Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsValueType[A](value))

  @CrossMacro
  def testIsCollectionForeach[A](value: A): Data =
    CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsCollectionForeach[A](value))

  @CrossMacro
  def testCtorLikes[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testCtorLikes[A])

  @CrossMacro
  def testParse[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testParse[A])

  @CrossMacro
  def testLastUnapplyFailure[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testLastUnapplyFailure[A])

  @CrossMacro
  def testIsValueTypeRewrapType[A](value: A): Data =
    CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsValueTypeRewrapType[A](value))

  @CrossMacro
  def testCollectionTypes[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testCollectionTypes[A])

  @CrossMacro
  def testBuildAndIterate[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testBuildAndIterate[A])

  @CrossMacro
  def testSizeHint[A](value: A): Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testSizeHint[A](value))

  @CrossMacro
  def testIsOptionOrElse[A](value: A, default: A): Data =
    CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsOptionOrElse[A](value, default))

  @CrossMacro
  def testIsEitherOrElse[A](value: A, default: A): Data =
    CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsEitherOrElse[A](value, default))

  @CrossMacro
  def testIsEitherTypes[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsEitherTypes[A])

  @CrossMacro
  def testIsOptionTypes[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsOptionTypes[A])

  @CrossMacro
  def testValueTypeInfo[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testValueTypeInfo[A])

  @CrossMacro
  def testProvenance[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testProvenance[A])

  @CrossMacro
  def testIsMapProvenance[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testIsMapProvenance[A])

  @CrossMacro
  def testSkipReasons[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testSkipReasons[A])

  @CrossMacro
  def testCollectionSkipReasons[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testCollectionSkipReasons[A])

  @CrossMacro
  def testUnapplyFailures[A]: Data = CrossMacroBundle[StdExtensionsFixturesImpl](_.testUnapplyFailures[A])
}
