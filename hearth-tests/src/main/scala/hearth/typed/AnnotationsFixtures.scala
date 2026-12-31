package hearth
package typed

import hearth.data.Data

object AnnotationsFixtures {

  @CrossMacro
  def testParsedAnnotations[A]: Data = CrossMacroBundle[AnnotationsFixturesImpl](_.testParsedAnnotations[A])

  @CrossMacro
  def testParsedAnnotationValues[A]: Data = CrossMacroBundle[AnnotationsFixturesImpl](_.testParsedAnnotationValues[A])

  @CrossMacro
  def testParsedAnnotationArgumentLookup[A](name: String): Data =
    CrossMacroBundle[AnnotationsFixturesImpl](_.testParsedAnnotationArgumentLookup[A](name))

  @CrossMacro
  def testParsedNonConstructorCall: Data = CrossMacroBundle[AnnotationsFixturesImpl](_.testParsedNonConstructorCall)

  @CrossMacro
  def testAnnotationSources[A]: Data = CrossMacroBundle[AnnotationsFixturesImpl](_.testAnnotationSources[A])

  @CrossMacro
  def testSplicedConstructorAnnotations[A]: String =
    CrossMacroBundle[AnnotationsFixturesImpl](_.testSplicedConstructorAnnotations[A])

  @CrossMacro
  def testParsedAnnotationsMatchedBySupertype[A, Ann]: Data =
    CrossMacroBundle[AnnotationsFixturesImpl](_.testParsedAnnotationsMatchedBySupertype[A, Ann])

  @CrossMacro
  def testInheritedAnnotationsOfType[A, Ann]: Data =
    CrossMacroBundle[AnnotationsFixturesImpl](_.testInheritedAnnotationsOfType[A, Ann])
}
