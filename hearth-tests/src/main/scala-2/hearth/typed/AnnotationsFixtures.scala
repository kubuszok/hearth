package hearth
package typed

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class AnnotationsFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with AnnotationsFixturesImpl {

  def testParsedAnnotationsImpl[A: c.WeakTypeTag]: c.Expr[Data] = testParsedAnnotations[A]

  def testParsedAnnotationValuesImpl[A: c.WeakTypeTag]: c.Expr[Data] = testParsedAnnotationValues[A]

  def testParsedAnnotationArgumentLookupImpl[A: c.WeakTypeTag](name: c.Expr[String]): c.Expr[Data] =
    testParsedAnnotationArgumentLookup[A](name)

  def testParsedNonConstructorCallImpl: c.Expr[Data] = testParsedNonConstructorCall

  def testAnnotationSourcesImpl[A: c.WeakTypeTag]: c.Expr[Data] = testAnnotationSources[A]

  def testSplicedConstructorAnnotationsImpl[A: c.WeakTypeTag]: c.Expr[String] = testSplicedConstructorAnnotations[A]

  def testParsedAnnotationsMatchedBySupertypeImpl[A: c.WeakTypeTag, Ann: c.WeakTypeTag]: c.Expr[Data] =
    testParsedAnnotationsMatchedBySupertype[A, Ann]

  def testInheritedAnnotationsOfTypeImpl[A: c.WeakTypeTag, Ann: c.WeakTypeTag]: c.Expr[Data] =
    testInheritedAnnotationsOfType[A, Ann]
}

object AnnotationsFixtures {

  def testParsedAnnotations[A]: Data = macro AnnotationsFixtures.testParsedAnnotationsImpl[A]

  def testParsedAnnotationValues[A]: Data = macro AnnotationsFixtures.testParsedAnnotationValuesImpl[A]

  def testParsedAnnotationArgumentLookup[A](name: String): Data =
    macro AnnotationsFixtures.testParsedAnnotationArgumentLookupImpl[A]

  def testParsedNonConstructorCall: Data = macro AnnotationsFixtures.testParsedNonConstructorCallImpl

  def testAnnotationSources[A]: Data = macro AnnotationsFixtures.testAnnotationSourcesImpl[A]

  def testSplicedConstructorAnnotations[A]: String = macro AnnotationsFixtures.testSplicedConstructorAnnotationsImpl[A]

  def testParsedAnnotationsMatchedBySupertype[A, Ann]: Data =
    macro AnnotationsFixtures.testParsedAnnotationsMatchedBySupertypeImpl[A, Ann]

  def testInheritedAnnotationsOfType[A, Ann]: Data =
    macro AnnotationsFixtures.testInheritedAnnotationsOfTypeImpl[A, Ann]
}
