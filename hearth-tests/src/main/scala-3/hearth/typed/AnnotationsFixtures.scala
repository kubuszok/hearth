package hearth
package typed

import hearth.data.Data

import scala.quoted.*

final private class AnnotationsFixtures(q: Quotes) extends MacroCommonsScala3(using q), AnnotationsFixturesImpl

object AnnotationsFixtures {

  inline def testParsedAnnotations[A]: Data = ${ testParsedAnnotationsImpl[A] }
  private def testParsedAnnotationsImpl[A: Type](using q: Quotes): Expr[Data] =
    new AnnotationsFixtures(q).testParsedAnnotations[A]

  inline def testParsedAnnotationValues[A]: Data = ${ testParsedAnnotationValuesImpl[A] }
  private def testParsedAnnotationValuesImpl[A: Type](using q: Quotes): Expr[Data] =
    new AnnotationsFixtures(q).testParsedAnnotationValues[A]

  inline def testParsedAnnotationArgumentLookup[A](inline name: String): Data =
    ${ testParsedAnnotationArgumentLookupImpl[A]('name) }
  private def testParsedAnnotationArgumentLookupImpl[A: Type](name: Expr[String])(using q: Quotes): Expr[Data] =
    new AnnotationsFixtures(q).testParsedAnnotationArgumentLookup[A](name)

  inline def testAnnotationSources[A]: Data = ${ testAnnotationSourcesImpl[A] }
  private def testAnnotationSourcesImpl[A: Type](using q: Quotes): Expr[Data] =
    new AnnotationsFixtures(q).testAnnotationSources[A]

  inline def testSplicedConstructorAnnotations[A]: String = ${ testSplicedConstructorAnnotationsImpl[A] }
  private def testSplicedConstructorAnnotationsImpl[A: Type](using q: Quotes): Expr[String] =
    new AnnotationsFixtures(q).testSplicedConstructorAnnotations[A]

  inline def testParsedNonConstructorCall: Data = ${ testParsedNonConstructorCallImpl }
  private def testParsedNonConstructorCallImpl(using q: Quotes): Expr[Data] =
    new AnnotationsFixtures(q).testParsedNonConstructorCall

  inline def testParsedAnnotationsMatchedBySupertype[A, Ann]: Data =
    ${ testParsedAnnotationsMatchedBySupertypeImpl[A, Ann] }
  private def testParsedAnnotationsMatchedBySupertypeImpl[A: Type, Ann: Type](using q: Quotes): Expr[Data] =
    new AnnotationsFixtures(q).testParsedAnnotationsMatchedBySupertype[A, Ann]

  inline def testInheritedAnnotationsOfType[A, Ann]: Data = ${ testInheritedAnnotationsOfTypeImpl[A, Ann] }
  private def testInheritedAnnotationsOfTypeImpl[A: Type, Ann: Type](using q: Quotes): Expr[Data] =
    new AnnotationsFixtures(q).testInheritedAnnotationsOfType[A, Ann]
}
