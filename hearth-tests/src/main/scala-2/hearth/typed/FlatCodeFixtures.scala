package hearth
package typed

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class FlatCodeFixtures(val c: blackbox.Context) extends MacroCommonsScala2 with FlatCodeFixturesImpl {

  def testMatchOnValuesImpl(name: c.Expr[String], dynamic: c.Expr[String]): c.Expr[Data] =
    testMatchOnValues(name, dynamic)

  def testMatchOnValuesInChunksImpl(name: c.Expr[String], dynamic: c.Expr[String]): c.Expr[Data] =
    testMatchOnValuesInChunks(name, dynamic)

  def testMatchOnValuesOfManyImpl(name: c.Expr[String], count: c.Expr[Int]): c.Expr[Data] =
    testMatchOnValuesOfMany(name, count)

  def testMatchOnIntValuesImpl(key: c.Expr[Int], count: c.Expr[Int]): c.Expr[Data] = testMatchOnIntValues(key, count)

  def testMatchOnCharValuesImpl(key: c.Expr[Char]): c.Expr[Data] = testMatchOnCharValues(key)

  def testFoldRightChunkedImpl(isTarget: c.Expr[Int => Boolean], count: c.Expr[Int]): c.Expr[Data] =
    testFoldRightChunked(isTarget, count)

  def testConcatListsImpl(count: c.Expr[Int]): c.Expr[List[Int]] = testConcatLists(count)

  def testListOfVarArgsImpl(count: c.Expr[Int]): c.Expr[List[Int]] = testListOfVarArgs(count)
}

object FlatCodeFixtures {

  def testMatchOnValues(name: String, dynamic: String): Data = macro FlatCodeFixtures.testMatchOnValuesImpl

  def testMatchOnValuesInChunks(name: String, dynamic: String): Data =
    macro FlatCodeFixtures.testMatchOnValuesInChunksImpl

  def testMatchOnValuesOfMany(name: String, count: Int): Data = macro FlatCodeFixtures.testMatchOnValuesOfManyImpl

  def testMatchOnIntValues(key: Int, count: Int): Data = macro FlatCodeFixtures.testMatchOnIntValuesImpl

  def testMatchOnCharValues(key: Char): Data = macro FlatCodeFixtures.testMatchOnCharValuesImpl

  def testFoldRightChunked(isTarget: Int => Boolean, count: Int): Data = macro FlatCodeFixtures.testFoldRightChunkedImpl

  def testConcatLists(count: Int): List[Int] = macro FlatCodeFixtures.testConcatListsImpl

  def testListOfVarArgs(count: Int): List[Int] = macro FlatCodeFixtures.testListOfVarArgsImpl
}
