package hearth
package std

import hearth.data.Data

/** Macro implementation is in [[StdExtensionsFixturesImpl]] */
final class StdExtensionsJvmSpec extends MacroSuite {

  // Helper to generate expected iteration values for collections with unpredictable order
  private def expectedIterationForCollection[A](coll: java.lang.Iterable[A]): Data = {
    import scala.jdk.CollectionConverters.*
    Data.list(coll.asScala.map(item => Data(item.toString)).toSeq*)
  }

  // Helper to generate expected iteration values for maps with unpredictable order
  private def expectedIterationForMap[K, V](map: java.util.Map[K, V]): Data = {
    import scala.jdk.CollectionConverters.*
    Data.list(
      map.asScala.map { case (k, v) =>
        Data.map("key" -> Data(k.toString), "value" -> Data(v.toString))
      }.toSeq*
    )
  }

  private def expectedIterationForDictionary[K, V](dict: java.util.Dictionary[K, V]): Data = {
    import scala.jdk.CollectionConverters.*
    Data.list(
      dict.asScala.map { case (k, v) =>
        Data.map("key" -> Data(k.toString), "value" -> Data(v.toString))
      }.toSeq*
    )
  }

  group("trait std.StdExtensions") {

    group("class: IsCollection[A], returns preprocessed collection") {
      import StdExtensionsFixtures.testIsCollection

      test("for Scala WeakHashMap") {
        val weakHashMap = scala.collection.mutable.WeakHashMap(1 -> "one", 2 -> "two")
        testIsCollection(weakHashMap) <==> Data.map(
          "iteration" -> Data.list(
            weakHashMap.map { case (k, v) =>
              Data.map("key" -> Data(k.toString), "value" -> Data(v.toString))
            }.toSeq*
          ),
          "building" -> Data("WeakHashMap(1 -> one)")
        )
      }

      test("for java.util.Iterator") {
        val iter: java.util.Iterator[String] = java.util.Arrays.asList("one", "two", "three").iterator()
        testIsCollection(iter) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("java.util.ArrayList")
        )
        testIsCollection(java.util.Arrays.asList("one", "two", "three").iterator()) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("java.util.ArrayList")
        )
      }

      test("for java.util.Enumeration") {
        val enumm: java.util.Enumeration[String] =
          java.util.Collections.enumeration(java.util.Arrays.asList("one", "two", "three"))
        testIsCollection(enumm) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("java.util.Vector")
        )
        testIsCollection(java.util.Collections.enumeration(java.util.Arrays.asList("one", "two", "three"))) <==> Data
          .map(
            "iteration" -> Data.list(
              Data("one"),
              Data("two"),
              Data("three")
            ),
            "building" -> Data("java.util.Vector")
          )
      }

      test("for java.util.Collection") {
        val coll: java.util.Collection[String] = new java.util.ArrayList[String]() {
          add("one")
          add("two")
          add("three")
        }
        testIsCollection(coll) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.ArrayList[String]](new java.util.ArrayList[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.LinkedList[String]](new java.util.LinkedList[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.Vector[String]](new java.util.Vector[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.Stack[String]](new java.util.Stack[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.ArrayDeque[String]](new java.util.ArrayDeque[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        val pq1 = new java.util.PriorityQueue[String]()
        pq1.add("one")
        pq1.add("two")
        pq1.add("three")
        testIsCollection[java.util.PriorityQueue[String]](pq1) <==> Data.map(
          "iteration" -> expectedIterationForCollection(pq1),
          "building" -> Data("[one]")
        )
        val hs1 = new java.util.HashSet[String]()
        hs1.add("one")
        hs1.add("two")
        hs1.add("three")
        testIsCollection[java.util.HashSet[String]](hs1) <==> Data.map(
          "iteration" -> expectedIterationForCollection(hs1),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.LinkedHashSet[String]](new java.util.LinkedHashSet[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.TreeSet[String]](new java.util.TreeSet[String]() {
          add("three")
          add("one")
          add("two")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("three"),
            Data("two")
          ),
          "building" -> Data("[one]")
        )
      }

      test("for java.util.List") {
        val list: java.util.List[String] = new java.util.ArrayList[String]() {
          add("one")
          add("two")
          add("three")
        }
        testIsCollection(list) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.ArrayList[String]](new java.util.ArrayList[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.LinkedList[String]](new java.util.LinkedList[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.Vector[String]](new java.util.Vector[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.Stack[String]](new java.util.Stack[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
      }

      test("for java.util.Deque") {
        val deque: java.util.Deque[String] = new java.util.ArrayDeque[String]() {
          add("one")
          add("two")
          add("three")
        }
        testIsCollection(deque) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.ArrayDeque[String]](new java.util.ArrayDeque[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.LinkedList[String]](new java.util.LinkedList[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
      }

      test("for java.util.Queue") {
        val queue: java.util.Queue[String] = new java.util.PriorityQueue[String]() {
          add("one")
          add("two")
          add("three")
        }
        testIsCollection(queue) <==> Data.map(
          "iteration" -> expectedIterationForCollection(queue),
          "building" -> Data("[one]")
        )
        val pq2 = new java.util.PriorityQueue[String]()
        pq2.add("one")
        pq2.add("two")
        pq2.add("three")
        testIsCollection[java.util.PriorityQueue[String]](pq2) <==> Data.map(
          "iteration" -> expectedIterationForCollection(pq2),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.ArrayDeque[String]](new java.util.ArrayDeque[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
      }

      test("for java.util.Set") {
        val set: java.util.Set[String] = new java.util.HashSet[String]() {
          add("one")
          add("two")
          add("three")
        }
        testIsCollection(set) <==> Data.map(
          "iteration" -> expectedIterationForCollection(set),
          "building" -> Data("[one]")
        )
        val hs2 = new java.util.HashSet[String]()
        hs2.add("one")
        hs2.add("two")
        hs2.add("three")
        testIsCollection[java.util.HashSet[String]](hs2) <==> Data.map(
          "iteration" -> expectedIterationForCollection(hs2),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.LinkedHashSet[String]](new java.util.LinkedHashSet[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
        testIsCollection[java.util.TreeSet[String]](new java.util.TreeSet[String]() {
          add("three")
          add("one")
          add("two")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("three"),
            Data("two")
          ),
          "building" -> Data("[one]")
        )
      }

      test("for java.util.BitSet") {
        testIsCollection {
          val bs = new java.util.BitSet()
          bs.set(1)
          bs.set(2)
          bs.set(3)
          bs
        } <==> Data.map(
          "iteration" -> Data.list(
            Data("1"),
            Data("2"),
            Data("3")
          ),
          "building" -> Data("<not a collection of string>")
        )
      }

      test("for java.util.stream.BaseStream") {
        val stream: java.util.stream.Stream[String] = java.util.stream.Stream.of("one", "two", "three")
        testIsCollection(stream) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("java.util.stream.ReferencePipeline")
        )
        testIsCollection(java.util.stream.Stream.of("one", "two", "three")) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("java.util.stream.ReferencePipeline")
        )
        testIsCollection(java.util.stream.IntStream.of(1, 2, 3)) <==> Data.map(
          "iteration" -> Data.list(
            Data("1"),
            Data("2"),
            Data("3")
          ),
          "building" -> Data("<not a collection of string>")
        )
        testIsCollection(java.util.stream.LongStream.of(1L, 2L, 3L)) <==> Data.map(
          "iteration" -> Data.list(
            Data("1"),
            Data("2"),
            Data("3")
          ),
          "building" -> Data("<not a collection of string>")
        )
        testIsCollection(java.util.stream.DoubleStream.of(1.0, 2.0, 3.0)) <==> Data.map(
          "iteration" -> Data.list(
            Data("1.0"),
            Data("2.0"),
            Data("3.0")
          ),
          "building" -> Data("<not a collection of string>")
        )
      }

      test("for java.util.Dictionary") {
        @scala.annotation.nowarn
        val dict: java.util.Dictionary[Int, String] = new java.util.Hashtable[Int, String]() {
          put(1, "one")
          put(2, "two")
        }
        testIsCollection(dict) <==> Data.map(
          "iteration" -> expectedIterationForDictionary(dict),
          "building" -> Data("{1=one}")
        )
        val ht = new java.util.Hashtable[Int, String]()
        ht.put(1, "one")
        ht.put(2, "two")
        testIsCollection[java.util.Hashtable[Int, String]](ht) <==> Data.map(
          "iteration" -> expectedIterationForDictionary(ht),
          "building" -> Data("{1=one}")
        )
        val props = new java.util.Properties()
        props.put("one", "1")
        props.put("two", "2")
        testIsCollection(props) <==> Data.map(
          "iteration" -> expectedIterationForDictionary(props),
          "building" -> Data("<not a map of int and string>")
        )
      }

      test("for java.util.Map") {
        @scala.annotation.nowarn
        val map: java.util.Map[Int, String] = new java.util.HashMap[Int, String]() {
          put(1, "one")
          put(2, "two")
        }
        testIsCollection(map) <==> Data.map(
          "iteration" -> expectedIterationForMap(map),
          "building" -> Data("{1=one}")
        )
        val hm = new java.util.HashMap[Int, String]()
        hm.put(1, "one")
        hm.put(2, "two")
        testIsCollection[java.util.HashMap[Int, String]](hm) <==> Data.map(
          "iteration" -> expectedIterationForMap(hm),
          "building" -> Data("{1=one}")
        )
        testIsCollection[java.util.LinkedHashMap[Int, String]](new java.util.LinkedHashMap[Int, String]() {
          put(1, "one")
          put(2, "two")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data.map("key" -> Data("1"), "value" -> Data("one")),
            Data.map("key" -> Data("2"), "value" -> Data("two"))
          ),
          "building" -> Data("{1=one}")
        )
        testIsCollection[java.util.TreeMap[Int, String]](new java.util.TreeMap[Int, String]() {
          put(2, "two")
          put(1, "one")
        }) <==> Data.map(
          "iteration" -> Data.list(
            Data.map("key" -> Data("1"), "value" -> Data("one")),
            Data.map("key" -> Data("2"), "value" -> Data("two"))
          ),
          "building" -> Data("{1=one}")
        )
        val whm = new java.util.WeakHashMap[Int, String]()
        whm.put(1, "one")
        whm.put(2, "two")
        testIsCollection[java.util.WeakHashMap[Int, String]](whm) <==> Data.map(
          "iteration" -> expectedIterationForMap(whm),
          "building" -> Data("{1=one}")
        )
        val ihm = new java.util.IdentityHashMap[Int, String]()
        ihm.put(1, "one")
        ihm.put(2, "two")
        testIsCollection[java.util.IdentityHashMap[Int, String]](ihm) <==> Data.map(
          "iteration" -> expectedIterationForMap(ihm),
          "building" -> Data("{1=one}")
        )
      }

      test("for java.lang.Iterable") {
        // Use an Iterable that is NOT a Collection to ensure this provider handles it
        val iterable: java.lang.Iterable[String] = new java.lang.Iterable[String] {
          override def iterator(): java.util.Iterator[String] =
            java.util.Arrays.asList("one", "two", "three").iterator()
        }
        testIsCollection(iterable) <==> Data.map(
          "iteration" -> Data.list(
            Data("one"),
            Data("two"),
            Data("three")
          ),
          "building" -> Data("[one]")
        )
      }

      test("for java.util.Optional as collection") {
        testIsCollection(java.util.Optional.of("value")) <==> Data.map(
          "iteration" -> Data.list(
            Data("value")
          ),
          "building" -> Data("Optional[one]")
        )
        testIsCollection(java.util.Optional.empty[String]) <==> Data.map(
          "iteration" -> Data.list(),
          "building" -> Data("Optional[one]")
        )
      }

      test("for java.util.EnumSet") {
        testIsCollection(java.util.EnumSet.of(Thread.State.NEW, Thread.State.RUNNABLE)) <==> Data.map(
          "iteration" -> Data.list(
            Data("NEW"),
            Data("RUNNABLE")
          ),
          "building" -> Data("<not a collection of string>")
        )
      }

      test("for java.util.EnumMap") {
        val em = new java.util.EnumMap[Thread.State, String](classOf[Thread.State])
        em.put(Thread.State.NEW, "one")
        em.put(Thread.State.RUNNABLE, "two")
        testIsCollection[java.util.EnumMap[Thread.State, String]](em) <==> Data.map(
          "iteration" -> Data.list(
            Data.map(
              "key" -> Data("NEW"),
              "value" -> Data("one")
            ),
            Data.map(
              "key" -> Data("RUNNABLE"),
              "value" -> Data("two")
            )
          ),
          "building" -> Data("<not a map of int and string>")
        )
      }
    }

    group("class: IsCollectionOf[A, Item].foreach, iterates via foreach") {
      import StdExtensionsFixtures.testIsCollectionForeach

      test("for java.util.ArrayList") {
        testIsCollectionForeach[java.util.ArrayList[String]](new java.util.ArrayList[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.list(
          Data("one"),
          Data("two"),
          Data("three")
        )
      }

      test("for java.util.LinkedList") {
        testIsCollectionForeach[java.util.LinkedList[String]](new java.util.LinkedList[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.list(
          Data("one"),
          Data("two"),
          Data("three")
        )
      }

      test("for java.util.LinkedHashSet") {
        testIsCollectionForeach[java.util.LinkedHashSet[String]](new java.util.LinkedHashSet[String]() {
          add("one")
          add("two")
          add("three")
        }) <==> Data.list(
          Data("one"),
          Data("two"),
          Data("three")
        )
      }

      test("for java.util.LinkedHashMap") {
        testIsCollectionForeach[java.util.LinkedHashMap[Int, String]](new java.util.LinkedHashMap[Int, String]() {
          put(1, "one")
          put(2, "two")
        }) <==> Data.list(
          Data.map("key" -> Data("1"), "value" -> Data("one")),
          Data.map("key" -> Data("2"), "value" -> Data("two"))
        )
      }

      test("for java.util.TreeMap") {
        testIsCollectionForeach[java.util.TreeMap[Int, String]](new java.util.TreeMap[Int, String]() {
          put(2, "two")
          put(1, "one")
        }) <==> Data.list(
          Data.map("key" -> Data("1"), "value" -> Data("one")),
          Data.map("key" -> Data("2"), "value" -> Data("two"))
        )
      }

      test("for java.lang.Iterable") {
        val iterable: java.lang.Iterable[String] = new java.lang.Iterable[String] {
          override def iterator(): java.util.Iterator[String] =
            java.util.Arrays.asList("one", "two", "three").iterator()
        }
        testIsCollectionForeach(iterable) <==> Data.list(
          Data("one"),
          Data("two"),
          Data("three")
        )
      }

      test("for java.util.Iterator") {
        testIsCollectionForeach(java.util.Arrays.asList("one", "two", "three").iterator()) <==> Data.list(
          Data("one"),
          Data("two"),
          Data("three")
        )
      }

      test("for java.util.Enumeration") {
        testIsCollectionForeach(
          java.util.Collections.enumeration(java.util.Arrays.asList("one", "two", "three"))
        ) <==> Data.list(
          Data("one"),
          Data("two"),
          Data("three")
        )
      }

      test("for java.util.BitSet") {
        testIsCollectionForeach {
          val bs = new java.util.BitSet()
          bs.set(1)
          bs.set(3)
          bs.set(5)
          bs
        } <==> Data.list(
          Data("1"),
          Data("3"),
          Data("5")
        )
      }

      test("for java.util.stream.Stream") {
        testIsCollectionForeach(java.util.stream.Stream.of("one", "two", "three")) <==> Data.list(
          Data("one"),
          Data("two"),
          Data("three")
        )
      }

      test("for java.util.stream.IntStream") {
        testIsCollectionForeach(java.util.stream.IntStream.of(1, 2, 3)) <==> Data.list(
          Data("1"),
          Data("2"),
          Data("3")
        )
      }

      test("for java.util.stream.LongStream") {
        testIsCollectionForeach(java.util.stream.LongStream.of(1L, 2L, 3L)) <==> Data.list(
          Data("1"),
          Data("2"),
          Data("3")
        )
      }

      test("for java.util.stream.DoubleStream") {
        testIsCollectionForeach(java.util.stream.DoubleStream.of(1.0, 2.0, 3.0)) <==> Data.list(
          Data("1.0"),
          Data("2.0"),
          Data("3.0")
        )
      }

      test("for java.util.Optional") {
        testIsCollectionForeach(java.util.Optional.of("value")) <==> Data.list(Data("value"))
        testIsCollectionForeach(java.util.Optional.empty[String]) <==> Data.list()
      }

      test("for java.util.Hashtable") {
        val ht = new java.util.Hashtable[Int, String]()
        ht.put(1, "one")
        val result = testIsCollectionForeach[java.util.Hashtable[Int, String]](ht)
        assert(result.asList.exists(_.size == 1))
      }

      test("for java.util.Properties") {
        val props = new java.util.Properties()
        props.put("key", "value")
        val result = testIsCollectionForeach(props)
        assert(result.asList.exists(_.size == 1))
      }

      test("for java.util.EnumMap") {
        val em = new java.util.EnumMap[Thread.State, String](classOf[Thread.State])
        em.put(Thread.State.NEW, "one")
        em.put(Thread.State.RUNNABLE, "two")
        testIsCollectionForeach[java.util.EnumMap[Thread.State, String]](em) <==> Data.list(
          Data.map("key" -> Data("NEW"), "value" -> Data("one")),
          Data.map("key" -> Data("RUNNABLE"), "value" -> Data("two"))
        )
      }
    }

    group("class: IsOption[A], returns preprocessed option") {
      import StdExtensionsFixtures.testIsOption

      test("for Java Optional") {
        testIsOption(java.util.Optional.of("value")) <==> Data.map(
          "folding" -> Data("some: value"),
          "getOrElse" -> Data("value"),
          "building" -> Data.map(
            "some" -> Data("Optional[test]"),
            "empty" -> Data("Optional.empty")
          )
        )
        testIsOption(java.util.Optional.empty[String]) <==> Data.map(
          "folding" -> Data("empty"),
          "getOrElse" -> Data("default"),
          "building" -> Data.map(
            "some" -> Data("Optional[test]"),
            "empty" -> Data("Optional.empty")
          )
        )
      }

      test("for Java OptionalInt") {
        testIsOption(java.util.OptionalInt.of(42)) <==> Data.map(
          "folding" -> Data("some: 42"),
          "getOrElse" -> Data("<not an option of string>"),
          "building" -> Data("<not an option of string>")
        )
        testIsOption(java.util.OptionalInt.empty()) <==> Data.map(
          "folding" -> Data("empty"),
          "getOrElse" -> Data("<not an option of string>"),
          "building" -> Data("<not an option of string>")
        )
      }

      test("for Java OptionalLong") {
        testIsOption(java.util.OptionalLong.of(42L)) <==> Data.map(
          "folding" -> Data("some: 42"),
          "getOrElse" -> Data("<not an option of string>"),
          "building" -> Data("<not an option of string>")
        )
        testIsOption(java.util.OptionalLong.empty()) <==> Data.map(
          "folding" -> Data("empty"),
          "getOrElse" -> Data("<not an option of string>"),
          "building" -> Data("<not an option of string>")
        )
      }

      test("for Java OptionalDouble") {
        testIsOption(java.util.OptionalDouble.of(3.14)) <==> Data.map(
          "folding" -> Data("some: 3.14"),
          "getOrElse" -> Data("<not an option of string>"),
          "building" -> Data("<not an option of string>")
        )
        testIsOption(java.util.OptionalDouble.empty()) <==> Data.map(
          "folding" -> Data("empty"),
          "getOrElse" -> Data("<not an option of string>"),
          "building" -> Data("<not an option of string>")
        )
      }
    }

    group("class: IsValueType[A], returns preprocessed value type") {
      import StdExtensionsFixtures.testIsValueType

      test("for Java Byte") {
        testIsValueType(java.lang.Byte.valueOf(42.toByte)) <==> Data.map(
          "unwrapping" -> Data("unwrapped: 42"),
          "wrapping" -> Data("<not a value type of string>")
        )
      }
      test("for Java Boolean") {
        testIsValueType(java.lang.Boolean.valueOf(true)) <==> Data.map(
          "unwrapping" -> Data("unwrapped: true"),
          "wrapping" -> Data("<not a value type of string>")
        )
      }
      test("for Java Character") {
        testIsValueType(java.lang.Character.valueOf('A')) <==> Data.map(
          "unwrapping" -> Data("unwrapped: A"),
          "wrapping" -> Data("<not a value type of string>")
        )
      }
      test("for Java Integer") {
        testIsValueType(java.lang.Integer.valueOf(42)) <==> Data.map(
          "unwrapping" -> Data("unwrapped: 42"),
          "wrapping" -> Data("<not a value type of string>")
        )
      }
      test("for Java Long") {
        testIsValueType(java.lang.Long.valueOf(42L)) <==> Data.map(
          "unwrapping" -> Data("unwrapped: 42"),
          "wrapping" -> Data("<not a value type of string>")
        )
      }
      test("for Java Short") {
        testIsValueType(java.lang.Short.valueOf(42.toShort)) <==> Data.map(
          "unwrapping" -> Data("unwrapped: 42"),
          "wrapping" -> Data("<not a value type of string>")
        )
      }
      test("for Java Float") {
        testIsValueType(java.lang.Float.valueOf(42.0f)) <==> Data.map(
          "unwrapping" -> Data("unwrapped: 42.0"),
          "wrapping" -> Data("<not a value type of string>")
        )
      }
      test("for Java Double") {
        testIsValueType(java.lang.Double.valueOf(42.0)) <==> Data.map(
          "unwrapping" -> Data("unwrapped: 42.0"),
          "wrapping" -> Data("<not a value type of string>")
        )
      }
    }

    group("class: CtorLikes[A], Java boxed types should include valueOf method reference") {
      import StdExtensionsFixtures.testCtorLikes

      def containsCtor(data: Data, ctorType: String, methodName: String): Boolean =
        data.get("ctors").flatMap(_.asList).exists { ctors =>
          ctors.exists { ctor =>
            ctor.get("type").contains(Data(ctorType)) &&
            ctor.get("method").contains(Data(methodName))
          }
        }

      test("for java.lang.Boolean") {
        val result = testCtorLikes[java.lang.Boolean]
        assert(
          containsCtor(result, "PlainValue", "valueOf"),
          s"Expected PlainValue ctor with 'valueOf', got: ${result.render}"
        )
      }

      test("for java.lang.Integer") {
        val result = testCtorLikes[java.lang.Integer]
        assert(
          containsCtor(result, "PlainValue", "valueOf"),
          s"Expected PlainValue ctor with 'valueOf', got: ${result.render}"
        )
      }

      test("for java.lang.Long") {
        val result = testCtorLikes[java.lang.Long]
        assert(
          containsCtor(result, "PlainValue", "valueOf"),
          s"Expected PlainValue ctor with 'valueOf', got: ${result.render}"
        )
      }
    }
    group("class: IsCollection[A], Java item/key/value types, building and size hint") {
      import StdExtensionsFixtures.{testBuildAndIterate, testCollectionTypes, testSizeHint}

      test("for java.util.List and java.util.Map") {
        testCollectionTypes[java.util.List[String]] <==> Data.map(
          "item" -> Data("java.lang.String"),
          "ctorResult" -> Data("java.util.List[java.lang.String]"),
          "build" -> Data("PlainValue"),
          "asMap" -> Data("<not a map>"),
          "IsMap" -> Data("<not a map>")
        )
        testCollectionTypes[java.util.Map[Int, String]] <==> Data.map(
          "item" -> Data("java.util.Map.Entry[scala.Int, java.lang.String]"),
          "ctorResult" -> Data("java.util.Map[scala.Int, java.lang.String]"),
          "build" -> Data("PlainValue"),
          "asMap" -> Data.map("key" -> Data("scala.Int"), "value" -> Data("java.lang.String")),
          "IsMap" -> Data.map("key" -> Data("scala.Int"), "value" -> Data("java.lang.String"))
        )
      }

      test("builds Java collections which can be iterated again") {
        def built(one: Data, two: Data): Data = Data.map("one" -> one, "two" -> two)
        testBuildAndIterate[java.util.List[Int]] <==> built(Data.list(Data("1")), Data.list(Data("1"), Data("2")))
        testBuildAndIterate[java.util.ArrayList[String]] <==> built(
          Data.list(Data("a")),
          Data.list(Data("a"), Data("b"))
        )
        testBuildAndIterate[java.util.TreeSet[Int]] <==> built(Data.list(Data("1")), Data.list(Data("1"), Data("2")))
        testBuildAndIterate[java.util.BitSet] <==> built(Data.list(Data("1")), Data.list(Data("1"), Data("2")))
        testBuildAndIterate[java.util.Iterator[Int]] <==> built(Data.list(Data("1")), Data.list(Data("1"), Data("2")))
        testBuildAndIterate[java.util.TreeMap[Int, String]] <==> built(
          Data.list(Data("1=a")),
          Data.list(Data("1=a"), Data("2=b"))
        )
        testBuildAndIterate[java.util.Optional[Int]] <==> built(
          Data.list(Data("1")),
          Data("error: Expected at most 1 element for Optional, got 2")
        )
        testBuildAndIterate[java.util.stream.Stream[Int]] <==> built(
          Data.list(Data("1")),
          Data.list(Data("1"), Data("2"))
        )
        testBuildAndIterate[java.util.stream.IntStream] <==> built(
          Data.list(Data("1")),
          Data.list(Data("1"), Data("2"))
        )
        testBuildAndIterate[java.lang.Iterable[Int]] <==> built(Data.list(Data("1")), Data.list(Data("1"), Data("2")))
        testBuildAndIterate[java.util.Enumeration[Int]] <==> built(
          Data.list(Data("1")),
          Data.list(Data("1"), Data("2"))
        )
        testBuildAndIterate[java.util.LinkedHashSet[String]] <==> built(
          Data.list(Data("a")),
          Data.list(Data("a"), Data("b"))
        )
        testBuildAndIterate[java.util.LinkedHashMap[Int, String]] <==> built(
          Data.list(Data("1=a")),
          Data.list(Data("1=a"), Data("2=b"))
        )
        testBuildAndIterate[java.util.Hashtable[Int, String]] <==> built(
          Data.list(Data("(1,a)")),
          Data.list(Data("(2,b)"), Data("(1,a)"))
        )
      }

      test("size hint is computed for Java collections and absent for single-pass sources") {
        testSizeHint(java.util.Arrays.asList("a", "b", "c")) <==> Data(3)
        testSizeHint(java.util.Arrays.asList("a", "b", "c").iterator()) <==> Data("<no size hint>")
        testSizeHint(
          java.util.Collections.enumeration(java.util.Arrays.asList("a", "b", "c"))
        ) <==> Data("<no size hint>")
        testSizeHint(java.util.stream.Stream.of("a", "b", "c")) <==> Data("<no size hint>")
      }
    }

    group("class: IsOption[A], Java item types and orElse") {
      import StdExtensionsFixtures.{testIsOptionOrElse, testIsOptionTypes}

      test("for Java Optional and its primitive specializations") {
        testIsOptionTypes[java.util.Optional[String]] <==> Data.map("item" -> Data("java.lang.String"))
        testIsOptionTypes[java.util.OptionalInt] <==> Data.map("item" -> Data("scala.Int"))
        testIsOptionTypes[java.util.OptionalLong] <==> Data.map("item" -> Data("scala.Long"))
        testIsOptionTypes[java.util.OptionalDouble] <==> Data.map("item" -> Data("scala.Double"))
      }

      test("orElse keeps a present Optional and falls back for an empty one") {
        testIsOptionOrElse(java.util.Optional.of("value"), java.util.Optional.of("default")) <==>
          Data("Optional[value]")
        testIsOptionOrElse(java.util.Optional.empty[String](), java.util.Optional.of("default")) <==>
          Data("Optional[default]")
        testIsOptionOrElse(java.util.OptionalInt.empty(), java.util.OptionalInt.of(2)) <==> Data("OptionalInt[2]")
      }
    }

    group("class: IsValueType[A], Java boxed types inner types and provenance") {
      import StdExtensionsFixtures.testValueTypeInfo

      test("for java.lang.Integer") {
        testValueTypeInfo[java.lang.Integer] <==> Data.map(
          "inner" -> Data("scala.Int"),
          "wrap" -> Data("PlainValue"),
          "ctors" -> Data.list((1 to 6).map(_ => Data("PlainValue"))*),
          "provenance" -> Data.map(
            "provider" -> Data("hearth.std.extensions.IsValueTypeProviderForJavaInteger"),
            "isBuiltIn" -> Data(true)
          )
        )
      }
    }

    group("lastMatchProvenance for Java types") {
      import StdExtensionsFixtures.testProvenance

      test("names the Java providers") {
        testProvenance[java.util.Optional[String]] <==> Data.map(
          "IsCollection" -> Data.map(
            "provider" -> Data("hearth.std.extensions.IsCollectionProviderForJavaOptional"),
            "isBuiltIn" -> Data(true)
          ),
          "IsOption" -> Data.map(
            "provider" -> Data("hearth.std.extensions.IsOptionProviderForJavaOptional"),
            "isBuiltIn" -> Data(true)
          ),
          "IsEither" -> Data("<none>"),
          "IsValueType" -> Data("<none>")
        )
      }
    }
  }
}
