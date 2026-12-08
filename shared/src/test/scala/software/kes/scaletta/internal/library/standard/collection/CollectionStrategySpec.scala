package software.kes.scaletta.internal.library.standard.collection

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api.{ArgumentReader, Callback, NativeStep}

import scala.annotation.tailrec
import scala.collection.immutable.ArraySeq

final class CollectionStrategySpec extends AnyFunSpec with Matchers {

  final class TestCallback(arity: Int, body: Vector[Any] => Any) extends Callback {
    private val args = new Array[Any](arity)

    def setArgument(index: Int, value: Any): Unit = {
      args(index) = value
    }

    def invoke(): Any = body(args.toVector)
  }

  final class TestArgumentReader(arguments: Vector[Any]) extends ArgumentReader {
    def argCount: Int = arguments.length

    def toVector: Vector[Any] = arguments

    def toArray: Array[Any] = arguments.toArray

    def read(index: Int): Any = arguments(index)

    def readBoolean(index: Int): Boolean = arguments(index).asInstanceOf[Boolean]

    def readInt(index: Int): Int = arguments(index).asInstanceOf[Int]

    def readLong(index: Int): Long = arguments(index).asInstanceOf[Long]

    def readShort(index: Int): Short = arguments(index).asInstanceOf[Short]

    def readByte(index: Int): Byte = arguments(index).asInstanceOf[Byte]

    def readChar(index: Int): Char = arguments(index).asInstanceOf[Char]

    def readDouble(index: Int): Double = arguments(index).asInstanceOf[Double]

    def readFloat(index: Int): Float = arguments(index).asInstanceOf[Float]

    def readObject(index: Int): AnyRef = arguments(index).asInstanceOf[AnyRef]

    def unsafeReadBooleanArray(index: Int): ArraySeq[Boolean] = arguments(index).asInstanceOf[ArraySeq[Boolean]]

    def unsafeReadByteArray(index: Int): ArraySeq[Byte] = arguments(index).asInstanceOf[ArraySeq[Byte]]

    def unsafeReadCharArray(index: Int): ArraySeq[Char] = arguments(index).asInstanceOf[ArraySeq[Char]]

    def unsafeReadDoubleArray(index: Int): ArraySeq[Double] = arguments(index).asInstanceOf[ArraySeq[Double]]

    def unsafeReadFloatArray(index: Int): ArraySeq[Float] = arguments(index).asInstanceOf[ArraySeq[Float]]

    def unsafeReadIntArray(index: Int): ArraySeq[Int] = arguments(index).asInstanceOf[ArraySeq[Int]]

    def unsafeReadLongArray(index: Int): ArraySeq[Long] = arguments(index).asInstanceOf[ArraySeq[Long]]

    def unsafeReadShortArray(index: Int): ArraySeq[Short] = arguments(index).asInstanceOf[ArraySeq[Short]]
  }

  @tailrec
  private def runStep(step: NativeStep): Any =
    step match {
      case NativeStep.Done(value) => value
      case NativeStep.Call(target, continuation) =>
        val result = target.asInstanceOf[TestCallback].invoke()
        runStep(continuation(result))
    }

  describe("CollectionStrategy implementations") {
    it("VectorStrategy should create empty, build and convert to iterator") {
      VectorStrategy.makeEmpty() shouldBe Vector.empty
      val builder = VectorStrategy.makeBuilder()
      VectorStrategy.addElement(builder, 11)
      VectorStrategy.addElement(builder, 23)
      VectorStrategy.makeResult(builder) shouldBe Vector(11, 23)
      VectorStrategy.toIterator(Vector(11, 23)).toList shouldBe List(11, 23)
    }

    it("ListStrategy should create empty, build and convert to iterator") {
      ListStrategy.makeEmpty() shouldBe Nil
      val builder = ListStrategy.makeBuilder()
      ListStrategy.addElement(builder, 11)
      ListStrategy.addElement(builder, 23)
      ListStrategy.makeResult(builder) shouldBe List(11, 23)
      ListStrategy.toIterator(List(11, 23)).toList shouldBe List(11, 23)
    }

    it("SetStrategy should create empty, build and convert to iterator") {
      SetStrategy.makeEmpty() shouldBe Set.empty
      val builder = SetStrategy.makeBuilder()
      SetStrategy.addElement(builder, 11)
      SetStrategy.addElement(builder, 23)
      SetStrategy.makeResult(builder) shouldBe Set(11, 23)
      SetStrategy.toIterator(Set(11, 23)).toSet shouldBe Set(11, 23)
    }

    it("IterableDynamicStrategy should construct vector-based collections") {
      IterableDynamicStrategy.makeEmpty() shouldBe Vector.empty
      val builder = IterableDynamicStrategy.makeBuilder()
      IterableDynamicStrategy.addElement(builder, 17)
      IterableDynamicStrategy.makeResult(builder).toList shouldBe List(17)
      IterableDynamicStrategy.toIterator(List(17, 19)).toList shouldBe List(17, 19)
    }
  }

  describe("IterableDynamicDelegation") {
    it("should select the matching strategy based on receiver type") {
      val customIterable: Iterable[Int] = new Iterable[Int] {
        def iterator: Iterator[Int] = Iterator(3, 5)
      }
      IterableDynamicDelegation.selectStrategy(Vector(3, 5)) shouldBe VectorStrategy
      IterableDynamicDelegation.selectStrategy(List(3, 5)) shouldBe ListStrategy
      IterableDynamicDelegation.selectStrategy(Set(3, 5)) shouldBe SetStrategy
      IterableDynamicDelegation.selectStrategy(customIterable) shouldBe VectorStrategy
    }

    it("should delegate take, drop, and slice across collection types") {
      val vec = Vector(7, 11, 13, 17)
      val lst = List(7, 11, 13, 17)
      val st = Set(7, 11, 13, 17)

      IterableDynamicDelegation.take(vec, 2) shouldBe Vector(7, 11)
      IterableDynamicDelegation.take(lst, 2) shouldBe List(7, 11)
      IterableDynamicDelegation.take(st, 2).asInstanceOf[Set[Int]].size shouldBe 2

      IterableDynamicDelegation.drop(vec, 2) shouldBe Vector(13, 17)
      IterableDynamicDelegation.drop(lst, 2) shouldBe List(13, 17)

      IterableDynamicDelegation.slice(vec, 1, 3) shouldBe Vector(11, 13)
      IterableDynamicDelegation.slice(lst, 1, 3) shouldBe List(11, 13)
    }
  }

  describe("Strict Slicing & Direct Handlers in IterableBase") {
    val strat = VectorStrategy

    it("takeImpl should take n elements or return empty on n <= 0") {
      strat.takeImpl(new TestArgumentReader(Vector(Vector(7, 11, 13), 2))) shouldBe Vector(7, 11)
      strat.takeImpl(new TestArgumentReader(Vector(Vector(7, 11, 13), 0))) shouldBe Vector.empty
      strat.takeImpl(new TestArgumentReader(Vector(Vector(7, 11, 13), -1))) shouldBe Vector.empty
    }

    it("dropImpl should drop n elements") {
      strat.dropImpl(new TestArgumentReader(Vector(Vector(7, 11, 13), 1))) shouldBe Vector(11, 13)
      strat.dropImpl(new TestArgumentReader(Vector(Vector(7, 11, 13), 0))) shouldBe Vector(7, 11, 13)
      strat.dropImpl(new TestArgumentReader(Vector(Vector(7, 11, 13), 5))) shouldBe Vector.empty
    }

    it("sliceImpl should slice range") {
      strat.sliceImpl(new TestArgumentReader(Vector(Vector(7, 11, 13, 17, 19), 1, 4))) shouldBe Vector(11, 13, 17)
      strat.sliceImpl(new TestArgumentReader(Vector(Vector(7, 11, 13), 2, 1))) shouldBe Vector.empty
    }

    it("tailImpl should return tail or throw if empty") {
      strat.tailImpl(new TestArgumentReader(Vector(Vector(7, 11, 13)))) shouldBe Vector(11, 13)
      assertThrows[UnsupportedOperationException] {
        strat.tailImpl(new TestArgumentReader(Vector(Vector.empty)))
      }
    }

    it("initImpl should return init or throw if empty") {
      strat.initImpl(new TestArgumentReader(Vector(Vector(7, 11, 13)))) shouldBe Vector(7, 11)
      assertThrows[UnsupportedOperationException] {
        strat.initImpl(new TestArgumentReader(Vector(Vector.empty)))
      }
    }

    it("splitAtImpl should split into prefix and suffix") {
      val (left, right) = strat.splitAtImpl(new TestArgumentReader(Vector(Vector(7, 11, 13, 17), 2)))
      left shouldBe Vector(7, 11)
      right shouldBe Vector(13, 17)
    }

    it("concatImpl should concatenate collections") {
      strat.concatImpl(new TestArgumentReader(Vector(Vector(7, 11), List(13, 17)))) shouldBe Vector(7, 11, 13, 17)
    }

    it("zipImpl should pair elements until shortest is exhausted") {
      strat.zipImpl(new TestArgumentReader(Vector(Vector(7, 11, 13), List("a", "b")))) shouldBe Vector((7, "a"), (11, "b"))
    }

    it("zipWithIndexImpl should pair elements with 0-based indices") {
      strat.zipWithIndexImpl(new TestArgumentReader(Vector(Vector(7, 11, 13)))) shouldBe Vector((7, 0), (11, 1), (13, 2))
    }
  }

  describe("Direct Terminal Inspections") {
    val strat = ListStrategy

    it("headOptionImpl should return Some or None") {
      strat.headOptionImpl(new TestArgumentReader(Vector(List(17, 19)))) shouldBe Some(17)
      strat.headOptionImpl(new TestArgumentReader(Vector(Nil))) shouldBe None
    }

    it("lastOptionImpl should return Some or None") {
      strat.lastOptionImpl(new TestArgumentReader(Vector(List(17, 19, 23)))) shouldBe Some(23)
      strat.lastOptionImpl(new TestArgumentReader(Vector(Nil))) shouldBe None
    }

    it("mkStringImpl should handle 0, 1, and 3 argument variations") {
      strat.mkStringImpl(new TestArgumentReader(Vector(List(3, 5, 7)))) shouldBe "357"
      strat.mkStringImpl(new TestArgumentReader(Vector(List(3, 5, 7), ","))) shouldBe "3,5,7"
      strat.mkStringImpl(new TestArgumentReader(Vector(List(3, 5, 7), "[", ";", "]"))) shouldBe "[3;5;7]"
    }
  }

  describe("Higher-Order State Machines") {
    val strat = VectorStrategy

    it("takeWhileImpl should take while predicate is true") {
      val isOdd = new TestCallback(1, args => args(0).asInstanceOf[Int] % 2 != 0)
      val input = Vector(3, 5, 7, 8, 9, 11)
      val step = strat.takeWhileImpl(new TestArgumentReader(Vector(input, isOdd)))
      runStep(step) shouldBe Vector(3, 5, 7)
    }

    it("dropWhileImpl should drop while predicate is true and retain remainder") {
      val isOdd = new TestCallback(1, args => args(0).asInstanceOf[Int] % 2 != 0)
      val input = Vector(3, 5, 7, 8, 9, 11)
      val step = strat.dropWhileImpl(new TestArgumentReader(Vector(input, isOdd)))
      runStep(step) shouldBe Vector(8, 9, 11)
    }

    it("scanLeftImpl should produce cumulative results starting with seed") {
      val add = new TestCallback(2, args => args(0).asInstanceOf[Int] + args(1).asInstanceOf[Int])
      val input = Vector(3, 5, 7)
      val step = strat.scanLeftImpl(new TestArgumentReader(Vector(input, 1, add)))
      runStep(step) shouldBe Vector(1, 4, 9, 16)
    }

    it("partitionImpl should split into true and false collections") {
      val isGt5 = new TestCallback(1, args => args(0).asInstanceOf[Int] > 5)
      val input = Vector(3, 7, 2, 11, 5)
      val step = strat.partitionImpl(new TestArgumentReader(Vector(input, isGt5)))
      runStep(step) shouldBe(Vector(7, 11), Vector(3, 2, 5))
    }

    it("spanImpl should split at first false element") {
      val isOdd = new TestCallback(1, args => args(0).asInstanceOf[Int] % 2 != 0)
      val input = Vector(3, 5, 8, 9, 11)
      val step = strat.spanImpl(new TestArgumentReader(Vector(input, isOdd)))
      runStep(step) shouldBe(Vector(3, 5), Vector(8, 9, 11))
    }

    it("foldLeftImpl should fold elements with binary operation") {
      val mult = new TestCallback(2, args => args(0).asInstanceOf[Int] * args(1).asInstanceOf[Int])
      val input = Vector(3, 5, 7)
      val step = strat.foldLeftImpl(new TestArgumentReader(Vector(input, 2, mult)))
      runStep(step) shouldBe 210
    }

    it("reduceLeftImpl should reduce elements or throw on empty") {
      val add = new TestCallback(2, args => args(0).asInstanceOf[Int] + args(1).asInstanceOf[Int])
      val input = Vector(3, 5, 7)
      val step = strat.reduceLeftImpl(new TestArgumentReader(Vector(input, add)))
      runStep(step) shouldBe 15

      assertThrows[UnsupportedOperationException] {
        strat.reduceLeftImpl(new TestArgumentReader(Vector(Vector.empty, add)))
      }
    }

    it("reduceLeftOptionImpl should return Some(reduced) or None") {
      val add = new TestCallback(2, args => args(0).asInstanceOf[Int] + args(1).asInstanceOf[Int])
      val input = Vector(3, 5, 7)
      runStep(strat.reduceLeftOptionImpl(new TestArgumentReader(Vector(input, add)))) shouldBe Some(15)
      runStep(strat.reduceLeftOptionImpl(new TestArgumentReader(Vector(Vector.empty, add)))) shouldBe None
    }

    it("findImpl should short circuit upon first match or return None") {
      val isGt5 = new TestCallback(1, args => args(0).asInstanceOf[Int] > 5)
      val input = Vector(3, 5, 7, 11)
      runStep(strat.findImpl(new TestArgumentReader(Vector(input, isGt5)))) shouldBe Some(7)
      runStep(strat.findImpl(new TestArgumentReader(Vector(Vector(2, 3), isGt5)))) shouldBe None
    }

    it("existsImpl should return true on match and false otherwise") {
      val isGt5 = new TestCallback(1, args => args(0).asInstanceOf[Int] > 5)
      runStep(strat.existsImpl(new TestArgumentReader(Vector(Vector(3, 7), isGt5)))) shouldBe true
      runStep(strat.existsImpl(new TestArgumentReader(Vector(Vector(2, 3), isGt5)))) shouldBe false
      runStep(strat.existsImpl(new TestArgumentReader(Vector(Vector.empty, isGt5)))) shouldBe false
    }

    it("forallImpl should return false on mismatch and true otherwise") {
      val isOdd = new TestCallback(1, args => args(0).asInstanceOf[Int] % 2 != 0)
      runStep(strat.forallImpl(new TestArgumentReader(Vector(Vector(3, 5, 7), isOdd)))) shouldBe true
      runStep(strat.forallImpl(new TestArgumentReader(Vector(Vector(3, 6, 7), isOdd)))) shouldBe false
      runStep(strat.forallImpl(new TestArgumentReader(Vector(Vector.empty, isOdd)))) shouldBe true
    }

    it("countImpl should count matching elements") {
      val isOdd = new TestCallback(1, args => args(0).asInstanceOf[Int] % 2 != 0)
      runStep(strat.countImpl(new TestArgumentReader(Vector(Vector(3, 4, 5, 6, 7), isOdd)))) shouldBe 3
      runStep(strat.countImpl(new TestArgumentReader(Vector(Vector.empty, isOdd)))) shouldBe 0
    }

    it("foreachImpl should execute side-effect for every element") {
      var seen = Vector.empty[Int]
      val action = new TestCallback(1, args => {
        seen = seen :+ args(0).asInstanceOf[Int]
        ()
      })
      runStep(strat.foreachImpl(new TestArgumentReader(Vector(Vector(3, 5, 7), action))))
      seen shouldBe Vector(3, 5, 7)
    }
  }
}
