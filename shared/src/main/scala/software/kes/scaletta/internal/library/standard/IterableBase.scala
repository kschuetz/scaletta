package software.kes.scaletta.internal.library.standard

import software.kes.scaletta.api.{ArgumentReader, NativeStep}
import software.kes.scaletta.internal.library.standard.buildingblocks.{FilterFunction, FlatMapFunction, HigherOrderCommon, MapFunction}
import software.kes.scaletta.internal.library.standard.collection.{CollectionStrategy, IterableOpsRegistration, IterableSupertypeRegistration, SeqOpsRegistration}
import software.kes.scaletta.internal.library.standard.higherorder.Step

trait IterableBase extends CollectionStrategy {

  def toIterator(collection: AnyRef): Iterator[Any] =
    collection.asInstanceOf[C].iterator

  def takeImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val n = reader.readInt(1)
    if (n <= 0) {
      makeEmpty().asInstanceOf[AnyRef]
    } else {
      val iter = toIterator(receiver)
      val builder = makeBuilder()
      var count = 0
      while (count < n && iter.hasNext) {
        addElement(builder, iter.next())
        count += 1
      }
      makeResult(builder).asInstanceOf[AnyRef]
    }
  }

  def dropImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val n = reader.readInt(1)
    val iter = toIterator(receiver)
    if (n > 0) {
      var count = 0
      while (count < n && iter.hasNext) {
        iter.next()
        count += 1
      }
    }
    val builder = makeBuilder()
    while (iter.hasNext) {
      addElement(builder, iter.next())
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def sliceImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val from = math.max(0, reader.readInt(1))
    val until = reader.readInt(2)
    if (until <= from) {
      makeEmpty().asInstanceOf[AnyRef]
    } else {
      val iter = toIterator(receiver)
      var index = 0
      while (index < from && iter.hasNext) {
        iter.next()
        index += 1
      }
      val builder = makeBuilder()
      while (index < until && iter.hasNext) {
        addElement(builder, iter.next())
        index += 1
      }
      makeResult(builder).asInstanceOf[AnyRef]
    }
  }

  def tailImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val iter = toIterator(receiver)
    if (iter.isEmpty) {
      throw new UnsupportedOperationException("empty.tail")
    }
    iter.next()
    val builder = makeBuilder()
    while (iter.hasNext) {
      addElement(builder, iter.next())
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def initImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val iter = toIterator(receiver)
    if (iter.isEmpty) {
      throw new UnsupportedOperationException("empty.init")
    }
    val builder = makeBuilder()
    var prev = iter.next()
    while (iter.hasNext) {
      addElement(builder, prev)
      prev = iter.next()
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def splitAtImpl(reader: ArgumentReader): (AnyRef, AnyRef) = {
    val receiver = reader.readObject(0)
    val n = reader.readInt(1)
    val iter = toIterator(receiver)
    val leftBuilder = makeBuilder()
    val rightBuilder = makeBuilder()
    if (n > 0) {
      var count = 0
      while (count < n && iter.hasNext) {
        addElement(leftBuilder, iter.next())
        count += 1
      }
    }
    while (iter.hasNext) {
      addElement(rightBuilder, iter.next())
    }
    (makeResult(leftBuilder).asInstanceOf[AnyRef], makeResult(rightBuilder).asInstanceOf[AnyRef])
  }

  def concatImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val suffix = reader.readObject(1).asInstanceOf[IterableOnce[Any]]
    val builder = makeBuilder()
    val iter1 = toIterator(receiver)
    while (iter1.hasNext) {
      addElement(builder, iter1.next())
    }
    val iter2 = suffix.iterator
    while (iter2.hasNext) {
      addElement(builder, iter2.next())
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def prependedImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val elem = reader.readObject(1)
    val builder = makeBuilder()
    addElement(builder, elem)
    val iter = toIterator(receiver)
    while (iter.hasNext) {
      addElement(builder, iter.next())
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def appendedImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val elem = reader.readObject(1)
    val builder = makeBuilder()
    val iter = toIterator(receiver)
    while (iter.hasNext) {
      addElement(builder, iter.next())
    }
    addElement(builder, elem)
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def prependedAllImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val prefix = reader.readObject(1).asInstanceOf[IterableOnce[Any]]
    val builder = makeBuilder()
    val iterPrefix = prefix.iterator
    while (iterPrefix.hasNext) {
      addElement(builder, iterPrefix.next())
    }
    val iter = toIterator(receiver)
    while (iter.hasNext) {
      addElement(builder, iter.next())
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def appendedAllImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val suffix = reader.readObject(1).asInstanceOf[IterableOnce[Any]]
    val builder = makeBuilder()
    val iter = toIterator(receiver)
    while (iter.hasNext) {
      addElement(builder, iter.next())
    }
    val iterSuffix = suffix.iterator
    while (iterSuffix.hasNext) {
      addElement(builder, iterSuffix.next())
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def padToImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val len = reader.readInt(1)
    val elem = reader.readObject(2)
    val builder = makeBuilder()
    val iter = toIterator(receiver)
    var count = 0
    while (iter.hasNext) {
      addElement(builder, iter.next())
      count += 1
    }
    while (count < len) {
      addElement(builder, elem)
      count += 1
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def patchImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val from = math.max(0, reader.readInt(1))
    val other = reader.readObject(2).asInstanceOf[IterableOnce[Any]]
    val replaced = math.max(0, reader.readInt(3))
    val builder = makeBuilder()
    val iter = toIterator(receiver)
    var index = 0
    while (index < from && iter.hasNext) {
      addElement(builder, iter.next())
      index += 1
    }
    val otherIter = other.iterator
    while (otherIter.hasNext) {
      addElement(builder, otherIter.next())
    }
    var dropped = 0
    while (dropped < replaced && iter.hasNext) {
      iter.next()
      dropped += 1
    }
    while (iter.hasNext) {
      addElement(builder, iter.next())
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def zipImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val that = reader.readObject(1).asInstanceOf[IterableOnce[Any]]
    val iter1 = toIterator(receiver)
    val iter2 = that.iterator
    val builder = makeBuilder()
    while (iter1.hasNext && iter2.hasNext) {
      addElement(builder, (iter1.next(), iter2.next()))
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def zipWithIndexImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    val iter = toIterator(receiver)
    val builder = makeBuilder()
    var index = 0
    while (iter.hasNext) {
      addElement(builder, (iter.next(), index))
      index += 1
    }
    makeResult(builder).asInstanceOf[AnyRef]
  }

  def isEmptyImpl(reader: ArgumentReader): Boolean = {
    val receiver = reader.readObject(0)
    receiver match {
      case it: Iterable[_] => it.isEmpty
      case _ => toIterator(receiver).isEmpty
    }
  }

  def nonEmptyImpl(reader: ArgumentReader): Boolean = {
    val receiver = reader.readObject(0)
    receiver match {
      case it: Iterable[_] => it.nonEmpty
      case _ => toIterator(receiver).nonEmpty
    }
  }

  def sizeImpl(reader: ArgumentReader): Int = {
    val receiver = reader.readObject(0)
    receiver match {
      case coll: Iterable[_] => coll.size
      case _ => toIterator(receiver).size
    }
  }

  def knownSizeImpl(reader: ArgumentReader): Int = {
    val receiver = reader.readObject(0)
    receiver match {
      case coll: Iterable[_] => coll.knownSize
      case _ => toIterator(receiver).knownSize
    }
  }

  def hasDefiniteSizeImpl(reader: ArgumentReader): Boolean = {
    val receiver = reader.readObject(0)
    receiver match {
      case coll: Iterable[_] => coll.hasDefiniteSize
      case _ => toIterator(receiver).hasDefiniteSize
    }
  }

  def headImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    receiver match {
      case it: Iterable[_] => it.head.asInstanceOf[AnyRef]
      case _ =>
        val iter = toIterator(receiver)
        if (iter.isEmpty) {
          throw new NoSuchElementException("head of empty collection")
        }
        iter.next().asInstanceOf[AnyRef]
    }
  }

  def lastImpl(reader: ArgumentReader): AnyRef = {
    val receiver = reader.readObject(0)
    receiver match {
      case it: Iterable[_] => it.last.asInstanceOf[AnyRef]
      case _ =>
        val iter = toIterator(receiver)
        if (iter.isEmpty) {
          throw new NoSuchElementException("last of empty collection")
        }
        var last = iter.next()
        while (iter.hasNext) {
          last = iter.next()
        }
        last.asInstanceOf[AnyRef]
    }
  }

  def headOptionImpl(reader: ArgumentReader): Option[Any] = {
    val receiver = reader.readObject(0)
    receiver match {
      case it: Iterable[_] => it.headOption
      case _ =>
        val iter = toIterator(receiver)
        if (iter.hasNext) Some(iter.next()) else None
    }
  }

  def lastOptionImpl(reader: ArgumentReader): Option[Any] = {
    val receiver = reader.readObject(0)
    receiver match {
      case it: Iterable[_] => it.lastOption
      case _ =>
        val iter = toIterator(receiver)
        if (iter.isEmpty) None
        else {
          var last = iter.next()
          while (iter.hasNext) {
            last = iter.next()
          }
          Some(last)
        }
    }
  }

  def mkStringImpl(reader: ArgumentReader): String = {
    val receiver = reader.readObject(0)
    val coll = receiver match {
      case it: Iterable[_] => it
      case _ => toIterator(receiver)
    }
    reader.argCount match {
      case 1 => coll.mkString
      case 2 => coll.mkString(reader.read(1).toString)
      case 4 => coll.mkString(reader.read(1).toString, reader.read(2).toString, reader.read(3).toString)
      case _ => coll.mkString
    }
  }

  def mkStringNoArgImpl(reader: ArgumentReader): String = {
    val receiver = reader.readObject(0)
    receiver match {
      case it: Iterable[_] => it.mkString
      case _ => toIterator(receiver).mkString
    }
  }

  def mkStringSepImpl(reader: ArgumentReader): String = {
    val receiver = reader.readObject(0)
    val sep = reader.readObject(1).asInstanceOf[String]
    receiver match {
      case it: Iterable[_] => it.mkString(sep)
      case _ => toIterator(receiver).mkString(sep)
    }
  }

  def mkStringPrefixSepSuffixImpl(reader: ArgumentReader): String = {
    val receiver = reader.readObject(0)
    val start = reader.readObject(1).asInstanceOf[String]
    val sep = reader.readObject(2).asInstanceOf[String]
    val end = reader.readObject(3).asInstanceOf[String]
    receiver match {
      case it: Iterable[_] => it.mkString(start, sep, end)
      case _ => toIterator(receiver).mkString(start, sep, end)
    }
  }

  val filterImpl: ArgumentReader => NativeStep =
    FilterFunction.create(FilterStrategy)

  val filterNotImpl: ArgumentReader => NativeStep =
    HigherOrderCommon.create((in, keep) => (in, !keep.asInstanceOf[Boolean]))(FilterStrategy)

  val flatMapImpl: ArgumentReader => NativeStep =
    FlatMapFunction.create(FlatMapStrategy)

  val mapImpl: ArgumentReader => NativeStep =
    MapFunction.create(MapStrategy)

  val takeWhileImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    if (iter.isEmpty) NativeStep.done(makeEmpty())
    else {
      val fn = argumentReader.unsafeReadFunction(1)
      val builder = makeBuilder()

      def go(elem: Any): NativeStep = {
        fn.setArgument(0, elem)
        NativeStep.call(fn, keep => {
          if (keep.asInstanceOf[Boolean]) {
            addElement(builder, elem)
            if (iter.hasNext) go(iter.next())
            else NativeStep.done(makeResult(builder))
          } else {
            NativeStep.done(makeResult(builder))
          }
        })
      }

      go(iter.next())
    }
  }

  val dropWhileImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    if (iter.isEmpty) NativeStep.done(makeEmpty())
    else {
      val fn = argumentReader.unsafeReadFunction(1)
      val builder = makeBuilder()

      def go(elem: Any): NativeStep = {
        fn.setArgument(0, elem)
        NativeStep.call(fn, keep => {
          if (keep.asInstanceOf[Boolean]) {
            if (iter.hasNext) go(iter.next())
            else NativeStep.done(makeResult(builder))
          } else {
            addElement(builder, elem)
            while (iter.hasNext) {
              addElement(builder, iter.next())
            }
            NativeStep.done(makeResult(builder))
          }
        })
      }

      go(iter.next())
    }
  }

  val scanLeftImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val z = argumentReader.read(1)
    val iter = toIterator(input)
    val builder = makeBuilder()
    addElement(builder, z)
    if (iter.isEmpty) NativeStep.done(makeResult(builder))
    else {
      val op = argumentReader.unsafeReadFunction(2)

      def go(acc: Any, elem: Any): NativeStep = {
        op.setArgument(0, acc)
        op.setArgument(1, elem)
        NativeStep.call(op, newAcc => {
          addElement(builder, newAcc)
          if (iter.hasNext) go(newAcc, iter.next())
          else NativeStep.done(makeResult(builder))
        })
      }

      go(z, iter.next())
    }
  }

  val partitionImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    val leftBuilder = makeBuilder()
    val rightBuilder = makeBuilder()
    if (iter.isEmpty) {
      NativeStep.done((makeResult(leftBuilder), makeResult(rightBuilder)))
    } else {
      val fn = argumentReader.unsafeReadFunction(1)

      def go(elem: Any): NativeStep = {
        fn.setArgument(0, elem)
        NativeStep.call(fn, keep => {
          if (keep.asInstanceOf[Boolean]) {
            addElement(leftBuilder, elem)
          } else {
            addElement(rightBuilder, elem)
          }
          if (iter.hasNext) go(iter.next())
          else NativeStep.done((makeResult(leftBuilder), makeResult(rightBuilder)))
        })
      }

      go(iter.next())
    }
  }

  val spanImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    val leftBuilder = makeBuilder()
    val rightBuilder = makeBuilder()
    if (iter.isEmpty) {
      NativeStep.done((makeResult(leftBuilder), makeResult(rightBuilder)))
    } else {
      val fn = argumentReader.unsafeReadFunction(1)

      def go(elem: Any): NativeStep = {
        fn.setArgument(0, elem)
        NativeStep.call(fn, keep => {
          if (keep.asInstanceOf[Boolean]) {
            addElement(leftBuilder, elem)
            if (iter.hasNext) go(iter.next())
            else NativeStep.done((makeResult(leftBuilder), makeResult(rightBuilder)))
          } else {
            addElement(rightBuilder, elem)
            while (iter.hasNext) {
              addElement(rightBuilder, iter.next())
            }
            NativeStep.done((makeResult(leftBuilder), makeResult(rightBuilder)))
          }
        })
      }

      go(iter.next())
    }
  }

  val foldLeftImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val z = argumentReader.read(1)
    val iter = toIterator(input)
    if (iter.isEmpty) NativeStep.done(z)
    else {
      val op = argumentReader.unsafeReadFunction(2)

      def go(acc: Any, elem: Any): NativeStep = {
        op.setArgument(0, acc)
        op.setArgument(1, elem)
        NativeStep.call(op, newAcc => {
          if (iter.hasNext) go(newAcc, iter.next())
          else NativeStep.done(newAcc)
        })
      }

      go(z, iter.next())
    }
  }

  val reduceLeftImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    if (iter.isEmpty) {
      throw new UnsupportedOperationException("empty.reduceLeft")
    }
    val first = iter.next()
    if (iter.isEmpty) NativeStep.done(first)
    else {
      val op = argumentReader.unsafeReadFunction(1)

      def go(acc: Any, elem: Any): NativeStep = {
        op.setArgument(0, acc)
        op.setArgument(1, elem)
        NativeStep.call(op, newAcc => {
          if (iter.hasNext) go(newAcc, iter.next())
          else NativeStep.done(newAcc)
        })
      }

      go(first, iter.next())
    }
  }

  val reduceLeftOptionImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    if (iter.isEmpty) NativeStep.done(None)
    else {
      val first = iter.next()
      if (iter.isEmpty) NativeStep.done(Some(first))
      else {
        val op = argumentReader.unsafeReadFunction(1)

        def go(acc: Any, elem: Any): NativeStep = {
          op.setArgument(0, acc)
          op.setArgument(1, elem)
          NativeStep.call(op, newAcc => {
            if (iter.hasNext) go(newAcc, iter.next())
            else NativeStep.done(Some(newAcc))
          })
        }

        go(first, iter.next())
      }
    }
  }

  val findImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    if (iter.isEmpty) NativeStep.done(None)
    else {
      val fn = argumentReader.unsafeReadFunction(1)

      def go(elem: Any): NativeStep = {
        fn.setArgument(0, elem)
        NativeStep.call(fn, matches => {
          if (matches.asInstanceOf[Boolean]) NativeStep.done(Some(elem))
          else if (iter.hasNext) go(iter.next())
          else NativeStep.done(None)
        })
      }

      go(iter.next())
    }
  }

  val existsImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    if (iter.isEmpty) NativeStep.done(false)
    else {
      val fn = argumentReader.unsafeReadFunction(1)

      def go(elem: Any): NativeStep = {
        fn.setArgument(0, elem)
        NativeStep.call(fn, matches => {
          if (matches.asInstanceOf[Boolean]) NativeStep.done(true)
          else if (iter.hasNext) go(iter.next())
          else NativeStep.done(false)
        })
      }

      go(iter.next())
    }
  }

  val forallImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    if (iter.isEmpty) NativeStep.done(true)
    else {
      val fn = argumentReader.unsafeReadFunction(1)

      def go(elem: Any): NativeStep = {
        fn.setArgument(0, elem)
        NativeStep.call(fn, matches => {
          if (!matches.asInstanceOf[Boolean]) NativeStep.done(false)
          else if (iter.hasNext) go(iter.next())
          else NativeStep.done(true)
        })
      }

      go(iter.next())
    }
  }

  val countImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    if (iter.isEmpty) NativeStep.done(0)
    else {
      val fn = argumentReader.unsafeReadFunction(1)

      def go(count: Int, elem: Any): NativeStep = {
        fn.setArgument(0, elem)
        NativeStep.call(fn, matches => {
          val newCount = if (matches.asInstanceOf[Boolean]) count + 1 else count
          if (iter.hasNext) go(newCount, iter.next())
          else NativeStep.done(newCount)
        })
      }

      go(0, iter.next())
    }
  }

  val foreachImpl: ArgumentReader => NativeStep = argumentReader => {
    val input = argumentReader.readObject(0)
    val iter = toIterator(input)
    if (iter.isEmpty) NativeStep.done(())
    else {
      val fn = argumentReader.unsafeReadFunction(1)

      def go(elem: Any): NativeStep = {
        fn.setArgument(0, elem)
        NativeStep.call(fn, _ => {
          if (iter.hasNext) go(iter.next())
          else NativeStep.done(())
        })
      }

      go(iter.next())
    }
  }

  def toIterableOpsImplementations: IterableOpsRegistration.Implementations =
    IterableOpsRegistration.Implementations(
      takeImpl = Some(takeImpl),
      dropImpl = Some(dropImpl),
      sliceImpl = Some(sliceImpl),
      tailImpl = Some(tailImpl),
      initImpl = Some(initImpl),
      splitAtImpl = Some(splitAtImpl),
      concatImpl = Some(concatImpl),
      zipImpl = Some(zipImpl),
      zipWithIndexImpl = Some(zipWithIndexImpl),
      filterImpl = Some(filterImpl),
      filterNotImpl = Some(filterNotImpl),
      mapImpl = Some(mapImpl),
      flatMapImpl = Some(flatMapImpl),
      scanLeftImpl = Some(scanLeftImpl),
      takeWhileImpl = Some(takeWhileImpl),
      dropWhileImpl = Some(dropWhileImpl),
      partitionImpl = Some(partitionImpl),
      spanImpl = Some(spanImpl)
    )

  def toSeqOpsImplementations: SeqOpsRegistration.Implementations =
    SeqOpsRegistration.Implementations(
      prependedImpl = Some(prependedImpl),
      prependedAllImpl = Some(prependedAllImpl),
      appendedImpl = Some(appendedImpl),
      appendedAllImpl = Some(appendedAllImpl),
      concatImpl = Some(concatImpl),
      padToImpl = Some(padToImpl),
      patchImpl = Some(patchImpl)
    )

  def toIterableSupertypeImplementations: IterableSupertypeRegistration.SupertypeImplementations =
    IterableSupertypeRegistration.SupertypeImplementations(
      isEmptyImpl = isEmptyImpl,
      nonEmptyImpl = nonEmptyImpl,
      sizeImpl = sizeImpl,
      knownSizeImpl = knownSizeImpl,
      hasDefiniteSizeImpl = hasDefiniteSizeImpl,
      headImpl = headImpl,
      headOptionImpl = headOptionImpl,
      lastImpl = lastImpl,
      lastOptionImpl = lastOptionImpl,
      existsImpl = existsImpl,
      forallImpl = forallImpl,
      findImpl = findImpl,
      countImpl = countImpl,
      foldLeftImpl = foldLeftImpl,
      reduceLeftImpl = reduceLeftImpl,
      reduceLeftOptionImpl = reduceLeftOptionImpl,
      foreachImpl = foreachImpl,
      mkStringNoArgImpl = mkStringNoArgImpl,
      mkStringSepImpl = mkStringSepImpl,
      mkStringPrefixSepSuffixImpl = mkStringPrefixSepSuffixImpl
    )

  private abstract class HigherOrderStrategyBase {
    def initialState(input: C): Step[C, HigherOrderState] = {
      val iter = input.iterator
      if (iter.isEmpty) Step.done(input)
      else {
        val elem = iter.next()
        Step.applyFunction(new HigherOrderState(iter, makeBuilder()), elem)
      }
    }

    final protected def handleNext(state: HigherOrderState): Step[C, HigherOrderState] =
      if (state.iterator.hasNext)
        Step.applyFunction(state, state.iterator.next())
      else
        Step.done(makeResult(state.builder))
  }

  private object FilterStrategy extends HigherOrderStrategyBase with FilterFunction.Strategy[C] {
    type State = HigherOrderState

    def nextState(state: HigherOrderState, functionCallResult: (Any, Boolean)): Step[C, HigherOrderState] = {
      val (value, keep) = functionCallResult
      if (keep) addElement(state.builder, value)
      handleNext(state)
    }
  }

  private object FlatMapStrategy extends HigherOrderStrategyBase with FlatMapFunction.Strategy[C, IterableOnce[Any]] {
    type State = HigherOrderState

    def nextState(state: HigherOrderState, functionCallResult: IterableOnce[Any]): Step[C, HigherOrderState] = {
      functionCallResult.iterator.foreach { elem =>
        addElement(state.builder, elem)
      }
      handleNext(state)
    }
  }

  private object MapStrategy extends HigherOrderStrategyBase with MapFunction.Strategy[C] {
    type State = HigherOrderState

    def nextState(state: HigherOrderState, functionCallResult: Any): Step[C, HigherOrderState] = {
      addElement(state.builder, functionCallResult)
      handleNext(state)
    }
  }

  final class HigherOrderState(val iterator: Iterator[Any],
                               val builder: Builder)
}
