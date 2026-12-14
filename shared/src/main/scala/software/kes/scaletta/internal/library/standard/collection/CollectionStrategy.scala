package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api.ArgumentReader
import software.kes.scaletta.internal.library.standard.IterableBase

import scala.collection.mutable

trait CollectionStrategy {
  type C <: IterableOnce[_]
  type Builder

  def makeEmpty(): C

  def makeBuilder(): Builder

  def addElement(builder: Builder, elem: Any): Unit

  def makeResult(builder: Builder): C

  def toIterator(collection: AnyRef): Iterator[Any]

  def toIterableOpsImplementations: IterableOpsRegistration.Implementations
}

object VectorStrategy extends IterableBase {
  type C = Vector[Any]
  type Builder = mutable.Builder[Any, Vector[Any]]

  def makeEmpty(): Vector[Any] = Vector.empty[Any]

  def makeBuilder(): Builder = Vector.newBuilder[Any]

  def addElement(builder: Builder, elem: Any): Unit = {
    builder += elem
  }

  def makeResult(builder: Builder): Vector[Any] = builder.result()

  override def toIterator(collection: AnyRef): Iterator[Any] =
    collection.asInstanceOf[Vector[Any]].iterator

  override def takeImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].take(reader.readInt(1))

  override def dropImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].drop(reader.readInt(1))

  override def sliceImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].slice(reader.readInt(1), reader.readInt(2))

  override def tailImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].tail

  override def initImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].init

  override def splitAtImpl(reader: ArgumentReader): (AnyRef, AnyRef) =
    reader.readObject(0).asInstanceOf[Vector[Any]].splitAt(reader.readInt(1))

  override def concatImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]] ++ reader.readObject(1).asInstanceOf[IterableOnce[Any]]

  override def prependedImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].prepended(reader.readObject(1))

  override def appendedImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].appended(reader.readObject(1))

  override def prependedAllImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].prependedAll(reader.readObject(1).asInstanceOf[IterableOnce[Any]])

  override def appendedAllImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].appendedAll(reader.readObject(1).asInstanceOf[IterableOnce[Any]])

  override def padToImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].padTo(reader.readInt(1), reader.readObject(2))

  override def patchImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].patch(
      reader.readInt(1),
      reader.readObject(2).asInstanceOf[IterableOnce[Any]],
      reader.readInt(3)
    )

  override def zipImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].zip(reader.readObject(1).asInstanceOf[IterableOnce[Any]])

  override def zipWithIndexImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].zipWithIndex

  override def isEmptyImpl(reader: ArgumentReader): Boolean =
    reader.readObject(0).asInstanceOf[Vector[Any]].isEmpty

  override def nonEmptyImpl(reader: ArgumentReader): Boolean =
    reader.readObject(0).asInstanceOf[Vector[Any]].nonEmpty

  override def sizeImpl(reader: ArgumentReader): Int =
    reader.readObject(0).asInstanceOf[Vector[Any]].size

  override def knownSizeImpl(reader: ArgumentReader): Int =
    reader.readObject(0).asInstanceOf[Vector[Any]].knownSize

  override def hasDefiniteSizeImpl(reader: ArgumentReader): Boolean =
    reader.readObject(0).asInstanceOf[Vector[Any]].hasDefiniteSize

  override def headImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].head.asInstanceOf[AnyRef]

  override def headOptionImpl(reader: ArgumentReader): Option[Any] =
    reader.readObject(0).asInstanceOf[Vector[Any]].headOption

  override def lastImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Vector[Any]].last.asInstanceOf[AnyRef]

  override def lastOptionImpl(reader: ArgumentReader): Option[Any] =
    reader.readObject(0).asInstanceOf[Vector[Any]].lastOption

  override def mkStringNoArgImpl(reader: ArgumentReader): String =
    reader.readObject(0).asInstanceOf[Vector[Any]].mkString

  override def mkStringSepImpl(reader: ArgumentReader): String =
    reader.readObject(0).asInstanceOf[Vector[Any]].mkString(reader.readObject(1).asInstanceOf[String])

  override def mkStringPrefixSepSuffixImpl(reader: ArgumentReader): String =
    reader.readObject(0).asInstanceOf[Vector[Any]].mkString(
      reader.readObject(1).asInstanceOf[String],
      reader.readObject(2).asInstanceOf[String],
      reader.readObject(3).asInstanceOf[String]
    )
}

object ListStrategy extends IterableBase {
  type C = List[Any]
  type Builder = mutable.Builder[Any, List[Any]]

  def makeEmpty(): List[Any] = Nil

  def makeBuilder(): Builder = List.newBuilder[Any]

  def addElement(builder: Builder, elem: Any): Unit = {
    builder += elem
  }

  def makeResult(builder: Builder): List[Any] = builder.result()

  override def toIterator(collection: AnyRef): Iterator[Any] =
    collection.asInstanceOf[List[Any]].iterator

  override def takeImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].take(reader.readInt(1))

  override def dropImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].drop(reader.readInt(1))

  override def sliceImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].slice(reader.readInt(1), reader.readInt(2))

  override def tailImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].tail

  override def initImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].init

  override def splitAtImpl(reader: ArgumentReader): (AnyRef, AnyRef) =
    reader.readObject(0).asInstanceOf[List[Any]].splitAt(reader.readInt(1))

  override def concatImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]] ++ reader.readObject(1).asInstanceOf[IterableOnce[Any]]

  override def prependedImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].prepended(reader.readObject(1))

  override def appendedImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].appended(reader.readObject(1))

  override def prependedAllImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].prependedAll(reader.readObject(1).asInstanceOf[IterableOnce[Any]])

  override def appendedAllImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].appendedAll(reader.readObject(1).asInstanceOf[IterableOnce[Any]])

  override def padToImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].padTo(reader.readInt(1), reader.readObject(2))

  override def patchImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].patch(
      reader.readInt(1),
      reader.readObject(2).asInstanceOf[IterableOnce[Any]],
      reader.readInt(3)
    )

  def consImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].prepended(reader.readObject(1))

  def concatListImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(1).asInstanceOf[List[Any]] ::: reader.readObject(0).asInstanceOf[List[Any]]

  override def zipImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].zip(reader.readObject(1).asInstanceOf[IterableOnce[Any]])

  override def zipWithIndexImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].zipWithIndex

  override def isEmptyImpl(reader: ArgumentReader): Boolean =
    reader.readObject(0).asInstanceOf[List[Any]].isEmpty

  override def nonEmptyImpl(reader: ArgumentReader): Boolean =
    reader.readObject(0).asInstanceOf[List[Any]].nonEmpty

  override def sizeImpl(reader: ArgumentReader): Int =
    reader.readObject(0).asInstanceOf[List[Any]].size

  override def knownSizeImpl(reader: ArgumentReader): Int =
    reader.readObject(0).asInstanceOf[List[Any]].knownSize

  override def hasDefiniteSizeImpl(reader: ArgumentReader): Boolean =
    reader.readObject(0).asInstanceOf[List[Any]].hasDefiniteSize

  override def headImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].head.asInstanceOf[AnyRef]

  override def headOptionImpl(reader: ArgumentReader): Option[Any] =
    reader.readObject(0).asInstanceOf[List[Any]].headOption

  override def lastImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[List[Any]].last.asInstanceOf[AnyRef]

  override def lastOptionImpl(reader: ArgumentReader): Option[Any] =
    reader.readObject(0).asInstanceOf[List[Any]].lastOption

  override def mkStringNoArgImpl(reader: ArgumentReader): String =
    reader.readObject(0).asInstanceOf[List[Any]].mkString

  override def mkStringSepImpl(reader: ArgumentReader): String =
    reader.readObject(0).asInstanceOf[List[Any]].mkString(reader.readObject(1).asInstanceOf[String])

  override def mkStringPrefixSepSuffixImpl(reader: ArgumentReader): String =
    reader.readObject(0).asInstanceOf[List[Any]].mkString(
      reader.readObject(1).asInstanceOf[String],
      reader.readObject(2).asInstanceOf[String],
      reader.readObject(3).asInstanceOf[String]
    )
}

object SetStrategy extends IterableBase {
  type C = Set[Any]
  type Builder = mutable.Builder[Any, Set[Any]]

  def makeEmpty(): Set[Any] = Set.empty[Any]

  def makeBuilder(): Builder = Set.newBuilder[Any]

  def addElement(builder: Builder, elem: Any): Unit = {
    builder += elem
  }

  def makeResult(builder: Builder): Set[Any] = builder.result()

  override def toIterator(collection: AnyRef): Iterator[Any] =
    collection.asInstanceOf[Set[Any]].iterator

  override def takeImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Set[Any]].take(reader.readInt(1))

  override def dropImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Set[Any]].drop(reader.readInt(1))

  override def sliceImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Set[Any]].slice(reader.readInt(1), reader.readInt(2))

  override def tailImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Set[Any]].tail

  override def initImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Set[Any]].init

  override def splitAtImpl(reader: ArgumentReader): (AnyRef, AnyRef) =
    reader.readObject(0).asInstanceOf[Set[Any]].splitAt(reader.readInt(1))

  override def concatImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Set[Any]] ++ reader.readObject(1).asInstanceOf[IterableOnce[Any]]

  override def zipImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Set[Any]].zip(reader.readObject(1).asInstanceOf[IterableOnce[Any]])

  override def zipWithIndexImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Set[Any]].zipWithIndex

  override def isEmptyImpl(reader: ArgumentReader): Boolean =
    reader.readObject(0).asInstanceOf[Set[Any]].isEmpty

  override def nonEmptyImpl(reader: ArgumentReader): Boolean =
    reader.readObject(0).asInstanceOf[Set[Any]].nonEmpty

  override def sizeImpl(reader: ArgumentReader): Int =
    reader.readObject(0).asInstanceOf[Set[Any]].size

  override def knownSizeImpl(reader: ArgumentReader): Int =
    reader.readObject(0).asInstanceOf[Set[Any]].knownSize

  override def hasDefiniteSizeImpl(reader: ArgumentReader): Boolean =
    reader.readObject(0).asInstanceOf[Set[Any]].hasDefiniteSize

  override def headImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Set[Any]].head.asInstanceOf[AnyRef]

  override def headOptionImpl(reader: ArgumentReader): Option[Any] =
    reader.readObject(0).asInstanceOf[Set[Any]].headOption

  override def lastImpl(reader: ArgumentReader): AnyRef =
    reader.readObject(0).asInstanceOf[Set[Any]].last.asInstanceOf[AnyRef]

  override def lastOptionImpl(reader: ArgumentReader): Option[Any] =
    reader.readObject(0).asInstanceOf[Set[Any]].lastOption

  override def mkStringNoArgImpl(reader: ArgumentReader): String =
    reader.readObject(0).asInstanceOf[Set[Any]].mkString

  override def mkStringSepImpl(reader: ArgumentReader): String =
    reader.readObject(0).asInstanceOf[Set[Any]].mkString(reader.readObject(1).asInstanceOf[String])

  override def mkStringPrefixSepSuffixImpl(reader: ArgumentReader): String =
    reader.readObject(0).asInstanceOf[Set[Any]].mkString(
      reader.readObject(1).asInstanceOf[String],
      reader.readObject(2).asInstanceOf[String],
      reader.readObject(3).asInstanceOf[String]
    )
}

object IterableDynamicStrategy extends IterableBase {
  type C = Iterable[Any]
  type Builder = mutable.Builder[Any, Iterable[Any]]

  def makeEmpty(): Iterable[Any] = Vector.empty[Any]

  def makeBuilder(): Builder = Vector.newBuilder[Any].asInstanceOf[Builder]

  def addElement(builder: Builder, elem: Any): Unit = {
    builder += elem
  }

  def makeResult(builder: Builder): Iterable[Any] = builder.result()

  override def toIterator(collection: AnyRef): Iterator[Any] =
    collection.asInstanceOf[Iterable[Any]].iterator
}

object IterableStrategy {
  val supertypeImplementations: IterableSupertypeRegistration.SupertypeImplementations =
    IterableDynamicStrategy.toIterableSupertypeImplementations

  val dynamicOpsImplementations: IterableOpsRegistration.Implementations =
    IterableOpsRegistration.Implementations(
      takeImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val n = reader.readInt(1)
        IterableDynamicDelegation.take(receiver, n)
      }),
      dropImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val n = reader.readInt(1)
        IterableDynamicDelegation.drop(receiver, n)
      }),
      sliceImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val from = reader.readInt(1)
        val until = reader.readInt(2)
        IterableDynamicDelegation.slice(receiver, from, until)
      }),
      tailImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.tail(receiver)
      }),
      initImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.init(receiver)
      }),
      splitAtImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val n = reader.readInt(1)
        IterableDynamicDelegation.splitAt(receiver, n)
      }),
      concatImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val that = reader.readObject(1).asInstanceOf[IterableOnce[Any]]
        IterableDynamicDelegation.concat(receiver, that)
      }),
      zipImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val that = reader.readObject(1).asInstanceOf[IterableOnce[Any]]
        IterableDynamicDelegation.zip(receiver, that)
      }),
      zipWithIndexImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.zipWithIndex(receiver)
      }),
      filterImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.filterImpl.get(reader)
      }),
      filterNotImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.filterNotImpl.get(reader)
      }),
      mapImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.mapImpl.get(reader)
      }),
      flatMapImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.flatMapImpl.get(reader)
      }),
      scanLeftImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.scanLeftImpl.get(reader)
      }),
      takeWhileImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.takeWhileImpl.get(reader)
      }),
      dropWhileImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.dropWhileImpl.get(reader)
      }),
      partitionImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.partitionImpl.get(reader)
      }),
      spanImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.spanImpl.get(reader)
      })
    )
}

object IterableDynamicDelegation {
  def selectStrategy(receiver: AnyRef): CollectionStrategy =
    receiver match {
      case _: Vector[_] => VectorStrategy
      case _: List[_] => ListStrategy
      case _: Set[_] => SetStrategy
      case _: Map[_, _] => MapStrategy
      case _ => VectorStrategy
    }

  def take(receiver: AnyRef, n: Int): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.take(n)
      case lst: List[_] => lst.take(n)
      case set: Set[_] => set.take(n)
      case it: Iterable[_] => it.take(n)
    }

  def drop(receiver: AnyRef, n: Int): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.drop(n)
      case lst: List[_] => lst.drop(n)
      case set: Set[_] => set.drop(n)
      case it: Iterable[_] => it.drop(n)
    }

  def slice(receiver: AnyRef, from: Int, until: Int): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.slice(from, until)
      case lst: List[_] => lst.slice(from, until)
      case set: Set[_] => set.slice(from, until)
      case it: Iterable[_] => it.slice(from, until)
    }

  def tail(receiver: AnyRef): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.tail
      case lst: List[_] => lst.tail
      case set: Set[_] => set.tail
      case it: Iterable[_] => it.tail
    }

  def init(receiver: AnyRef): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.init
      case lst: List[_] => lst.init
      case set: Set[_] => set.init
      case it: Iterable[_] => it.init
    }

  def splitAt(receiver: AnyRef, n: Int): (AnyRef, AnyRef) =
    receiver match {
      case vec: Vector[_] => vec.splitAt(n)
      case lst: List[_] => lst.splitAt(n)
      case set: Set[_] => set.splitAt(n)
      case it: Iterable[_] => it.splitAt(n)
    }

  def concat(receiver: AnyRef, suffix: IterableOnce[Any]): AnyRef =
    receiver match {
      case vec: Vector[_] => vec ++ suffix
      case lst: List[_] => lst ++ suffix
      case set: Set[_] => set ++ suffix
      case it: Iterable[_] => it ++ suffix
    }

  def zip(receiver: AnyRef, that: IterableOnce[Any]): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.zip(that)
      case lst: List[_] => lst.zip(that)
      case set: Set[_] => set.zip(that)
      case it: Iterable[_] => it.zip(that)
    }

  def zipWithIndex(receiver: AnyRef): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.zipWithIndex
      case lst: List[_] => lst.zipWithIndex
      case set: Set[_] => set.zipWithIndex
      case it: Iterable[_] => it.zipWithIndex
    }
}

object SeqStrategy {
  val dynamicOpsImplementations: SeqOpsRegistration.Implementations =
    SeqOpsRegistration.Implementations(
      prependedImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val elem = reader.readObject(1)
        SeqDynamicDelegation.prepended(receiver, elem)
      }),
      prependedAllImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val prefix = reader.readObject(1).asInstanceOf[IterableOnce[Any]]
        SeqDynamicDelegation.prependedAll(receiver, prefix)
      }),
      appendedImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val elem = reader.readObject(1)
        SeqDynamicDelegation.appended(receiver, elem)
      }),
      appendedAllImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val suffix = reader.readObject(1).asInstanceOf[IterableOnce[Any]]
        SeqDynamicDelegation.appendedAll(receiver, suffix)
      }),
      concatImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val that = reader.readObject(1).asInstanceOf[IterableOnce[Any]]
        IterableDynamicDelegation.concat(receiver, that)
      }),
      padToImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val len = reader.readInt(1)
        val elem = reader.readObject(2)
        SeqDynamicDelegation.padTo(receiver, len, elem)
      }),
      patchImpl = Some(reader => {
        val receiver = reader.readObject(0)
        val from = reader.readInt(1)
        val other = reader.readObject(2).asInstanceOf[IterableOnce[Any]]
        val replaced = reader.readInt(3)
        SeqDynamicDelegation.patch(receiver, from, other, replaced)
      })
    )
}

object SeqDynamicDelegation {
  def selectStrategy(receiver: AnyRef): CollectionStrategy =
    receiver match {
      case _: Vector[_] => VectorStrategy
      case _: List[_] => ListStrategy
      case _ => VectorStrategy
    }

  def prepended(receiver: AnyRef, elem: Any): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.prepended(elem)
      case lst: List[_] => lst.prepended(elem)
      case seq: Seq[_] => seq.prepended(elem)
    }

  def appended(receiver: AnyRef, elem: Any): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.appended(elem)
      case lst: List[_] => lst.appended(elem)
      case seq: Seq[_] => seq.appended(elem)
    }

  def prependedAll(receiver: AnyRef, prefix: IterableOnce[Any]): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.prependedAll(prefix)
      case lst: List[_] => lst.prependedAll(prefix)
      case seq: Seq[_] => seq.prependedAll(prefix)
    }

  def appendedAll(receiver: AnyRef, suffix: IterableOnce[Any]): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.appendedAll(suffix)
      case lst: List[_] => lst.appendedAll(suffix)
      case seq: Seq[_] => seq.appendedAll(suffix)
    }

  def padTo(receiver: AnyRef, len: Int, elem: Any): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.padTo(len, elem)
      case lst: List[_] => lst.padTo(len, elem)
      case seq: Seq[_] => seq.padTo(len, elem)
    }

  def patch(receiver: AnyRef, from: Int, other: IterableOnce[Any], replaced: Int): AnyRef =
    receiver match {
      case vec: Vector[_] => vec.patch(from, other, replaced)
      case lst: List[_] => lst.patch(from, other, replaced)
      case seq: Seq[_] => seq.patch(from, other, replaced)
    }
}
