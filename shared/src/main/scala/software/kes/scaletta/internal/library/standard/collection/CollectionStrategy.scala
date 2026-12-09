package software.kes.scaletta.internal.library.standard.collection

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
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.tailImpl.get(reader)
      }),
      initImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.initImpl.get(reader)
      }),
      splitAtImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.splitAtImpl.get(reader)
      }),
      concatImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.concatImpl.get(reader)
      }),
      zipImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.zipImpl.get(reader)
      }),
      zipWithIndexImpl = Some(reader => {
        val receiver = reader.readObject(0)
        IterableDynamicDelegation.selectStrategy(receiver).toIterableOpsImplementations.zipWithIndexImpl.get(reader)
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
}
