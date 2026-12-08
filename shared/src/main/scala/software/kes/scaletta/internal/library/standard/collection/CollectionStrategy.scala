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
