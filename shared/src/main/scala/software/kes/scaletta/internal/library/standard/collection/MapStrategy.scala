package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api._

import scala.collection.mutable

object MapStrategy extends CollectionStrategy {
  type C = Map[Any, Any]
  type Builder = mutable.Builder[(Any, Any), Map[Any, Any]]

  def makeEmpty(): Map[Any, Any] =
    Map.empty

  def makeBuilder(): mutable.Builder[(Any, Any), Map[Any, Any]] =
    Map.newBuilder[Any, Any]

  def addElement(builder: mutable.Builder[(Any, Any), Map[Any, Any]], elem: Any): Unit =
    builder += elem.asInstanceOf[(Any, Any)]

  def makeResult(builder: mutable.Builder[(Any, Any), Map[Any, Any]]): Map[Any, Any] =
    builder.result()

  def toIterator(collection: AnyRef): Iterator[Any] =
    collection.asInstanceOf[Map[Any, Any]].iterator

  def toIterableOpsImplementations: IterableOpsRegistration.Implementations =
    IterableOpsRegistration.Implementations()

  // --- Strict Key/Value Operations ---

  def getImpl(argumentReader: ArgumentReader): Option[Any] = {
    val map = argumentReader.readObject(0).asInstanceOf[Map[Any, Any]]
    val key = argumentReader.readObject(1)
    map.get(key)
  }

  def applyImpl(argumentReader: ArgumentReader): AnyRef = {
    val map = argumentReader.readObject(0).asInstanceOf[Map[Any, Any]]
    val key = argumentReader.readObject(1)
    map(key).asInstanceOf[AnyRef]
  }

  def containsImpl(argumentReader: ArgumentReader): Boolean = {
    val map = argumentReader.readObject(0).asInstanceOf[Map[Any, Any]]
    val key = argumentReader.readObject(1)
    map.contains(key)
  }

  def updatedImpl(argumentReader: ArgumentReader): AnyRef = {
    val map = argumentReader.readObject(0).asInstanceOf[Map[Any, Any]]
    val key = argumentReader.readObject(1)
    val value = argumentReader.readObject(2)
    map.updated(key, value)
  }

  def removedImpl(argumentReader: ArgumentReader): AnyRef = {
    val map = argumentReader.readObject(0).asInstanceOf[Map[Any, Any]]
    val key = argumentReader.readObject(1)
    map - key
  }

  def keysImpl(argumentReader: ArgumentReader): AnyRef = {
    val map = argumentReader.readObject(0).asInstanceOf[Map[Any, Any]]
    map.keys
  }

  def valuesImpl(argumentReader: ArgumentReader): AnyRef = {
    val map = argumentReader.readObject(0).asInstanceOf[Map[Any, Any]]
    map.values
  }

  def keySetImpl(argumentReader: ArgumentReader): AnyRef = {
    val map = argumentReader.readObject(0).asInstanceOf[Map[Any, Any]]
    map.keySet
  }

  // --- Higher-Order Operations ---

  def mapValuesImpl(argumentReader: ArgumentReader): NativeStep = {
    val map = argumentReader.readObject(0).asInstanceOf[Map[Any, Any]]
    val fn = argumentReader.unsafeReadFunction(1)
    val iter = map.iterator
    val builder = Map.newBuilder[Any, Any]

    def go(): NativeStep = {
      if (iter.hasNext) {
        val (k, v) = iter.next()
        fn.setArgument(0, v)
        NativeStep.call(fn, mappedValue => {
          builder += (k -> mappedValue)
          go()
        })
      } else {
        NativeStep.done(builder.result())
      }
    }

    go()
  }

  def filterKeysImpl(argumentReader: ArgumentReader): NativeStep = {
    val map = argumentReader.readObject(0).asInstanceOf[Map[Any, Any]]
    val predicate = argumentReader.unsafeReadFunction(1)
    val iter = map.iterator
    val builder = Map.newBuilder[Any, Any]

    def go(): NativeStep = {
      if (iter.hasNext) {
        val pair@(k, _) = iter.next()
        predicate.setArgument(0, k)
        NativeStep.call(predicate, keep => {
          if (keep.asInstanceOf[Boolean]) {
            builder += pair
          }
          go()
        })
      } else {
        NativeStep.done(builder.result())
      }
    }

    go()
  }
}
