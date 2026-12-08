package software.kes.scaletta.internal.library.standard

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard.collection.WithFilterOps

import scala.collection.mutable

object Collections {

  lazy val module: ScalettaModule[Unit] =
    ScalettaModule { setup =>
      val st = setup.standardTypes
      val registry = setup.methodRegistry
      Iterables.registerMethods(registry, st)(st.ListT, list)
      Iterables.registerMethods(registry, st)(st.VectorT, vector)
      WithFilterOps.registerCollectionMethods(registry, st)(st.ListT, WithFilterOps.list)
      WithFilterOps.registerCollectionMethods(registry, st)(st.VectorT, WithFilterOps.vector)
      WithFilterOps.registerCollectionWithFilterMethods(registry, st)(st.ListWithFilterT, WithFilterOps.list)
      WithFilterOps.registerCollectionWithFilterMethods(registry, st)(st.VectorWithFilterT, WithFilterOps.vector)
    }

  object list extends IterableBase {
    type C = List[Any]
    type Builder = mutable.Builder[Any, List[Any]]

    def makeEmpty(): C = Nil

    def makeBuilder(): Builder = List.newBuilder[Any]

    def addElement(builder: Builder, elem: Any): Unit = {
      builder += elem
    }

    def makeResult(builder: Builder): C = builder.result()
  }

  object vector extends IterableBase {
    type C = Vector[Any]
    type Builder = mutable.Builder[Any, Vector[Any]]

    def makeEmpty(): C = Vector.empty[Any]

    def makeBuilder(): Builder = Vector.newBuilder[Any]

    def addElement(builder: Builder, elem: Any): Unit = {
      builder += elem
    }

    def makeResult(builder: Builder): C = builder.result()
  }
}
