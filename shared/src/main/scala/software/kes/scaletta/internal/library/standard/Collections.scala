package software.kes.scaletta.internal.library.standard

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard.collection.{ListStrategy, VectorStrategy, WithFilterOps}

object Collections {

  lazy val module: ScalettaModule[Unit] =
    ScalettaModule { setup =>
      val st = setup.standardTypes
      val registry = setup.methodRegistry
      Iterables.registerMethods(registry, st)(st.ListT, ListStrategy)
      Iterables.registerMethods(registry, st)(st.VectorT, VectorStrategy)
      WithFilterOps.registerCollectionMethods(registry, st)(st.ListT, WithFilterOps.list)
      WithFilterOps.registerCollectionMethods(registry, st)(st.VectorT, WithFilterOps.vector)
      WithFilterOps.registerCollectionWithFilterMethods(registry, st)(st.ListWithFilterT, WithFilterOps.list)
      WithFilterOps.registerCollectionWithFilterMethods(registry, st)(st.VectorWithFilterT, WithFilterOps.vector)
    }

}
