package software.kes.scaletta.internal.library.standard

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard.collection._

object Collections {

  lazy val module: ScalettaModule[Unit] =
    ScalettaModule { setup =>
      val st = setup.standardTypes
      val registry = setup.methodRegistry

      // 1. Supertype Tier 1 methods & Tier 2 Host-Level Dynamic Delegation on IterableT
      Iterables.registerIterableSupertype(
        registry,
        st
      )(
        IterableStrategy.supertypeImplementations,
        IterableStrategy.dynamicOpsImplementations
      )

      // 2. Concrete Unary Collection Registrations (Tier 2 Subtype-Preserving)
      Iterables.registerConcreteCollection(registry, st)(st.ListT, ListStrategy)
      Iterables.registerConcreteCollection(registry, st)(st.VectorT, VectorStrategy)
      Iterables.registerConcreteCollection(registry, st)(st.SetT, SetStrategy)

      // 3. Concrete Map Registration
      MapOpsRegistration.registerMapOps(registry, st)

      // 4. WithFilter Registrations
      WithFilterOps.registerCollectionMethods(registry, st)(st.ListT, WithFilterOps.list)
      WithFilterOps.registerCollectionMethods(registry, st)(st.VectorT, WithFilterOps.vector)
      WithFilterOps.registerCollectionWithFilterMethods(registry, st)(st.ListWithFilterT, WithFilterOps.list)
      WithFilterOps.registerCollectionWithFilterMethods(registry, st)(st.VectorWithFilterT, WithFilterOps.vector)

      // 5. Concrete Vector Companion Registration
      VectorOpsRegistration.registerVectorCompanionOps(registry, st)

      // 6. Concrete List Companion Registration
      ListOpsRegistration.registerListCompanionOps(registry, st)

      // 7. Concrete Set Companion Registration
      SetOpsRegistration.registerSetCompanionOps(registry, st)

      // 8. Concrete Map Companion Registration
      MapOpsRegistration.registerMapCompanionOps(registry, st)
    }

}
