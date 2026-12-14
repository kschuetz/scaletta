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
      Iterables.registerConcreteCollection(registry, st)(st.SeqT, IterableDynamicStrategy)

      // 3. Sequence Operations Registrations
      SeqOpsRegistration.registerSeqOps(registry, st)(st.SeqT, SeqStrategy.dynamicOpsImplementations)
      SeqOpsRegistration.registerSeqOps(registry, st)(st.ListT, ListStrategy.toSeqOpsImplementations)
      SeqOpsRegistration.registerSeqOps(registry, st)(st.VectorT, VectorStrategy.toSeqOpsImplementations)

      // 4. List Operations Registration
      ListOpsRegistration.registerListOps(registry, st)

      // 5. Concrete Map Registration
      MapOpsRegistration.registerMapOps(registry, st)

      // 6. WithFilter Registrations
      WithFilterOps.registerCollectionMethods(registry, st)(st.ListT, WithFilterOps.list)
      WithFilterOps.registerCollectionMethods(registry, st)(st.VectorT, WithFilterOps.vector)
      WithFilterOps.registerCollectionWithFilterMethods(registry, st)(st.ListWithFilterT, WithFilterOps.list)
      WithFilterOps.registerCollectionWithFilterMethods(registry, st)(st.VectorWithFilterT, WithFilterOps.vector)

      // 7. Concrete Vector Companion Registration
      VectorOpsRegistration.registerVectorCompanionOps(registry, st)

      // 8. Concrete List Companion Registration
      ListOpsRegistration.registerListCompanionOps(registry, st)

      // 9. Concrete Set Companion Registration
      SetOpsRegistration.registerSetCompanionOps(registry, st)

      // 10. Concrete Map Companion Registration
      MapOpsRegistration.registerMapCompanionOps(registry, st)
    }

}
