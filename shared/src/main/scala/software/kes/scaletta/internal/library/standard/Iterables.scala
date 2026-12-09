package software.kes.scaletta.internal.library.standard

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard.collection.{CollectionStrategy, IterableOpsRegistration, IterableSupertypeRegistration}

object Iterables {

  def registerConcreteCollection(registry: MethodRegistry,
                                 standardTypes: StandardTypes)
                                (constructor: Type.Constructor[TypeId],
                                 strategy: CollectionStrategy): Unit = {
    val impls = strategy.toIterableOpsImplementations
    IterableOpsRegistration.registerSubtypeOps(registry, standardTypes)(constructor, impls)
  }

  def registerIterableSupertype(registry: MethodRegistry,
                                standardTypes: StandardTypes)
                               (supertypeImpls: IterableSupertypeRegistration.SupertypeImplementations,
                                dynamicOpsImpls: IterableOpsRegistration.Implementations): Unit = {
    IterableSupertypeRegistration.registerSupertypeOps(registry, standardTypes)(supertypeImpls)
    IterableOpsRegistration.registerSubtypeOps(registry, standardTypes)(standardTypes.IterableT, dynamicOpsImpls)
  }
}
