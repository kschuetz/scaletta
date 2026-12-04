package software.kes.scaletta.internal

import software.kes.scaletta.internal.builtins.MethodUniverse
import software.kes.scaletta.internal.interpolators.InterpolatorRegistryImpl
import software.kes.scaletta.internal.intrinsic.IntrinsicFunctionLookup
import software.kes.scaletta.internal.types.TypeUniverse

object TestUniverse {
  def create(typeUniverse: TypeUniverse,
             methodUniverse: MethodUniverse,
             intrinsicFunctionLookup: IntrinsicFunctionLookup): Universe =
    Universe.create(typeUniverse, methodUniverse, InterpolatorRegistryImpl.create().build(),
      intrinsicFunctionLookup)
}
