package software.kes.scaletta.internal.intrinsic

import software.kes.scaletta.api.NativeFunctionId

trait IntrinsicFunctionLookup {
  def getIntrinsicFunction(nativeFunctionId: NativeFunctionId): Option[IntrinsicFunction]
}
