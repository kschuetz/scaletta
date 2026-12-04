package software.kes.scaletta.internal.intrinsic

import software.kes.scaletta.api.NativeFunctionId

object IntrinsicFunctionRegistry {
  def create(): IntrinsicFunctionRegistry =
    new IntrinsicFunctionRegistry(Map.empty)
}

final class IntrinsicFunctionRegistry private(private var intrinsicFunctions: Map[NativeFunctionId, IntrinsicFunction])
  extends IntrinsicFunctionLookup {

  def getIntrinsicFunction(nativeFunctionId: NativeFunctionId): Option[IntrinsicFunction] =
    intrinsicFunctions.get(nativeFunctionId)

  def registerIntrinsicFunction(nativeFunctionId: NativeFunctionId,
                                intrinsicFunction: IntrinsicFunction): Unit =
    intrinsicFunctions += (nativeFunctionId -> intrinsicFunction)
}
