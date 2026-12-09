package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard._

object MapOpsRegistration {

  def registerMapOps(registry: MethodRegistry,
                     standardTypes: StandardTypes): Unit = {
    val typeK = Type.variable(0)
    val typeV = Type.variable(1)
    val typeW = Type.variable(2)

    val tc = TypeApplier.fromNode(standardTypes.MapT)
    val mapKV = tc.applyAll(typeK, typeV)
    val mapKW = tc.applyAll(typeK, typeW)
    val receiverType = ReceiverType.instance(mapKV)

    val boolT = standardTypes.BooleanT
    val optionTc = TypeApplier.fromNode(standardTypes.OptionT)
    val optionV = optionTc.applyAll(typeV)
    val iterableTc = TypeApplier.fromNode(standardTypes.IterableT)
    val setTc = TypeApplier.fromNode(standardTypes.SetT)

    val keysT = iterableTc.applyAll(typeK)
    val valuesT = iterableTc.applyAll(typeV)
    val keySetT = setTc.applyAll(typeK)

    // get(key: K): Option[V]
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.get),
      Vector(FormalParameter(CommonParameterNames.key, typeK)),
      optionV,
      FunctionImpl.objectResult(MapStrategy.getImpl)
    )

    // apply(key: K): V
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.apply),
      Vector(FormalParameter(CommonParameterNames.key, typeK)),
      typeV,
      FunctionImpl.objectResult(MapStrategy.applyImpl)
    )

    // contains(key: K): Boolean
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.contains),
      Vector(FormalParameter(CommonParameterNames.key, typeK)),
      boolT,
      FunctionImpl.booleanResult(MapStrategy.containsImpl)
    )

    // updated(key: K, value: V): Map[K, V]
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.updated),
      Vector(
        FormalParameter(CommonParameterNames.key, typeK),
        FormalParameter(CommonParameterNames.value, typeV)
      ),
      mapKV,
      FunctionImpl.objectResult(MapStrategy.updatedImpl)
    )

    // removed(key: K): Map[K, V]
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.removed),
      Vector(FormalParameter(CommonParameterNames.key, typeK)),
      mapKV,
      FunctionImpl.objectResult(MapStrategy.removedImpl)
    )

    // keys: Iterable[K]
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.keys),
      Vector.empty,
      keysT,
      FunctionImpl.objectResult(MapStrategy.keysImpl)
    )

    // values: Iterable[V]
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.values),
      Vector.empty,
      valuesT,
      FunctionImpl.objectResult(MapStrategy.valuesImpl)
    )

    // keySet: Set[K]
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.keySet),
      Vector.empty,
      keySetT,
      FunctionImpl.objectResult(MapStrategy.keySetImpl)
    )

    // mapValues[W](f: V => W): Map[K, W]
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.mapValues),
      Vector(FormalParameter(CommonParameterNames.f, Type.function[TypeId](typeV)(typeW))),
      mapKW,
      FunctionImpl.higherOrder(MapStrategy.mapValuesImpl)
    )

    // filterKeys(p: K => Boolean): Map[K, V]
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.filterKeys),
      Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeK)(boolT))),
      mapKV,
      FunctionImpl.higherOrder(MapStrategy.filterKeysImpl)
    )
  }
}
