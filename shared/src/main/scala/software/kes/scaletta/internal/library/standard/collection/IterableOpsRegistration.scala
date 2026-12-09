package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard._

object IterableOpsRegistration {

  final case class Implementations(
                                    // Strict Slicing
                                    takeImpl: Option[ArgumentReader => AnyRef] = None,
                                    dropImpl: Option[ArgumentReader => AnyRef] = None,
                                    sliceImpl: Option[ArgumentReader => AnyRef] = None,
                                    tailImpl: Option[ArgumentReader => AnyRef] = None,
                                    initImpl: Option[ArgumentReader => AnyRef] = None,
                                    splitAtImpl: Option[ArgumentReader => AnyRef] = None,
                                    concatImpl: Option[ArgumentReader => AnyRef] = None,
                                    zipImpl: Option[ArgumentReader => AnyRef] = None,
                                    zipWithIndexImpl: Option[ArgumentReader => AnyRef] = None,

                                    // Higher-Order Step State Machines
                                    filterImpl: Option[ArgumentReader => NativeStep] = None,
                                    filterNotImpl: Option[ArgumentReader => NativeStep] = None,
                                    mapImpl: Option[ArgumentReader => NativeStep] = None,
                                    flatMapImpl: Option[ArgumentReader => NativeStep] = None,
                                    scanLeftImpl: Option[ArgumentReader => NativeStep] = None,
                                    takeWhileImpl: Option[ArgumentReader => NativeStep] = None,
                                    dropWhileImpl: Option[ArgumentReader => NativeStep] = None,
                                    partitionImpl: Option[ArgumentReader => NativeStep] = None,
                                    spanImpl: Option[ArgumentReader => NativeStep] = None
                                  )

  def registerSubtypeOps(registry: MethodRegistry,
                         standardTypes: StandardTypes)
                        (constructor: Type.Constructor[TypeId],
                         impls: Implementations): Unit = {
    val typeA = Type.variable(0)
    val typeB = Type.variable(1)

    val tc = TypeApplier.fromNode(constructor)
    val receiverType = ReceiverType.instance(tc.applyAll(typeA))
    val boolT = standardTypes.BooleanT
    val intT = standardTypes.IntT

    // --- Slicing (CC[A]) ---
    impls.takeImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.take),
        Vector(FormalParameter(CommonParameterNames.n, intT)),
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
    }

    impls.dropImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.drop),
        Vector(FormalParameter(CommonParameterNames.n, intT)),
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
    }

    impls.sliceImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.slice),
        Vector(
          FormalParameter(CommonParameterNames.from, intT),
          FormalParameter(CommonParameterNames.until, intT)
        ),
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
    }

    impls.tailImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.tail),
        Vector.empty,
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
    }

    impls.initImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.init),
        Vector.empty,
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
    }

    // --- Dual Partitions (Tuple2[CC[A], CC[A]]) ---
    val pairReturn = Type.tuple(tc.applyAll(typeA), tc.applyAll(typeA))

    impls.splitAtImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.splitAt),
        Vector(FormalParameter(CommonParameterNames.n, intT)),
        pairReturn,
        FunctionImpl.objectResult(fn)
      )
    }

    impls.partitionImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.partition),
        Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeA)(boolT))),
        pairReturn,
        FunctionImpl.higherOrder(fn)
      )
    }

    impls.spanImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.span),
        Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeA)(boolT))),
        pairReturn,
        FunctionImpl.higherOrder(fn)
      )
    }

    // --- Higher-Order Filtering & Transforming ---
    impls.filterImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.filter),
        Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeA)(boolT))),
        tc.applyAll(typeA),
        FunctionImpl.higherOrder(fn)
      )
    }

    impls.filterNotImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.filterNot),
        Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeA)(boolT))),
        tc.applyAll(typeA),
        FunctionImpl.higherOrder(fn)
      )
    }

    impls.takeWhileImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.takeWhile),
        Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeA)(boolT))),
        tc.applyAll(typeA),
        FunctionImpl.higherOrder(fn)
      )
    }

    impls.dropWhileImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.dropWhile),
        Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeA)(boolT))),
        tc.applyAll(typeA),
        FunctionImpl.higherOrder(fn)
      )
    }

    impls.mapImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.map),
        Vector(FormalParameter(CommonParameterNames.f, Type.function[TypeId](typeA)(typeB))),
        tc.applyAll(typeB),
        FunctionImpl.higherOrder(fn)
      )
    }

    impls.flatMapImpl.foreach { fn =>
      val iterableOnceB = TypeApplier.fromNode(standardTypes.IterableOnceT).applyAll(typeB)
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.flatMap),
        Vector(FormalParameter(CommonParameterNames.f, Type.function[TypeId](typeA)(iterableOnceB))),
        tc.applyAll(typeB),
        FunctionImpl.higherOrder(fn)
      )
    }

    impls.scanLeftImpl.foreach { fn =>
      val scanLeftGroups = Vector(
        ParameterGroup(Vector(FormalParameter(CommonParameterNames.z, typeB))),
        ParameterGroup(
          Vector(
            FormalParameter(
              CommonParameterNames.op,
              Type.function[TypeId](typeB, typeA)(typeB)
            )
          )
        )
      )
      registry.addMultiParamGroupMethod(
        MethodName(receiverType, CommonMethodNames.scanLeft),
        scanLeftGroups,
        tc.applyAll(typeB),
        FunctionImpl.higherOrder(fn)
      )
    }

    // --- Combining ---
    impls.concatImpl.foreach { fn =>
      val iterableOnceA = TypeApplier.fromNode(standardTypes.IterableOnceT).applyAll(typeA)
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.concat),
        Vector(FormalParameter(CommonParameterNames.suffix, iterableOnceA)),
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
    }

    impls.zipImpl.foreach { fn =>
      val iterableOnceB = TypeApplier.fromNode(standardTypes.IterableOnceT).applyAll(typeB)
      val pairAB = Type.tuple(typeA, typeB)
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.zip),
        Vector(FormalParameter(CommonParameterNames.that, iterableOnceB)),
        tc.applyAll(pairAB),
        FunctionImpl.objectResult(fn)
      )
    }

    impls.zipWithIndexImpl.foreach { fn =>
      val pairAInt = Type.tuple(typeA, intT)
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.zipWithIndex),
        Vector.empty,
        tc.applyAll(pairAInt),
        FunctionImpl.objectResult(fn)
      )
    }
  }
}
