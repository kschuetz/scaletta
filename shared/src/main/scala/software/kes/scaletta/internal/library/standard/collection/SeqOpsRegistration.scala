package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard._

object SeqOpsRegistration {

  final case class Implementations(
                                    prependedImpl: Option[ArgumentReader => AnyRef] = None,
                                    prependedAllImpl: Option[ArgumentReader => AnyRef] = None,
                                    appendedImpl: Option[ArgumentReader => AnyRef] = None,
                                    appendedAllImpl: Option[ArgumentReader => AnyRef] = None,
                                    concatImpl: Option[ArgumentReader => AnyRef] = None,
                                    padToImpl: Option[ArgumentReader => AnyRef] = None,
                                    patchImpl: Option[ArgumentReader => AnyRef] = None
                                  )

  def registerSeqOps(registry: MethodRegistry,
                     standardTypes: StandardTypes)
                    (constructor: Type.Constructor[TypeId],
                     impls: Implementations): Unit = {
    val typeA = Type.variable(0)
    val typeB = Type.variable(1)
    val tc = TypeApplier.fromNode(constructor)
    val receiverType = ReceiverType.instance(tc.applyAll(typeA))
    val intT = standardTypes.IntT
    val iterableOnceA = TypeApplier.fromNode(standardTypes.IterableOnceT).applyAll(typeA)

    // --- Prepending ---
    impls.prependedImpl.foreach { fn =>
      val formalParams = Vector(FormalParameter(CommonParameterNames.elem, typeB))
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.prepended),
        formalParams,
        tc.applyAll(typeB),
        FunctionImpl.objectResult(fn)
      )
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.`+:`),
        formalParams,
        tc.applyAll(typeB),
        FunctionImpl.objectResult(fn)
      )
    }

    impls.prependedAllImpl.foreach { fn =>
      val formalParams = Vector(FormalParameter(CommonParameterNames.prefix, iterableOnceA))
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.prependedAll),
        formalParams,
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.`++:`),
        formalParams,
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
    }

    // --- Appending ---
    impls.appendedImpl.foreach { fn =>
      val formalParams = Vector(FormalParameter(CommonParameterNames.elem, typeB))
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.appended),
        formalParams,
        tc.applyAll(typeB),
        FunctionImpl.objectResult(fn)
      )
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.`:+`),
        formalParams,
        tc.applyAll(typeB),
        FunctionImpl.objectResult(fn)
      )
    }

    impls.appendedAllImpl.foreach { fn =>
      val formalParams = Vector(FormalParameter(CommonParameterNames.suffix, iterableOnceA))
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.appendedAll),
        formalParams,
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.`:++`),
        formalParams,
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
    }

    // --- Concatenation ---
    impls.concatImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.`++`),
        Vector(FormalParameter(CommonParameterNames.suffix, iterableOnceA)),
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
    }

    // --- Padding & Patching ---
    impls.padToImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.padTo),
        Vector(
          FormalParameter(CommonParameterNames.len, intT),
          FormalParameter(CommonParameterNames.elem, typeB)
        ),
        tc.applyAll(typeB),
        FunctionImpl.objectResult(fn)
      )
    }

    impls.patchImpl.foreach { fn =>
      registry.addMethod(
        MethodName(receiverType, CommonMethodNames.patch),
        Vector(
          FormalParameter(CommonParameterNames.from, intT),
          FormalParameter(CommonParameterNames.other, iterableOnceA),
          FormalParameter(CommonParameterNames.replaced, intT)
        ),
        tc.applyAll(typeA),
        FunctionImpl.objectResult(fn)
      )
    }
  }

}
