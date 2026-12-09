package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard._

object IterableSupertypeRegistration {

  final case class SupertypeImplementations(
                                             // Predicates & Sizing
                                             isEmptyImpl: ArgumentReader => Boolean,
                                             nonEmptyImpl: ArgumentReader => Boolean,
                                             sizeImpl: ArgumentReader => Int,
                                             knownSizeImpl: ArgumentReader => Int,
                                             hasDefiniteSizeImpl: ArgumentReader => Boolean,

                                             // Retrievals
                                             headImpl: ArgumentReader => AnyRef,
                                             headOptionImpl: ArgumentReader => Option[Any],
                                             lastImpl: ArgumentReader => AnyRef,
                                             lastOptionImpl: ArgumentReader => Option[Any],

                                             // Search & Quantifiers
                                             existsImpl: ArgumentReader => NativeStep,
                                             forallImpl: ArgumentReader => NativeStep,
                                             findImpl: ArgumentReader => NativeStep,
                                             countImpl: ArgumentReader => NativeStep,

                                             // Reductions & Consumers
                                             foldLeftImpl: ArgumentReader => NativeStep,
                                             reduceLeftImpl: ArgumentReader => NativeStep,
                                             reduceLeftOptionImpl: ArgumentReader => NativeStep,
                                             foreachImpl: ArgumentReader => NativeStep,

                                             // Formatting
                                             mkStringNoArgImpl: ArgumentReader => String,
                                             mkStringSepImpl: ArgumentReader => String,
                                             mkStringPrefixSepSuffixImpl: ArgumentReader => String
                                           )

  def registerSupertypeOps(registry: MethodRegistry,
                           standardTypes: StandardTypes)
                          (impls: SupertypeImplementations): Unit = {
    val typeA = Type.variable(0)
    val typeB = Type.variable(1)

    val tc = TypeApplier.fromNode(standardTypes.IterableT)
    val receiverType = ReceiverType.instance(tc.applyAll(typeA))

    val boolT = standardTypes.BooleanT
    val intT = standardTypes.IntT
    val stringT = standardTypes.StringT
    val unitT = standardTypes.UnitT
    val optionTc = TypeApplier.fromNode(standardTypes.OptionT)

    // Properties
    registry.addMethod(MethodName(receiverType, CommonMethodNames.isEmpty), Vector.empty, boolT, FunctionImpl.booleanResult(impls.isEmptyImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.nonEmpty), Vector.empty, boolT, FunctionImpl.booleanResult(impls.nonEmptyImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.size), Vector.empty, intT, FunctionImpl.intResult(impls.sizeImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.knownSize), Vector.empty, intT, FunctionImpl.intResult(impls.knownSizeImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.hasDefiniteSize), Vector.empty, boolT, FunctionImpl.booleanResult(impls.hasDefiniteSizeImpl))

    // Retrievals
    registry.addMethod(MethodName(receiverType, CommonMethodNames.head), Vector.empty, typeA, FunctionImpl.objectResult(impls.headImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.headOption), Vector.empty, optionTc.applyAll(typeA), FunctionImpl.objectResult(impls.headOptionImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.last), Vector.empty, typeA, FunctionImpl.objectResult(impls.lastImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.lastOption), Vector.empty, optionTc.applyAll(typeA), FunctionImpl.objectResult(impls.lastOptionImpl))

    // Search & Quantifiers
    registry.addMethod(MethodName(receiverType, CommonMethodNames.exists), Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeA)(boolT))), boolT, FunctionImpl.higherOrder(impls.existsImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.forall), Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeA)(boolT))), boolT, FunctionImpl.higherOrder(impls.forallImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.find), Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeA)(boolT))), optionTc.applyAll(typeA), FunctionImpl.higherOrder(impls.findImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.count), Vector(FormalParameter(CommonParameterNames.p, Type.function[TypeId](typeA)(boolT))), intT, FunctionImpl.higherOrder(impls.countImpl))

    // Reductions
    val foldLeftGroups = Vector(
      ParameterGroup(Vector(FormalParameter(CommonParameterNames.z, typeB))),
      ParameterGroup(Vector(FormalParameter(CommonParameterNames.op, Type.function[TypeId](typeB, typeA)(typeB))))
    )
    registry.addMultiParamGroupMethod(MethodName(receiverType, CommonMethodNames.foldLeft), foldLeftGroups, typeB, FunctionImpl.higherOrder(impls.foldLeftImpl))

    registry.addMethod(MethodName(receiverType, CommonMethodNames.reduceLeft), Vector(FormalParameter(CommonParameterNames.op, Type.function[TypeId](typeA, typeA)(typeA))), typeA, FunctionImpl.higherOrder(impls.reduceLeftImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.reduceLeftOption), Vector(FormalParameter(CommonParameterNames.op, Type.function[TypeId](typeA, typeA)(typeA))), optionTc.applyAll(typeA), FunctionImpl.higherOrder(impls.reduceLeftOptionImpl))
    registry.addMethod(MethodName(receiverType, CommonMethodNames.foreach), Vector(FormalParameter(CommonParameterNames.f, Type.function[TypeId](typeA)(unitT))), unitT, FunctionImpl.higherOrder(impls.foreachImpl))

    // mkString overloads
    val mkStringOverloads = registry.overloadRegistryFor(MethodName(receiverType, CommonMethodNames.mkString))
    mkStringOverloads.addOverload(Vector.empty, stringT, FunctionImpl.objectResult(impls.mkStringNoArgImpl))
    mkStringOverloads.addOverload(Vector(FormalParameter(CommonParameterNames.sep, stringT)), stringT, FunctionImpl.objectResult(impls.mkStringSepImpl))
    mkStringOverloads.addOverload(
      Vector(
        FormalParameter(CommonParameterNames.start, stringT),
        FormalParameter(CommonParameterNames.sep, stringT),
        FormalParameter(CommonParameterNames.end, stringT)
      ),
      stringT,
      FunctionImpl.objectResult(impls.mkStringPrefixSepSuffixImpl)
    )
  }
}
