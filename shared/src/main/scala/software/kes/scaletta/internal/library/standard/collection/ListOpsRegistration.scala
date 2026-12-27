package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard._

object ListOpsRegistration {

  def registerListCompanionOps(registry: MethodRegistry,
                               standardTypes: StandardTypes): Unit = {
    val typeA = Type.variable(0)
    val listTc = TypeApplier.fromNode(standardTypes.ListT)

    // List: ListCompanionT
    registry.addMethod(
      MethodName(ReceiverType.Static(Packages.scalettaCollection), StandardTypes.names.ListT),
      Vector.empty,
      standardTypes.ListCompanionT,
      FunctionImpl.objectResult(_ => List)
    )

    // Nil: NilT
    registry.addMethod(
      MethodName(ReceiverType.Static(Packages.scalettaCollection), StandardTypes.names.NilT),
      Vector.empty,
      standardTypes.NilT,
      FunctionImpl.objectResult(_ => Nil)
    )

    // apply[A](elements: A*): List[A]
    registry.addVariadicMethod(
      MethodName(ReceiverType.instance(standardTypes.ListCompanionT), CommonMethodNames.apply),
      Vector.empty,
      VariadicParameter(CommonParameterNames.elements, typeA),
      listTc.applyAll(typeA),
      FunctionImpl.objectResult(args => args.readObject(1).asInstanceOf[Vector[_]].toList)
    )

    // empty[A]: List[A]
    registry.addMethod(
      MethodName(ReceiverType.instance(standardTypes.ListCompanionT), CommonMethodNames.empty),
      Vector.empty,
      listTc.applyAll(typeA),
      FunctionImpl.objectResult(_ => Nil)
    )
  }

  def registerListOps(registry: MethodRegistry,
                      standardTypes: StandardTypes): Unit = {
    val typeA = Type.variable(0)
    val typeB = Type.variable(1)
    val listTc = TypeApplier.fromNode(standardTypes.ListT)
    val receiverType = ReceiverType.instance(listTc.applyAll(typeA))
    val nilReceiver = ReceiverType.instance(standardTypes.NilT)

    // ::(elem: B): List[B]
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.`::`),
      Vector(FormalParameter(CommonParameterNames.elem, typeB)),
      listTc.applyAll(typeB),
      FunctionImpl.objectResult(ListStrategy.consImpl)
    )

    // :::(prefix: List[A]): List[A]
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.`:::`),
      Vector(FormalParameter(CommonParameterNames.prefix, listTc.applyAll(typeA))),
      listTc.applyAll(typeA),
      FunctionImpl.objectResult(ListStrategy.concatListImpl)
    )

    // :: on Nil: (elem: B): List[B]
    registry.addMethod(
      MethodName(nilReceiver, CommonMethodNames.`::`),
      Vector(FormalParameter(CommonParameterNames.elem, typeB)),
      listTc.applyAll(typeB),
      FunctionImpl.objectResult(ListStrategy.consImpl)
    )

    // ::: on Nil: (prefix: List[A]): List[A]
    registry.addMethod(
      MethodName(nilReceiver, CommonMethodNames.`:::`),
      Vector(FormalParameter(CommonParameterNames.prefix, listTc.applyAll(typeA))),
      listTc.applyAll(typeA),
      FunctionImpl.objectResult(ListStrategy.concatListImpl)
    )
  }

}
