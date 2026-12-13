package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard._

object SetOpsRegistration {

  def registerSetCompanionOps(registry: MethodRegistry,
                              standardTypes: StandardTypes): Unit = {
    val typeA = Type.variable(0)
    val setTc = TypeApplier.fromNode(standardTypes.SetT)

    // Set: SetCompanionT
    registry.addMethod(
      MethodName(ReceiverType.Static(Packages.scalettaCollection), StandardTypes.names.SetT),
      Vector.empty,
      standardTypes.SetCompanionT,
      FunctionImpl.objectResult(_ => Set)
    )

    // apply[A](elements: A*): Set[A]
    registry.addVariadicMethod(
      MethodName(ReceiverType.instance(standardTypes.SetCompanionT), CommonMethodNames.apply),
      Vector.empty,
      VariadicParameter(CommonParameterNames.elements, typeA),
      setTc.applyAll(typeA),
      FunctionImpl.objectResult(args => args.readObject(1).asInstanceOf[Vector[_]].toSet)
    )

    // empty[A]: Set[A]
    registry.addMethod(
      MethodName(ReceiverType.instance(standardTypes.SetCompanionT), CommonMethodNames.empty),
      Vector.empty,
      setTc.applyAll(typeA),
      FunctionImpl.objectResult(_ => Set.empty)
    )
  }

}
