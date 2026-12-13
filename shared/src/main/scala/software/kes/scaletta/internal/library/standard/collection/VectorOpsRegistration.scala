package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard._

object VectorOpsRegistration {

  def registerVectorCompanionOps(registry: MethodRegistry,
                                 standardTypes: StandardTypes): Unit = {
    val typeA = Type.variable(0)
    val vectorTc = TypeApplier.fromNode(standardTypes.VectorT)

    // Vector: VectorCompanionT
    registry.addMethod(
      MethodName(ReceiverType.Static(Packages.scalettaCollection), StandardTypes.names.VectorT),
      Vector.empty,
      standardTypes.VectorCompanionT,
      FunctionImpl.objectResult(_ => Vector)
    )

    // apply[A](elements: A*): Vector[A]
    registry.addVariadicMethod(
      MethodName(ReceiverType.instance(standardTypes.VectorCompanionT), CommonMethodNames.apply),
      Vector.empty,
      VariadicParameter(CommonParameterNames.elements, typeA),
      vectorTc.applyAll(typeA),
      FunctionImpl.objectResult(args => args.readObject(1))
    )

    // empty[A]: Vector[A]
    registry.addMethod(
      MethodName(ReceiverType.instance(standardTypes.VectorCompanionT), CommonMethodNames.empty),
      Vector.empty,
      vectorTc.applyAll(typeA),
      FunctionImpl.objectResult(_ => Vector.empty)
    )
  }

}
