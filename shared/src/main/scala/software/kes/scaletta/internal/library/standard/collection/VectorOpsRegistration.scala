package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard._

object VectorOpsRegistration {

  def registerVectorCompanionOps(registry: MethodRegistry,
                                 standardTypes: StandardTypes): Unit = {
    val typeA = Type.variable(0)
    val vectorTc = TypeApplier.fromNode(standardTypes.VectorT)
    val staticVector = ReceiverType.Static(Packages.scalettaCollectionVector)

    // apply[A](elements: A*): Vector[A]
    registry.addVariadicMethod(
      MethodName(staticVector, CommonMethodNames.apply),
      Vector.empty,
      VariadicParameter(CommonParameterNames.elements, typeA),
      vectorTc.applyAll(typeA),
      FunctionImpl.objectResult(args => args.readObject(0))
    )
  }

}
