package software.kes.scaletta.internal.interpreter

import software.kes.scaletta.api.RuntimeContextId
import software.kes.scaletta.common.BasicType
import software.kes.scaletta.util.NonEmptyVector

case class Program(constantPool: ConstantPool,
                   functions: NonEmptyVector[UserFunction],
                   requiredContexts: Set[RuntimeContextId[Any]]) {
  def mainFunction: UserFunction = functions.head

  def returnType: BasicType = mainFunction.returnType
}
