package software.kes.scaletta.internal.library.standard

import software.kes.scaletta.api._
import software.kes.scaletta.internal.runtime.CoreTypes

object LogicalOps {

  case class FunctionLookup(logicalAnd: NativeFunctionId,
                            logicalOr: NativeFunctionId,
                            not: NativeFunctionId)

  lazy val module: ScalettaModule[FunctionLookup] =
    ScalettaModule.withPureHint(value = true) {
      ScalettaModule.methodsOnly { registry =>
        val logicalAnd = registry.addMethod(MethodName(CoreTypes.BooleanT, andName),
          rhsBooleanByName, CoreTypes.BooleanT, FunctionImpl.higherOrder(and))
        val logicalOr = registry.addMethod(MethodName(CoreTypes.BooleanT, orName),
          rhsBooleanByName, CoreTypes.BooleanT, FunctionImpl.higherOrder(or))
        val logicalNot = registry.addMethod(MethodName(CoreTypes.BooleanT, notName),
          Vector.empty, CoreTypes.BooleanT, FunctionImpl.booleanResult(not))

        FunctionLookup(logicalAnd, logicalOr, logicalNot)
      }
    }

  def and(args: ArgumentReader): NativeStep =
    if (args.readBoolean(0)) {
      NativeStep.call(args.unsafeReadThunk(1), returnBoolean)
    } else returnFalse

  def or(args: ArgumentReader): NativeStep =
    if (args.readBoolean(0)) returnTrue
    else {
      NativeStep.call(args.unsafeReadThunk(1), returnBoolean)
    }

  def not(args: ArgumentReader): Boolean =
    !args.readBoolean(0)

  private def returnBoolean(value: Any): NativeStep =
    returnBoolean(value.asInstanceOf[Boolean])

  private def returnBoolean(value: Boolean): NativeStep =
    if (value) returnTrue else returnFalse

  private val returnFalse = NativeStep.done(false)
  private val returnTrue = NativeStep.done(true)

  private val andName = Name("&&")
  private val orName = Name("||")
  private val notName = Name("!")

  private val rhsName = CommonParameterNames.x
  private val rhsBooleanByName = Vector(FormalParameter.boolean(rhsName).byName)
}
