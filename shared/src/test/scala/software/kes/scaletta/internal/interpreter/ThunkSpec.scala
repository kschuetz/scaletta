package software.kes.scaletta.internal.interpreter

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.builtins.{NativeFunction, NativeFunctionTable}
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.runtime._
import software.kes.scaletta.testsupport.emptyContextReader

import scala.collection.immutable.ArraySeq

class ThunkSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val emptyTable = NativeFunctionTable.builder().result()

  describe("Thunk execution in Interpreter") {
    it("should instantiate and call a 0-capture thunk") {
      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

      val thunkAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      thunkAssembler.pushImmediateInt(43)
      thunkAssembler.emitReturn()

      val mainAssembler = builder.mainAssembler()
      mainAssembler.makeThunk(thunkAssembler.index, CapturePlan.empty)
      mainAssembler.callThunk()
      mainAssembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, emptyTable, scaletta.universe)
      val result = interpreter.run(emptyContextReader)

      result.intValue() shouldBe 43
    }

    it("should correctly capture and access variables in a thunk") {
      val frameSig = FrameSignature.fromBasicTypes(Seq(BasicTypes.Int))
      val varSpaceSig = VarSpaceSignature.of(frameSig)

      val builder = ProgramBuilder.create(UserFunctionSignature(varSpaceSig, BasicTypes.Int, 0))

      val thunkFrameSig = FrameSignature.fromBasicTypes(Seq(BasicTypes.Int))
      val thunkVarSpaceSig = VarSpaceSignature.of(thunkFrameSig)
      val thunkAssembler = builder.addFunction(UserFunctionSignature(thunkVarSpaceSig, BasicTypes.Int, 0))
      thunkAssembler.pushIntFromVar(0)
      thunkAssembler.emitReturn()

      val capSig = CaptureSignature.create(0, 0, 1, 0, 0, 0, 0, 0, 0)
      val capPlan = CapturePlan.create(capSig, ArraySeq(0), ArraySeq(VarAddress.encode(BasicTypes.Int, 0)))

      val mainAssembler = builder.mainAssembler()
      mainAssembler.pushImmediateInt(43)
      mainAssembler.popIntIntoVar(0)
      mainAssembler.makeThunk(thunkAssembler.index, capPlan)
      mainAssembler.callThunk()
      mainAssembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, emptyTable, scaletta.universe)
      val result = interpreter.run(emptyContextReader)

      result.intValue() shouldBe 43
    }

    it("should support tailCallThunk") {
      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

      val targetAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      targetAssembler.pushImmediateInt(47)
      targetAssembler.emitReturn()

      val trampAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      trampAssembler.makeThunk(targetAssembler.index, CapturePlan.empty)
      trampAssembler.tailCallThunk()

      val mainAssembler = builder.mainAssembler()
      mainAssembler.makeThunk(trampAssembler.index, CapturePlan.empty)
      mainAssembler.callThunk()
      mainAssembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, emptyTable, scaletta.universe)
      val result = interpreter.run(emptyContextReader)

      result.intValue() shouldBe 47
    }

    it("should execute thunk passed to higher-order native function via NativeStep.Call") {
      val tableBuilder = NativeFunctionTable.builder()

      val forceNative = tableBuilder.add(NativeFunction(
        ParamsSignature.of(CoreTypes.AnyRefT),
        BasicTypes.Int,
        FunctionImpl.higherOrder { args =>
          val thunk = args.unsafeReadThunk(0)
          NativeStep.Call(thunk, res => NativeStep.Done(res.asInstanceOf[Int] + 2))
        }
      ))
      val table = tableBuilder.result()

      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

      val thunkAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      thunkAssembler.pushImmediateInt(41)
      thunkAssembler.emitReturn()

      val mainAssembler = builder.mainAssembler()
      mainAssembler.makeThunk(thunkAssembler.index, CapturePlan.empty)
      mainAssembler.callNative(forceNative)
      mainAssembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, table, scaletta.universe)
      val result = interpreter.run(emptyContextReader)

      result.intValue() shouldBe 43
    }
  }
}
