package software.kes.scaletta.internal.interpreter

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.builtins.{NativeFunction, NativeFunctionTable}
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.library.standard.testsupport.StandardLibraryLookup
import software.kes.scaletta.internal.runtime._
import software.kes.scaletta.testsupport.emptyContextReader

import scala.collection.immutable.ArraySeq

final class ThunkComprehensiveSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val stdLib = StandardLibraryLookup.create(scaletta.universe)
  private val nativeFunctions = scaletta.universe.methodUniverse.dispatchTable
  private val emptyTable = NativeFunctionTable.builder().result()

  describe("Thunk edge cases and stress verification") {

    it("should evaluate nested thunks (thunk producing and forcing another thunk)") {
      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

      // Inner thunk: returns 43
      val innerAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      innerAssembler.pushImmediateInt(43)
      innerAssembler.emitReturn()

      // Outer thunk: creates inner thunk and forces it
      val outerAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      outerAssembler.makeThunk(innerAssembler.index, CapturePlan.empty)
      outerAssembler.callThunk()
      outerAssembler.emitReturn()

      val mainAssembler = builder.mainAssembler()
      mainAssembler.makeThunk(outerAssembler.index, CapturePlan.empty)
      mainAssembler.callThunk()
      mainAssembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, emptyTable, scaletta.universe)
      interpreter.run(emptyContextReader).intValue() shouldBe 43
    }

    it("should handle deep tail-call recursion in constant stack space") {
      // Models a tail-recursive counter using thunks across 10,007 iterations
      val iterations = 10007
      val frameSig = FrameSignature.fromBasicTypes(Seq(BasicTypes.Int))
      val varSpaceSig = VarSpaceSignature.of(frameSig)

      val builder = ProgramBuilder.create(UserFunctionSignature(varSpaceSig, BasicTypes.Int, 0))

      val stepAssembler = builder.addFunction(UserFunctionSignature(varSpaceSig, BasicTypes.Int, 0))
      // if (n == 0) return 47 else recurse with (n - 1)
      stepAssembler.pushIntFromVar(0)
      stepAssembler.pushImmediateInt(0)
      stepAssembler.callNative(stdLib.equality.int.eq.int)
      val notZeroLabel = stepAssembler.label()
      stepAssembler.branchUnless(notZeroLabel)
      stepAssembler.pushImmediateInt(47)
      stepAssembler.emitReturn()

      notZeroLabel.bind()
      stepAssembler.pushIntFromVar(0)
      stepAssembler.pushImmediateInt(1)
      stepAssembler.callNative(stdLib.arithmetic.int.subtract.int)
      stepAssembler.popIntIntoVar(0)

      val capSig = CaptureSignature.create(0, 0, 1, 0, 0, 0, 0, 0, 0)
      val capPlan = CapturePlan.create(capSig, ArraySeq(0), ArraySeq(VarAddress.encode(BasicTypes.Int, 0)))
      stepAssembler.makeThunk(stepAssembler.index, capPlan)
      stepAssembler.tailCallThunk()

      val mainAssembler = builder.mainAssembler()
      mainAssembler.pushImmediateInt(iterations)
      mainAssembler.popIntIntoVar(0)
      mainAssembler.makeThunk(stepAssembler.index, capPlan)
      mainAssembler.callThunk()
      mainAssembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(emptyContextReader).intValue() shouldBe 47
    }

    it("should verify short-circuiting: unforced thunk branch does not execute") {
      var unselectedBranchExecuted = false

      val tableBuilder = NativeFunctionTable.builder()
      val flagNative = tableBuilder.add(NativeFunction(
        ParamsSignature.empty,
        BasicTypes.Int,
        FunctionImpl.intResult { _ =>
          unselectedBranchExecuted = true
          13
        }
      ))

      val ifElseNative = tableBuilder.add(NativeFunction(
        ParamsSignature.of(CoreTypes.BooleanT, CoreTypes.AnyRefT, CoreTypes.AnyRefT),
        BasicTypes.Int,
        FunctionImpl.higherOrder { args =>
          val condition = args.readBoolean(0)
          val thenThunk = args.unsafeReadThunk(1)
          val elseThunk = args.unsafeReadThunk(2)
          val selected = if (condition) thenThunk else elseThunk
          NativeStep.Call(selected, res => NativeStep.Done(res))
        }
      ))
      val table = tableBuilder.result()

      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

      // Then thunk: returns 41
      val thenAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      thenAssembler.pushImmediateInt(41)
      thenAssembler.emitReturn()

      // Else thunk: calls flagNative
      val elseAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      elseAssembler.callNative(flagNative)
      elseAssembler.emitReturn()

      val mainAssembler = builder.mainAssembler()
      mainAssembler.pushImmediateBoolean(true)
      mainAssembler.makeThunk(thenAssembler.index, CapturePlan.empty)
      mainAssembler.makeThunk(elseAssembler.index, CapturePlan.empty)
      mainAssembler.callNative(ifElseNative)
      mainAssembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, table, scaletta.universe)
      val result = interpreter.run(emptyContextReader)

      result.intValue() shouldBe 41
      unselectedBranchExecuted shouldBe false
    }

    it("should interoperate in mixed chains of thunks and closures") {
      val tableBuilder = NativeFunctionTable.builder()

      val addNative = tableBuilder.add(NativeFunction(
        ParamsSignature.of(CoreTypes.IntT, CoreTypes.IntT),
        BasicTypes.Int,
        FunctionImpl.intResult(args => args.readInt(0) + args.readInt(1))
      ))

      // Native higher-order: evaluates thunk, then passes result into a 1-arg closure callback
      val chainNative = tableBuilder.add(NativeFunction(
        ParamsSignature.of(CoreTypes.AnyRefT, CoreTypes.AnyRefT),
        BasicTypes.Int,
        FunctionImpl.higherOrder { args =>
          val thunk = args.unsafeReadThunk(0)
          val callback = args.unsafeReadFunction(1)
          NativeStep.Call(thunk, thunkVal => {
            callback.setArgument(0, thunkVal)
            NativeStep.Call(callback, finalVal => NativeStep.Done(finalVal))
          })
        }
      ))
      val table = tableBuilder.result()

      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

      // Thunk: returns 19
      val thunkAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      thunkAssembler.pushImmediateInt(19)
      thunkAssembler.emitReturn()

      // Closure: takes 1 Int param, adds 22, returns 41
      val closureFrameSig = FrameSignature.fromBasicTypes(Seq(BasicTypes.Int))
      val closureAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.of(closureFrameSig), BasicTypes.Int, 1))
      closureAssembler.pushIntFromVar(0)
      closureAssembler.pushImmediateInt(22)
      closureAssembler.callNative(addNative)
      closureAssembler.emitReturn()

      val mainAssembler = builder.mainAssembler()
      mainAssembler.makeThunk(thunkAssembler.index, CapturePlan.empty)
      mainAssembler.makeClosure(closureAssembler.index, CapturePlan.empty)
      mainAssembler.callNative(chainNative)
      mainAssembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, table, scaletta.universe)
      val result = interpreter.run(emptyContextReader)

      result.intValue() shouldBe 41
    }
  }
}
