package software.kes.scaletta.internal.intermediate

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api.Scaletta
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.intermediate.IntermediateExpression.Value._
import software.kes.scaletta.internal.intermediate.IntermediateExpression._
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.library.standard.testsupport.StandardLibraryLookup
import software.kes.scaletta.internal.runtime.{CoreTypes, FrameSignature, UserFunctionSignature, VarSpaceSignature}
import software.kes.scaletta.testsupport.emptyContextReader
import software.kes.scaletta.util.NonEmptyVector

final class IntermediateExpressionCompilerThunkSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val stdLib = StandardLibraryLookup.create(scaletta.universe)
  private val nativeFunctions = scaletta.universe.methodUniverse.dispatchTable
  private val compiler = scaletta.universe.compiler

  describe("IntermediateExpressionCompiler Thunk integration") {

    it("should capture multiple heterogeneous basic types into a Thunk") {
      // Captures an Int, a Long, and a String inside a thunk and aggregates results
      val thunkFrame = FrameSignature.fromSeq(Seq(CoreTypes.IntT, CoreTypes.LongT, CoreTypes.StringT))
      val thunkSig = UserFunctionSignature(VarSpaceSignature.of(thunkFrame), BasicTypes.Int, 0)

      val thunkBody = NativeCall(
        stdLib.arithmetic.int.add.int,
        Vector(Reference(0, 0), int(10))
      )
      val thunkExpr = Thunk(
        thunkSig,
        Vector(Reference(0, 0), Reference(0, 1), Reference(0, 2)),
        thunkBody
      )

      val expr = WithBindings(
        Vector(
          Binding.Val(int(31)),
          Binding.Val(long(100L)),
          Binding.Val(string("scaletta")),
          Binding.Val(thunkExpr)
        ),
        ForceThunk(Reference(0, 3), BasicTypes.Int)
      )

      val mainSig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
        CoreTypes.IntT, CoreTypes.LongT, CoreTypes.StringT, CoreTypes.AnyRefT
      )))
      val program = compiler.compile(UserFunctionSignature(mainSig, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(emptyContextReader).intValue() shouldBe 41
    }

    it("should support thunk creation and forcing within match case branches") {
      val thunkSig = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0)
      val branchThunk = Thunk(thunkSig, Vector.empty, int(53))

      val expr = Match(
        int(1),
        NonEmptyVector(
          Case(
            Pattern.Literal(int(1)),
            None,
            ForceThunk(branchThunk, BasicTypes.Int)
          ),
          Case(
            Pattern.Wildcard,
            None,
            int(0)
          )
        )
      )

      val mainSig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT)))
      val program = compiler.compile(UserFunctionSignature(mainSig, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(emptyContextReader).intValue() shouldBe 53
    }

    it("should pass thunks as arguments to user-defined functions") {
      val thunkSig = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0)
      val thunkExpr = Thunk(thunkSig, Vector.empty, int(29))

      // Callee function: receives 1 AnyRef param (the thunk) and forces it
      val calleeFrame = FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT))
      val calleeSig = UserFunctionSignature(VarSpaceSignature.of(calleeFrame), BasicTypes.Int, 1)
      val calleeLambda = Lambda(calleeSig, Vector.empty, ForceThunk(Reference(0, 0), BasicTypes.Int))

      val expr = WithBindings(
        Vector(
          Binding.Val(calleeLambda),
          Binding.Val(thunkExpr)
        ),
        ClosureCall(Reference(0, 0), Vector(Reference(0, 1)), BasicTypes.Int)
      )

      val mainSig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT, CoreTypes.AnyRefT)))
      val program = compiler.compile(UserFunctionSignature(mainSig, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(emptyContextReader).intValue() shouldBe 29
    }
  }
}
