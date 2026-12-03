package software.kes.scaletta.internal.interpreter

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.api.dsl._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.builtins.MethodUniverseBuilder
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.runtime._
import software.kes.scaletta.testsupport.emptyContextReader

import scala.collection.immutable.ArraySeq

final class ByNameNativeExecutionSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta = Scaletta.create().asInstanceOf[ScalettaFacade]

  final class Fixtures {
    val ns: PackagePath.Absolute = PackagePath.absolute(PackageSegment("test"))
    val builder: MethodUniverseBuilder = MethodUniverseBuilder.create()
  }

  describe("By-name native function execution") {

    describe("1. Basic native by-name execution and thunk forcing") {
      it("should execute a static native function taking a by-name Int parameter constructed via FormalParameter.int.byName") {
        val f = new Fixtures
        val methodName = MethodName(ReceiverType.Static(f.ns), Name("incByName"))
        val id = f.builder.addMethod(
          methodName,
          Vector(FormalParameter.int(Name("x")).byName),
          CoreTypes.IntT,
          FunctionImpl.higherOrder { args =>
            val thunk = args.unsafeReadThunk(0)
            NativeStep.Call(thunk, res => NativeStep.Done(res.asInstanceOf[Int] + 1))
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

        // Thunk returning 42
        val thunkAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        thunkAssembler.pushImmediateInt(42)
        thunkAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.makeThunk(thunkAssembler.index, CapturePlan.empty)
        mainAssembler.callNative(id)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        result.intValue() shouldBe 43
      }

      it("should execute a static native function taking a by-name parameter constructed via DSL ofByNameType") {
        val f = new Fixtures
        val methodName = MethodName(ReceiverType.Static(f.ns), Name("doubleByName"))
        val id = f.builder.addMethod(
          methodName,
          Vector("x" ofByNameType CoreTypes.IntT),
          CoreTypes.IntT,
          FunctionImpl.higherOrder { args =>
            val thunk = args.unsafeReadThunk(0)
            NativeStep.Call(thunk, res => NativeStep.Done(res.asInstanceOf[Int] * 2))
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

        val thunkAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        thunkAssembler.pushImmediateInt(21)
        thunkAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.makeThunk(thunkAssembler.index, CapturePlan.empty)
        mainAssembler.callNative(id)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        result.intValue() shouldBe 42
      }

      it("should execute a static native function taking a by-name parameter constructed via FormalParameter.byName factory") {
        val f = new Fixtures
        val methodName = MethodName(ReceiverType.Static(f.ns), Name("negateByName"))
        val id = f.builder.addMethod(
          methodName,
          Vector(FormalParameter.byName(Name("b"), CoreTypes.BooleanT)),
          CoreTypes.BooleanT,
          FunctionImpl.higherOrder { args =>
            val thunk = args.unsafeReadThunk(0)
            NativeStep.Call(thunk, res => NativeStep.Done(!res.asInstanceOf[Boolean]))
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0))

        val thunkAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0))
        thunkAssembler.pushImmediateBoolean(true)
        thunkAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.makeThunk(thunkAssembler.index, CapturePlan.empty)
        mainAssembler.callNative(id)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        result.booleanValue() shouldBe false
      }
    }

    describe("2. Lazy evaluation and short-circuiting (control flow)") {
      it("should only evaluate thenBranch when cond is true and never force elseBranch") {
        var elseBranchEvaluated = false
        var thenBranchEvaluated = false

        val f = new Fixtures

        val markThen = f.builder.addMethod(
          MethodName(ReceiverType.Static(f.ns), Name("markThen")),
          Vector.empty,
          CoreTypes.IntT,
          FunctionImpl.intResult { _ =>
            thenBranchEvaluated = true
            100
          }
        )

        val markElse = f.builder.addMethod(
          MethodName(ReceiverType.Static(f.ns), Name("markElse")),
          Vector.empty,
          CoreTypes.IntT,
          FunctionImpl.intResult { _ =>
            elseBranchEvaluated = true
            999
          }
        )

        val customIfId = f.builder.addMethod(
          MethodName(ReceiverType.Static(f.ns), Name("customIf")),
          Vector(
            FormalParameter.boolean(Name("cond")),
            FormalParameter.int(Name("thenBranch")).byName,
            FormalParameter.int(Name("elseBranch")).byName
          ),
          CoreTypes.IntT,
          FunctionImpl.higherOrder { args =>
            val cond = args.readBoolean(0)
            val thenThunk = args.unsafeReadThunk(1)
            val elseThunk = args.unsafeReadThunk(2)
            val selected = if (cond) thenThunk else elseThunk
            NativeStep.Call(selected, res => NativeStep.Done(res))
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

        val thenAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        thenAssembler.callNative(markThen)
        thenAssembler.emitReturn()

        val elseAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        elseAssembler.callNative(markElse)
        elseAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.pushImmediateBoolean(true)
        mainAssembler.makeThunk(thenAssembler.index, CapturePlan.empty)
        mainAssembler.makeThunk(elseAssembler.index, CapturePlan.empty)
        mainAssembler.callNative(customIfId)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        result.intValue() shouldBe 100
        thenBranchEvaluated shouldBe true
        elseBranchEvaluated shouldBe false
      }

      it("should only evaluate elseBranch when cond is false and never force thenBranch") {
        var elseBranchEvaluated = false
        var thenBranchEvaluated = false

        val f = new Fixtures

        val markThen = f.builder.addMethod(
          MethodName(ReceiverType.Static(f.ns), Name("markThen")),
          Vector.empty,
          CoreTypes.IntT,
          FunctionImpl.intResult { _ =>
            thenBranchEvaluated = true
            100
          }
        )

        val markElse = f.builder.addMethod(
          MethodName(ReceiverType.Static(f.ns), Name("markElse")),
          Vector.empty,
          CoreTypes.IntT,
          FunctionImpl.intResult { _ =>
            elseBranchEvaluated = true
            200
          }
        )

        val customIfId = f.builder.addMethod(
          MethodName(ReceiverType.Static(f.ns), Name("customIf")),
          Vector(
            FormalParameter.boolean(Name("cond")),
            FormalParameter.int(Name("thenBranch")).byName,
            FormalParameter.int(Name("elseBranch")).byName
          ),
          CoreTypes.IntT,
          FunctionImpl.higherOrder { args =>
            val cond = args.readBoolean(0)
            val thenThunk = args.unsafeReadThunk(1)
            val elseThunk = args.unsafeReadThunk(2)
            val selected = if (cond) thenThunk else elseThunk
            NativeStep.Call(selected, res => NativeStep.Done(res))
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

        val thenAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        thenAssembler.callNative(markThen)
        thenAssembler.emitReturn()

        val elseAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        elseAssembler.callNative(markElse)
        elseAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.pushImmediateBoolean(false)
        mainAssembler.makeThunk(thenAssembler.index, CapturePlan.empty)
        mainAssembler.makeThunk(elseAssembler.index, CapturePlan.empty)
        mainAssembler.callNative(customIfId)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        result.intValue() shouldBe 200
        thenBranchEvaluated shouldBe false
        elseBranchEvaluated shouldBe true
      }
    }

    describe("3. Mixed by-value and by-name parameter alignments") {
      it("should maintain strict stack slot alignment with (a: Int, b: => Int, c: String)") {
        val f = new Fixtures
        val methodName = MethodName(ReceiverType.Static(f.ns), Name("evalMixedIntByNameString"))
        val id = f.builder.addMethod(
          methodName,
          Vector(
            FormalParameter.int(Name("a")),
            FormalParameter.int(Name("b")).byName,
            FormalParameter.string(Name("c"))
          ),
          CoreTypes.StringT,
          FunctionImpl.higherOrder { args =>
            val a = args.readInt(0)
            val bThunk = args.unsafeReadThunk(1)
            val c = args.readObject(2).asInstanceOf[String]
            NativeStep.Call(bThunk, bVal => {
              NativeStep.Done(s"$a:${bVal.asInstanceOf[Int]}:$c")
            })
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0))

        val thunkAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        thunkAssembler.pushImmediateInt(777)
        thunkAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.pushImmediateInt(123)
        mainAssembler.makeThunk(thunkAssembler.index, CapturePlan.empty)
        mainAssembler.pushImmediateObject("scaletta")
        mainAssembler.callNative(id)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        result.value[String]() shouldBe "123:777:scaletta"
      }

      it("should maintain strict stack slot alignment with complex mixed sequence (a: => Int, b: Long, c: => String, d: Boolean)") {
        val f = new Fixtures
        val methodName = MethodName(ReceiverType.Static(f.ns), Name("evalComplexMixed"))
        val id = f.builder.addMethod(
          methodName,
          Vector(
            FormalParameter.int(Name("a")).byName,
            FormalParameter.long(Name("b")),
            FormalParameter.string(Name("c")).byName,
            FormalParameter.boolean(Name("d"))
          ),
          CoreTypes.StringT,
          FunctionImpl.higherOrder { args =>
            val aThunk = args.unsafeReadThunk(0)
            val b = args.readLong(1)
            val cThunk = args.unsafeReadThunk(2)
            val d = args.readBoolean(3)

            NativeStep.Call(aThunk, aVal => {
              NativeStep.Call(cThunk, cVal => {
                NativeStep.Done(s"${aVal.asInstanceOf[Int]}-$b-${cVal.asInstanceOf[String]}-$d")
              })
            })
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0))

        val thunkAAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        thunkAAssembler.pushImmediateInt(10)
        thunkAAssembler.emitReturn()

        val thunkCAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0))
        thunkCAssembler.pushImmediateObject("lazy")
        thunkCAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.makeThunk(thunkAAssembler.index, CapturePlan.empty)
        mainAssembler.pushImmediateLong(9876543210L)
        mainAssembler.makeThunk(thunkCAssembler.index, CapturePlan.empty)
        mainAssembler.pushImmediateBoolean(true)
        mainAssembler.callNative(id)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        result.value[String]() shouldBe "10-9876543210-lazy-true"
      }
    }

    describe("4. Multi-parameter groups with by-name parameters") {
      it("should correctly read flattened operand stack across parameter group boundaries (a: Int)(b: => Int)") {
        val f = new Fixtures
        val methodName = MethodName(ReceiverType.Static(f.ns), Name("multiGroupTwoGroups"))
        val id = f.builder.addMultiParamGroupMethod(
          methodName,
          Vector(
            ParameterGroup(Vector(FormalParameter.int(Name("a")))),
            ParameterGroup(Vector(FormalParameter.int(Name("b")).byName))
          ),
          CoreTypes.IntT,
          FunctionImpl.higherOrder { args =>
            val a = args.readInt(0)
            val bThunk = args.unsafeReadThunk(1)
            NativeStep.Call(bThunk, bVal => NativeStep.Done(a + bVal.asInstanceOf[Int]))
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

        val thunkAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        thunkAssembler.pushImmediateInt(33)
        thunkAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.pushImmediateInt(10)
        mainAssembler.makeThunk(thunkAssembler.index, CapturePlan.empty)
        mainAssembler.callNative(id)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        result.intValue() shouldBe 43
      }

      it("should correctly handle multi-parameter groups with multiple by-name and by-value parameters (a: Int, b: => Int)(c: String, d: => Boolean)") {
        val f = new Fixtures
        val methodName = MethodName(ReceiverType.Static(f.ns), Name("multiGroupFourParams"))
        val id = f.builder.addMultiParamGroupMethod(
          methodName,
          Vector(
            ParameterGroup(Vector(
              FormalParameter.int(Name("a")),
              FormalParameter.int(Name("b")).byName
            )),
            ParameterGroup(Vector(
              FormalParameter.string(Name("c")),
              FormalParameter.boolean(Name("d")).byName
            ))
          ),
          CoreTypes.StringT,
          FunctionImpl.higherOrder { args =>
            val a = args.readInt(0)
            val bThunk = args.unsafeReadThunk(1)
            val c = args.readObject(2).asInstanceOf[String]
            val dThunk = args.unsafeReadThunk(3)

            NativeStep.Call(bThunk, bVal => {
              NativeStep.Call(dThunk, dVal => {
                NativeStep.Done(s"[$a,${bVal.asInstanceOf[Int]},$c,${dVal.asInstanceOf[Boolean]}]")
              })
            })
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0))

        val thunkBAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        thunkBAssembler.pushImmediateInt(5)
        thunkBAssembler.emitReturn()

        val thunkDAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0))
        thunkDAssembler.pushImmediateBoolean(false)
        thunkDAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.pushImmediateInt(1)
        mainAssembler.makeThunk(thunkBAssembler.index, CapturePlan.empty)
        mainAssembler.pushImmediateObject("test")
        mainAssembler.makeThunk(thunkDAssembler.index, CapturePlan.empty)
        mainAssembler.callNative(id)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        result.value[String]() shouldBe "[1,5,test,false]"
      }
    }

    describe("5. ArgumentReader.read and unsafeReadThunk interoperability") {
      it("should allow reading thunks as Object via args.read and typed Thunk via args.unsafeReadThunk") {
        val f = new Fixtures
        val methodName = MethodName(ReceiverType.Static(f.ns), Name("verifyReaderInterop"))
        val id = f.builder.addMethod(
          methodName,
          Vector(FormalParameter.int(Name("thunkParam")).byName),
          CoreTypes.BooleanT,
          FunctionImpl.higherOrder { args =>
            val rawObj: AnyRef = args.read(0).asInstanceOf[AnyRef]
            val typedThunk: Thunk = args.unsafeReadThunk(0)

            val isThunkInstance = rawObj.isInstanceOf[Thunk]
            val isSameRef = rawObj eq typedThunk

            if (isThunkInstance && isSameRef) {
              NativeStep.Call(typedThunk, res => NativeStep.Done(res.asInstanceOf[Int] == 42))
            } else {
              NativeStep.Done(false)
            }
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0))

        val thunkAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        thunkAssembler.pushImmediateInt(42)
        thunkAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.makeThunk(thunkAssembler.index, CapturePlan.empty)
        mainAssembler.callNative(id)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        result.booleanValue() shouldBe true
      }
    }

    describe("6. Advanced execution: repeated evaluation and capture support") {
      it("should allow evaluating a by-name thunk multiple times independently") {
        var sideEffectCounter = 0

        val f = new Fixtures

        val effectNative = f.builder.addMethod(
          MethodName(ReceiverType.Static(f.ns), Name("tick")),
          Vector.empty,
          CoreTypes.IntT,
          FunctionImpl.intResult { _ =>
            sideEffectCounter += 1
            sideEffectCounter
          }
        )

        val evalTwiceNative = f.builder.addMethod(
          MethodName(ReceiverType.Static(f.ns), Name("evalTwice")),
          Vector(FormalParameter.int(Name("x")).byName),
          CoreTypes.IntT,
          FunctionImpl.higherOrder { args =>
            val thunk = args.unsafeReadThunk(0)
            NativeStep.Call(thunk, firstRes => {
              NativeStep.Call(thunk, secondRes => {
                NativeStep.Done(firstRes.asInstanceOf[Int] + secondRes.asInstanceOf[Int])
              })
            })
          }
        )

        val universe = f.builder.build()

        val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))

        val thunkAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
        thunkAssembler.callNative(effectNative)
        thunkAssembler.emitReturn()

        val mainAssembler = builder.mainAssembler()
        mainAssembler.makeThunk(thunkAssembler.index, CapturePlan.empty)
        mainAssembler.callNative(evalTwiceNative)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        // First evaluation: tick -> 1
        // Second evaluation: tick -> 2
        // Sum = 1 + 2 = 3
        result.intValue() shouldBe 3
        sideEffectCounter shouldBe 2
      }

      it("should correctly evaluate by-name thunk with captured variables from enclosing frame") {
        val f = new Fixtures
        val computeNative = f.builder.addMethod(
          MethodName(ReceiverType.Static(f.ns), Name("compute")),
          Vector(FormalParameter.int(Name("thunkVal")).byName),
          CoreTypes.IntT,
          FunctionImpl.higherOrder { args =>
            val thunk = args.unsafeReadThunk(0)
            NativeStep.Call(thunk, res => NativeStep.Done(res.asInstanceOf[Int] * 10))
          }
        )

        val addNative = f.builder.addMethod(
          MethodName(ReceiverType.Static(f.ns), Name("addHelper")),
          Vector(FormalParameter.int(Name("a")), FormalParameter.int(Name("b"))),
          CoreTypes.IntT,
          FunctionImpl.intResult(args => args.readInt(0) + args.readInt(1))
        )

        val universe = f.builder.build()

        val frameSig = FrameSignature.fromBasicTypes(Seq(BasicTypes.Int))
        val varSpaceSig = VarSpaceSignature.of(frameSig)

        val builder = ProgramBuilder.create(UserFunctionSignature(varSpaceSig, BasicTypes.Int, 0))

        val thunkFrameSig = FrameSignature.fromBasicTypes(Seq(BasicTypes.Int))
        val thunkVarSpaceSig = VarSpaceSignature.of(thunkFrameSig)
        val thunkAssembler = builder.addFunction(UserFunctionSignature(thunkVarSpaceSig, BasicTypes.Int, 0))
        thunkAssembler.pushIntFromVar(0)
        thunkAssembler.pushImmediateInt(5)
        thunkAssembler.callNative(addNative)
        thunkAssembler.emitReturn()

        val capSig = CaptureSignature.create(0, 0, 1, 0, 0, 0, 0, 0, 0)
        val capPlan = CapturePlan.create(capSig, ArraySeq(0), ArraySeq(VarAddress.encode(BasicTypes.Int, 0)))

        val mainAssembler = builder.mainAssembler()
        mainAssembler.pushImmediateInt(7)
        mainAssembler.popIntIntoVar(0)
        mainAssembler.makeThunk(thunkAssembler.index, capPlan)
        mainAssembler.callNative(computeNative)
        mainAssembler.emitReturn()

        val program = builder.build()
        val interpreter = interpreterFactory.create(program, universe.dispatchTable, scaletta.universe)
        val result = interpreter.run(emptyContextReader)

        // (7 + 5) * 10 = 120
        result.intValue() shouldBe 120
      }
    }
  }
}
