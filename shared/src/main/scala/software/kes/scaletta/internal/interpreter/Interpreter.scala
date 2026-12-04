package software.kes.scaletta.internal.interpreter

import software.kes.scaletta.api._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.builtins.NativeFunctionTable
import software.kes.scaletta.internal.format.{FormatSpecifier, ValueFormatter}
import software.kes.scaletta.internal.interpolators.CustomInterpolatorLookup
import software.kes.scaletta.internal.runtime.{FrameSignature, ParamsSignature, VarAddress, VarSpaceSignature}
import software.kes.scaletta.util.conversions.CollectionToTuple
import software.kes.scaletta.util.stack.{IntStack, ObjectStack}

object Interpreter {
  def create(program: Program,
             functionTable: NativeFunctionTable,
             valueFormatter: ValueFormatter,
             valueFormatterErrorHandler: ValueFormatterErrorHandler,
             interpolatorLookup: CustomInterpolatorLookup): Interpreter = {
    val callStack = IntStack.create()
    val operandStack = OperandStack.create()
    val variableStack = VariableStack.create()
    val varSpace = VarSpaceFromVariableStack.create(variableStack, program.mainFunction.varSpaceSignature)
    val pool = new CapturedFramePool(maxRetained = 64)
    val nativeContStack = ObjectStack.create()
    new Interpreter(program, functionTable, valueFormatter, valueFormatterErrorHandler, interpolatorLookup,
      callStack, operandStack, variableStack, varSpace, 0, 0, pool, nativeContStack)
  }
}

final class Interpreter private(private val program: Program,
                                private val functionTable: NativeFunctionTable,
                                private val valueFormatter: ValueFormatter,
                                private val valueFormatterErrorHandler: ValueFormatterErrorHandler,
                                private val customInterpolatorLookup: CustomInterpolatorLookup,
                                private[interpreter] val callStack: IntStack,
                                private[interpreter] val operandStack: OperandStack,
                                private[interpreter] val variableStack: VariableStack,
                                private[interpreter] val varSpace: VarSpaceFromVariableStack,
                                private var userFunctionIndex: Int,
                                private var instructionPointer: Int,
                                private val capturedFramePool: CapturedFramePool,
                                private[interpreter] val nativeContStack: ObjectStack) {
  private var runtimeContexts: RuntimeContextReader = _
  private var evalResultContainer: EvalResultContainer = _
  private var currentFunction: UserFunction = _
  private var done: Boolean = true
  private val argumentReader = new OperandStackArgumentReader(operandStack, ParamsSignature.empty, closure => {
    val function = program.functions(closure.functionIndex)
    new RuntimeCallback(closure, function.parameterCount, runtimeContexts)
  })

  /**
   * Initializes the interpreter and runs the program to completion.
   */
  def run(runtimeContexts: RuntimeContextReader,
          initializer: Initializer = Initializer.none,
          initialUserFunctionIndex: Int = 0): EvalResult = {
    try {
      initialize(runtimeContexts, initializer, initialUserFunctionIndex)
      try {
        runUntilDone()
      } catch {
        case e: Throwable =>
          unwindAllNativeConts()
          throw e
      }
      getResult
    } finally {
      capturedFramePool.endRun()
    }
  }

  /**
   * Initializes the interpreter for execution.
   * This is only needed if you will be calling [[step]] or [[runUntilDone]] manually.
   * Calling [[run]] will automatically initialize the interpreter.
   */
  def initialize(runtimeContexts: RuntimeContextReader,
                 initializer: Initializer = Initializer.none,
                 initialUserFunctionIndex: Int = 0): Unit = {
    capturedFramePool.endRun()
    val targetFunction = program.functions(initialUserFunctionIndex)
    this.evalResultContainer = EvalResultContainer.create(targetFunction.returnType)
    this.runtimeContexts = runtimeContexts

    reset(initializer, targetFunction)
    this.userFunctionIndex = initialUserFunctionIndex
    this.currentFunction = targetFunction
    this.done = false
  }

  /**
   * Runs the program until completion.
   */
  def runUntilDone(): Unit = {
    while (!done) {
      executeOne()
    }
  }

  /**
   * Executes up to `maxSteps` instructions.
   *
   * @param maxSteps The maximum number of instructions to execute. Must be greater than 0 for any work to be done.
   *                 Defaults to 1.
   * @return true if the program is still running; false if it has completed.
   */
  def step(maxSteps: Int = 1): Boolean = {
    if (done) return false

    var count = 0
    while (count < maxSteps && !done) {
      executeOne()
      count += 1
    }
    !done
  }

  private def executeOne(): Unit = {
    var rawOpcode = 0
    val opcode = if (instructionPointer < currentFunction.instructions.length) {
      rawOpcode = currentFunction.fetch(instructionPointer)
      val op = (rawOpcode >> 24) & 0xFF
      instructionPointer += 1
      op
    } else {
      rawOpcode = Opcodes.Return << 24
      Opcodes.Return
    }

    (opcode: @annotation.switch) match {
      case Opcodes.Nop => ()

      case Opcodes.PushConst =>
        val typeTag = (rawOpcode >> 16) & 0xFF
        val value = (rawOpcode & 0xFFFF).toShort
        (typeTag: @annotation.switch) match {
          case BasicTypes.Long => operandStack.pushLong(value.toLong)
          case BasicTypes.Double => operandStack.pushDouble(value.toDouble)
          case BasicTypes.Float => operandStack.pushFloat(value.toFloat)
          case BasicTypes.Boolean => operandStack.pushBoolean(value != 0)
          case BasicTypes.Int => operandStack.pushInt(value.toInt)
          case BasicTypes.Short => operandStack.pushShort(value)
          case BasicTypes.Byte => operandStack.pushByte(value.toByte)
          case BasicTypes.Char => operandStack.pushChar(value.toChar)
          case _ => operandStack.pushObject(program.constantPool.getObject(value & 0xFFFF))
        }

      case Opcodes.Push =>
        val typeTag = (rawOpcode >> 16) & 0xFF
        val value = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        (typeTag: @annotation.switch) match {
          case BasicTypes.Long => operandStack.pushLong(program.constantPool.getLong(value))
          case BasicTypes.Double => operandStack.pushDouble(program.constantPool.getDouble(value))
          case BasicTypes.Float => operandStack.pushFloat(program.constantPool.getFloat(value))
          case BasicTypes.Boolean => operandStack.pushBoolean(value != 0)
          case BasicTypes.Int => operandStack.pushInt(value)
          case BasicTypes.Short => operandStack.pushShort(value.toShort)
          case BasicTypes.Byte => operandStack.pushByte(value.toByte)
          case BasicTypes.Char => operandStack.pushChar(value.toChar)
          case _ => operandStack.pushObject(program.constantPool.getObject(value))
        }

      case Opcodes.StoreConst =>
        // bits 16-23:  type tag
        // bits 8-15:   var index
        // bits 0-7:
        //   if type is object, long, float, or double: constant pool index
        //   otherwise, value
        // no operands
        val typeTag = (rawOpcode >> 16) & 0xFF
        val varIndex = (rawOpcode >> 8) & 0xFF
        val value = rawOpcode & 0xFF
        storeInVar(typeTag, varIndex, value)

      case Opcodes.Store =>
        // bits 16-23:  type tag
        // bits 0-15:   var index
        // operand 1:
        //   if type is object, long, float, or double: constant pool index
        //   otherwise, value
        val typeTag = (rawOpcode >> 16) & 0xFF
        val varIndex = rawOpcode & 0xFFFF
        val value = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        storeInVar(typeTag, varIndex, value)

      case Opcodes.StoreWide =>
        // bits 16-23:  type tag
        // bits 0-15:   ignored
        // operand 1:   var index
        // operand 2:
        //   if type is object, long, float, or double: constant pool index
        //   otherwise, value
        val typeTag = (rawOpcode >> 16) & 0xFF
        val varIndex = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        val value = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        storeInVar(typeTag, varIndex, value)

      case Opcodes.Pop =>
        operandStack.pop()

      case Opcodes.Dup =>
        operandStack.duplicate()

      case Opcodes.Swap =>
        operandStack.swap()

      case Opcodes.PushFromVar =>
        val varIndex = rawOpcode & 0xFFFF
        varSpace.pushIntoOperandStack(varIndex, operandStack)

      case Opcodes.PushFromVarWide =>
        val varIndex = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        varSpace.pushIntoOperandStack(varIndex, operandStack)

      case Opcodes.PopIntoVar =>
        // bits 16-23:  type tag
        // bits 0-15:   var index
        // no operands
        val typeTag = (rawOpcode >> 16) & 0xFF
        val varIndex = rawOpcode & 0xFFFF
        popIntoVar(typeTag, varIndex)

      case Opcodes.PopIntoVarWide =>
        // bits 16-23:    type tag
        // bits 0-15:     ignored
        // operand 1:     var index
        val typeTag = (rawOpcode >> 16) & 0xFF
        val varIndex = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        popIntoVar(typeTag, varIndex)

      case Opcodes.Branch =>
        val offset = rawOpcode & 0xFFFFFF
        // need to handle sign extension if offset can be negative
        val signedOffset = if ((offset & 0x800000) != 0) offset | 0xFF000000 else offset
        instructionPointer += signedOffset

      case Opcodes.BranchIf =>
        val offset = rawOpcode & 0xFFFFFF
        val signedOffset = if ((offset & 0x800000) != 0) offset | 0xFF000000 else offset
        val cond = operandStack.popCondition()
        if (cond) {
          instructionPointer += signedOffset
        }

      case Opcodes.BranchUnless =>
        val offset = rawOpcode & 0xFFFFFF
        val signedOffset = if ((offset & 0x800000) != 0) offset | 0xFF000000 else offset
        val cond = operandStack.popCondition()
        if (!cond) {
          instructionPointer += signedOffset
        }

      case Opcodes.CallNative =>
        val nativeId = rawOpcode & 0xFFFFFF
        val nativeFunction = functionTable.get(NativeFunctionId(nativeId))
        argumentReader.signature = nativeFunction.params
        nativeFunction.impl match {
          case FunctionImpl.ObjectResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushObject(result)
          case FunctionImpl.BooleanResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushBoolean(result)
          case FunctionImpl.IntResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushInt(result)
          case FunctionImpl.LongResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushLong(result)
          case FunctionImpl.ShortResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushShort(result)
          case FunctionImpl.ByteResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushByte(result)
          case FunctionImpl.CharResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushChar(result)
          case FunctionImpl.DoubleResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushDouble(result)
          case FunctionImpl.FloatResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushFloat(result)
          case FunctionImpl.HigherOrder(body) =>
            val step = body(argumentReader)
            val nativeFunctionId = NativeFunctionId(nativeId)
            operandStack.contract(nativeFunction.params)
            runHigherOrder(step, nativeFunction.returnType.toByte, userFunctionIndex, instructionPointer, nativeFunctionId.toString)
          case FunctionImpl.ObjectResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushObject(result)
          case FunctionImpl.BooleanResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushBoolean(result)
          case FunctionImpl.IntResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushInt(result)
          case FunctionImpl.LongResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushLong(result)
          case FunctionImpl.ShortResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushShort(result)
          case FunctionImpl.ByteResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushByte(result)
          case FunctionImpl.CharResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushChar(result)
          case FunctionImpl.DoubleResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushDouble(result)
          case FunctionImpl.FloatResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(nativeFunction.params)
            operandStack.pushFloat(result)
          case FunctionImpl.HigherOrderWithContext(body) =>
            val step = body(runtimeContexts, argumentReader)
            val nativeFunctionId = NativeFunctionId(nativeId)
            operandStack.contract(nativeFunction.params)
            runHigherOrder(step, nativeFunction.returnType.toByte, userFunctionIndex, instructionPointer, nativeFunctionId.toString)
        }

      case Opcodes.CallLocal =>
        val functionIndex = rawOpcode & 0xFFFFFF
        callStack.push(userFunctionIndex)
        callStack.push(instructionPointer)
        userFunctionIndex = functionIndex
        instructionPointer = 0
        currentFunction = program.functions(userFunctionIndex)
        variableStack.expandFrame(currentFunction.frameSignature)
        varSpace.setSignature(currentFunction.varSpaceSignature)
        transferParameters(currentFunction.frameSignature, currentFunction.parameterCount)

      case Opcodes.TailCallLocal =>
        val functionIndex = rawOpcode & 0xFFFFFF
        instructionPointer = 0

        if (functionIndex != userFunctionIndex) {
          val prevFunction = currentFunction
          userFunctionIndex = functionIndex
          currentFunction = program.functions(userFunctionIndex)

          // Only manipulate the stack if we are changing functions
          variableStack.contractFrame(prevFunction.frameSignature)
          variableStack.expandFrame(currentFunction.frameSignature)
          varSpace.setSignature(currentFunction.varSpaceSignature)
        }
        transferParameters(currentFunction.frameSignature, currentFunction.parameterCount)

      case Opcodes.Return =>
        if (callStack.isEmpty) {
          evalResultContainer.loadFromOperandStack(operandStack)
          done = true
          capturedFramePool.endRun()
        } else {
          val prevFunction = currentFunction
          var nextIP = callStack.pop()
          var nextFuncIdx = callStack.pop()

          while (nextFuncIdx < 0) {
            if (nextFuncIdx == -1) {
              // Return from lazy evaluation: update the LazyCell with the result
              operandStack.swap()
              val cell = operandStack.pop().asInstanceOf[LazyCell]
              cell.update(operandStack)
              nextIP = callStack.pop()
              nextFuncIdx = callStack.pop()
            } else if (nextFuncIdx == -2) {
              // Return from callback into higher-order native: resume the native continuation
              val result = operandStack.pop()
              val (step, tag) = resumeNativeCont(result)
              val originalIP = callStack.pop()
              val originalFuncIdx = callStack.pop()
              if (runHigherOrder(step, tag, originalFuncIdx, originalIP, "resumed native continuation")) {
                return
              }
              nextIP = originalIP
              nextFuncIdx = originalFuncIdx
            } else {
              throw new RuntimeException(s"Unknown negative opcode in call stack: $nextFuncIdx")
            }
          }

          instructionPointer = nextIP
          userFunctionIndex = nextFuncIdx
          currentFunction = program.functions(userFunctionIndex)
          variableStack.contractFrame(prevFunction.frameSignature)
          varSpace.setSignature(currentFunction.varSpaceSignature)
        }

      case Opcodes.LogicalAnd =>
        val offset = rawOpcode & 0xFFFFFF
        val signedOffset = if ((offset & 0x800000) != 0) offset | 0xFF000000 else offset
        if (!operandStack.maybePopCondition(true)) {
          instructionPointer += signedOffset
        }

      case Opcodes.LogicalOr =>
        val offset = rawOpcode & 0xFFFFFF
        val signedOffset = if ((offset & 0x800000) != 0) offset | 0xFF000000 else offset
        if (operandStack.maybePopCondition(false)) {
          instructionPointer += signedOffset
        }

      case Opcodes.Box =>
        operandStack.box()

      case Opcodes.Convert =>
        val typeTag = (rawOpcode >> 16) & 0xFF
        operandStack.convert(typeTag.toByte)

      case Opcodes.StringConcat =>
        val numArgs = rawOpcode & 0xFFFFFF
        val result = if (numArgs > 0) {
          val items = new Array[Any](numArgs)
          var i = numArgs - 1
          while (i >= 0) {
            items(i) = operandStack.pop()
            i -= 1
          }
          val sb = new StringBuilder(numArgs * 16)
          var j = 0
          while (j < numArgs) {
            sb.append(items(j))
            j += 1
          }
          sb.result()
        } else ""
        operandStack.pushObject(result)

      case Opcodes.MakeTuple =>
        val numElements = rawOpcode & 0xFFFFFF
        val items = new Array[Any](numElements)
        var i = numElements - 1
        while (i >= 0) {
          items(i) = operandStack.pop()
          i -= 1
        }
        operandStack.pushObject(CollectionToTuple.arrayToTuple(items).asInstanceOf[AnyRef])

      case Opcodes.LazyInit =>
        val typ = (rawOpcode >> 16) & 0xFF
        val varIndex = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        val cell = LazyCell.create(typ.toByte)
        varSpace.unsafeWriteObject(varIndex, cell)

      case Opcodes.LazyEval =>
        val varIndex = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        val evalFunctionIndex = currentFunction.fetch(instructionPointer)
        instructionPointer += 1

        val cell = varSpace.unsafeReadObject(varIndex).asInstanceOf[LazyCell]
        if (cell.evaluated) {
          cell.pushValue(operandStack)
        } else if (cell.evaluating) {
          throw new RuntimeException("Circular dependency detected during lazy evaluation")
        } else {
          cell.markEvaluating()
          callStack.push(userFunctionIndex)
          callStack.push(instructionPointer)
          callStack.push(-1)
          callStack.push(0)

          operandStack.pushObject(cell)

          userFunctionIndex = evalFunctionIndex
          instructionPointer = 0
          currentFunction = program.functions(userFunctionIndex)
          variableStack.expandFrame(currentFunction.frameSignature)
          varSpace.setSignature(currentFunction.varSpaceSignature)
        }

      case Opcodes.MakeClosure =>
        val functionIndex = rawOpcode & 0xFFFFFF
        val capturePlanIndex = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        val capturedFrame = if (capturePlanIndex == 0) CapturedFrame.empty else {
          val capturePlan = program.constantPool.getObject(capturePlanIndex).asInstanceOf[CapturePlan]
          val cf = capturedFramePool.acquire(capturePlan.signature)
          capturePlan.capture(varSpace, cf)
          cf
        }
        operandStack.pushObject(new RuntimeClosure(functionIndex, capturedFrame))

      case Opcodes.CallClosure =>
        val closure = operandStack.unsafePopObject().asInstanceOf[RuntimeClosure]
        callStack.push(userFunctionIndex)
        callStack.push(instructionPointer)
        userFunctionIndex = closure.functionIndex
        instructionPointer = 0
        currentFunction = program.functions(userFunctionIndex)
        variableStack.expandFrame(currentFunction.frameSignature)
        varSpace.setSignature(currentFunction.varSpaceSignature)
        transferParameters(currentFunction.frameSignature, currentFunction.parameterCount)
        transferCaptures(closure.capturedFrame, currentFunction.varSpaceSignature, currentFunction.parameterCount)

      case Opcodes.TailCallClosure =>
        val closure = operandStack.unsafePopObject().asInstanceOf[RuntimeClosure]
        instructionPointer = 0

        if (closure.functionIndex != userFunctionIndex) {
          val prevFunction = currentFunction
          userFunctionIndex = closure.functionIndex
          currentFunction = program.functions(userFunctionIndex)
          variableStack.contractFrame(prevFunction.frameSignature)
          variableStack.expandFrame(currentFunction.frameSignature)
          varSpace.setSignature(currentFunction.varSpaceSignature)
        }
        transferParameters(currentFunction.frameSignature, currentFunction.parameterCount)
        transferCaptures(closure.capturedFrame, currentFunction.varSpaceSignature, currentFunction.parameterCount)

      case Opcodes.MakeThunk =>
        val functionIndex = rawOpcode & 0xFFFFFF
        val capturePlanIndex = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        val capturedFrame = if (capturePlanIndex == 0) CapturedFrame.empty else {
          val capturePlan = program.constantPool.getObject(capturePlanIndex).asInstanceOf[CapturePlan]
          val cf = capturedFramePool.acquire(capturePlan.signature)
          capturePlan.capture(varSpace, cf)
          cf
        }
        operandStack.pushObject(new RuntimeThunk(functionIndex, capturedFrame))

      case Opcodes.CallThunk =>
        val thunk = operandStack.unsafePopObject().asInstanceOf[RuntimeThunk]
        callStack.push(userFunctionIndex)
        callStack.push(instructionPointer)
        userFunctionIndex = thunk.functionIndex
        instructionPointer = 0
        currentFunction = program.functions(userFunctionIndex)
        variableStack.expandFrame(currentFunction.frameSignature)
        varSpace.setSignature(currentFunction.varSpaceSignature)
        transferCaptures(thunk.capturedFrame, currentFunction.varSpaceSignature, 0)

      case Opcodes.TailCallThunk =>
        val thunk = operandStack.unsafePopObject().asInstanceOf[RuntimeThunk]
        instructionPointer = 0

        if (thunk.functionIndex != userFunctionIndex) {
          val prevFunction = currentFunction
          userFunctionIndex = thunk.functionIndex
          currentFunction = program.functions(userFunctionIndex)
          variableStack.contractFrame(prevFunction.frameSignature)
          variableStack.expandFrame(currentFunction.frameSignature)
          varSpace.setSignature(currentFunction.varSpaceSignature)
        }
        transferCaptures(thunk.capturedFrame, currentFunction.varSpaceSignature, 0)

      case Opcodes.ApplyPredicate =>
        val predicate = operandStack.unsafePopObject().asInstanceOf[Any => Boolean]
        val value = operandStack.pop()
        operandStack.pushBoolean(predicate(value))

      case Opcodes.Not =>
        val cond = operandStack.popCondition()
        operandStack.pushBoolean(!cond)

      case Opcodes.Unapply =>
        val strategy = operandStack.unsafePopObject().asInstanceOf[UnapplyStrategy]
        val argCount = operandStack.unsafePopInt()
        val value = operandStack.pop()
        val result = strategy.tryUnapply(runtimeContexts, argCount, value)
        result match {
          case UnapplyResult.Success(extractedValues) =>
            val it = extractedValues.iterator
            while (it.hasNext) {
              operandStack.push(it.next())
            }
            operandStack.pushBoolean(true)
          case UnapplyResult.Failure =>
            operandStack.pushBoolean(false)
        }

      case Opcodes.Format =>
        val value = operandStack.pop()
        val formatSpecifier = operandStack.unsafePopObject().asInstanceOf[FormatSpecifier]
        val result = valueFormatter.applyFormat(formatSpecifier, value) match {
          case Right(str) => str
          case Left(error) => valueFormatterErrorHandler.handleError(formatSpecifier, value, error)
        }
        operandStack.pushObject(result)

      case Opcodes.CallInterpolator =>
        val interpolatorId = rawOpcode & 0xFFFFFF
        val spliceCount = currentFunction.fetch(instructionPointer)
        instructionPointer += 1
        val customInterpolator = customInterpolatorLookup.getCustomInterpolator(InterpolatorId(interpolatorId))
        val sig = ParamsSignature.forCustomInterpolator(spliceCount)
        argumentReader.signature = sig
        customInterpolator.impl match {
          case FunctionImpl.ObjectResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(sig)
            operandStack.pushObject(result)
          case FunctionImpl.BooleanResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(sig)
            operandStack.pushBoolean(result)
          case FunctionImpl.IntResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(sig)
            operandStack.pushInt(result)
          case FunctionImpl.LongResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(sig)
            operandStack.pushLong(result)
          case FunctionImpl.ShortResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(sig)
            operandStack.pushShort(result)
          case FunctionImpl.ByteResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(sig)
            operandStack.pushByte(result)
          case FunctionImpl.CharResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(sig)
            operandStack.pushChar(result)
          case FunctionImpl.DoubleResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(sig)
            operandStack.pushDouble(result)
          case FunctionImpl.FloatResult(body) =>
            val result = body(argumentReader)
            operandStack.contract(sig)
            operandStack.pushFloat(result)
          case FunctionImpl.HigherOrder(body) =>
            val step = body(argumentReader)
            val id = InterpolatorId(interpolatorId)
            operandStack.contract(sig)
            runHigherOrder(step, BasicTypes.fromType(customInterpolator.returnType), userFunctionIndex, instructionPointer, id.toString)
          case FunctionImpl.ObjectResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(sig)
            operandStack.pushObject(result)
          case FunctionImpl.BooleanResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(sig)
            operandStack.pushBoolean(result)
          case FunctionImpl.IntResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(sig)
            operandStack.pushInt(result)
          case FunctionImpl.LongResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(sig)
            operandStack.pushLong(result)
          case FunctionImpl.ShortResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(sig)
            operandStack.pushShort(result)
          case FunctionImpl.ByteResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(sig)
            operandStack.pushByte(result)
          case FunctionImpl.CharResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(sig)
            operandStack.pushChar(result)
          case FunctionImpl.DoubleResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(sig)
            operandStack.pushDouble(result)
          case FunctionImpl.FloatResultWithContext(body) =>
            val result = body(runtimeContexts, argumentReader)
            operandStack.contract(sig)
            operandStack.pushFloat(result)
          case FunctionImpl.HigherOrderWithContext(body) =>
            val step = body(runtimeContexts, argumentReader)
            val id = InterpolatorId(interpolatorId)
            operandStack.contract(sig)
            runHigherOrder(step, BasicTypes.fromType(customInterpolator.returnType), userFunctionIndex, instructionPointer, id.toString)
        }

      case _ =>
        throw new RuntimeException(s"Unknown opcode: $opcode")
    }
  }

  private[interpreter] def pushNativeCont(k: Any => NativeStep,
                                          resultTypeTag: Byte,
                                          returnFuncIdx: Int,
                                          returnIP: Int): Unit = {
    nativeContStack.push(NativeContFrame.HigherOrderCont(k, resultTypeTag))
    callStack.push(returnFuncIdx)
    callStack.push(returnIP)
    callStack.push(-2)
    callStack.push(0)
  }

  private[interpreter] def hasPendingNativeCont: Boolean = !nativeContStack.isEmpty

  private[interpreter] def resumeNativeCont(result: Any): (NativeStep, Byte) = {
    if (nativeContStack.isEmpty) {
      throw new IllegalStateException("No pending native continuation")
    }
    val cont = nativeContStack.pop().asInstanceOf[NativeContFrame.HigherOrderCont]
    (cont.k(result), cont.resultTypeTag)
  }

  private[interpreter] def clearTopNativeCont(): Unit = {
    if (!nativeContStack.isEmpty) {
      nativeContStack.pop()
      // Also need to pop the 4 entries from the call stack that were pushed by pushNativeCont
      callStack.pop() // 0
      callStack.pop() // -2
      callStack.pop() // returnIP
      callStack.pop() // returnFuncIdx
    }
  }

  private[interpreter] def unwindAllNativeConts(): Unit = {
    while (!nativeContStack.isEmpty) {
      clearTopNativeCont()
    }
  }

  private def dispatchCallTarget(target: RuntimeCallback): Unit = {
    val closure = target.closure
    val functionIndex = closure.functionIndex
    val targetFunction = program.functions(functionIndex)

    if (target.parameterCount != targetFunction.parameterCount) {
      throw new IllegalArgumentException(s"Parameter count mismatch for callback: expected ${targetFunction.parameterCount}, but got ${target.parameterCount}")
    }

    var i = 0
    while (i < target.parameterCount) {
      val value = target.argumentValues(i)
      val typeTag = targetFunction.frameSignature.basicTypeOf(i)
      NativeResultPusher.pushReturn(typeTag, value, operandStack)
      i += 1
    }

    userFunctionIndex = functionIndex
    instructionPointer = 0
    currentFunction = targetFunction
    variableStack.expandFrame(currentFunction.frameSignature)
    varSpace.setSignature(currentFunction.varSpaceSignature)
    transferParameters(currentFunction.frameSignature, currentFunction.parameterCount)
    transferCaptures(closure.capturedFrame, currentFunction.varSpaceSignature, currentFunction.parameterCount)
  }

  private def dispatchThunk(thunk: RuntimeThunk): Unit = {
    val targetFunction = program.functions(thunk.functionIndex)
    userFunctionIndex = thunk.functionIndex
    instructionPointer = 0
    currentFunction = targetFunction
    variableStack.expandFrame(currentFunction.frameSignature)
    varSpace.setSignature(currentFunction.varSpaceSignature)
    transferCaptures(thunk.capturedFrame, currentFunction.varSpaceSignature, 0)
  }

  private[interpreter] def runHigherOrder(initialStep: NativeStep,
                                          resultTypeTag: Byte,
                                          returnFuncIdx: Int,
                                          returnIP: Int,
                                          contextInfo: String): Boolean = {
    var step = initialStep
    var loop = true
    var dispatched = false
    while (loop) {
      step match {
        case NativeStep.Done(value) =>
          try {
            NativeResultPusher.pushReturn(resultTypeTag, value, operandStack)
          } catch {
            case e: IllegalArgumentException =>
              throw new IllegalArgumentException(s"Error in $contextInfo: ${e.getMessage}", e)
          }
          loop = false
        case NativeStep.Call(target, k) =>
          target match {
            case rct: RuntimeCallback =>
              pushNativeCont(k, resultTypeTag, returnFuncIdx, returnIP)
              try {
                dispatchCallTarget(rct)
              } catch {
                case e: Throwable =>
                  clearTopNativeCont()
                  throw e
              }
              dispatched = true
              loop = false
            case thunk: RuntimeThunk =>
              pushNativeCont(k, resultTypeTag, returnFuncIdx, returnIP)
              try {
                dispatchThunk(thunk)
              } catch {
                case e: Throwable =>
                  clearTopNativeCont()
                  throw e
              }
              dispatched = true
              loop = false
            case _ =>
              throw new IllegalArgumentException(s"Unsupported CallTarget type in $contextInfo: ${target.getClass.getName}")
          }
      }
    }
    dispatched
  }

  /**
   * Returns true if the program has finished execution.
   */
  def isDone: Boolean = done

  /**
   * Returns the result of the evaluation. Should only be called when isDone is true.
   */
  def getResult: EvalResult = {
    if (!done) {
      throw new IllegalStateException("Cannot get result: program is still running")
    }
    evalResultContainer
  }

  private def transferParameters(frameSignature: FrameSignature,
                                 parameterCount: Int): Unit = {
    var i = parameterCount - 1
    while (i >= 0) {
      val typeTag = frameSignature.basicTypeOf(i)
      popIntoVar(typeTag, i)
      i -= 1
    }
  }

  private def transferCaptures(capturedFrame: CapturedFrame,
                               varSpaceSignature: VarSpaceSignature,
                               parameterCount: Int): Unit = {
    val paramCounts = new Array[Int](BasicTypes.MaxValue + 1)
    java.util.Arrays.fill(paramCounts, 0)
    var i = 0
    while (i < parameterCount) {
      val encoded = varSpaceSignature.slot(i)
      val typeTag = VarAddress.decodeBasicType(encoded)
      paramCounts(typeTag) += 1
      i += 1
    }

    val sig = capturedFrame.signature

    if (sig.objectCount > 0) {
      var c = 0
      val base = paramCounts(BasicTypes.Object)
      while (c < sig.objectCount) {
        variableStack.objects.unsafeWrite(base + c, capturedFrame.objects(c))
        c += 1
      }
    }
    if (sig.booleanCount > 0) {
      var c = 0
      val base = paramCounts(BasicTypes.Boolean)
      while (c < sig.booleanCount) {
        variableStack.booleans.unsafeWrite(base + c, capturedFrame.booleans(c))
        c += 1
      }
    }
    if (sig.intCount > 0) {
      var c = 0
      val base = paramCounts(BasicTypes.Int)
      while (c < sig.intCount) {
        variableStack.ints.unsafeWrite(base + c, capturedFrame.ints(c))
        c += 1
      }
    }
    if (sig.longCount > 0) {
      var c = 0
      val base = paramCounts(BasicTypes.Long)
      while (c < sig.longCount) {
        variableStack.longs.unsafeWrite(base + c, capturedFrame.longs(c))
        c += 1
      }
    }
    if (sig.shortCount > 0) {
      var c = 0
      val base = paramCounts(BasicTypes.Short)
      while (c < sig.shortCount) {
        variableStack.shorts.unsafeWrite(base + c, capturedFrame.shorts(c))
        c += 1
      }
    }
    if (sig.byteCount > 0) {
      var c = 0
      val base = paramCounts(BasicTypes.Byte)
      while (c < sig.byteCount) {
        variableStack.bytes.unsafeWrite(base + c, capturedFrame.bytes(c))
        c += 1
      }
    }
    if (sig.charCount > 0) {
      var c = 0
      val base = paramCounts(BasicTypes.Char)
      while (c < sig.charCount) {
        variableStack.chars.unsafeWrite(base + c, capturedFrame.chars(c))
        c += 1
      }
    }
    if (sig.doubleCount > 0) {
      var c = 0
      val base = paramCounts(BasicTypes.Double)
      while (c < sig.doubleCount) {
        variableStack.doubles.unsafeWrite(base + c, capturedFrame.doubles(c))
        c += 1
      }
    }
    if (sig.floatCount > 0) {
      var c = 0
      val base = paramCounts(BasicTypes.Float)
      while (c < sig.floatCount) {
        variableStack.floats.unsafeWrite(base + c, capturedFrame.floats(c))
        c += 1
      }
    }
  }

  private def popIntoVar(typeTag: Int, varIndex: Int): Unit =
    (typeTag: @annotation.switch) match {
      case BasicTypes.Long => varSpace.unsafeWriteLong(varIndex, operandStack.popAsLong())
      case BasicTypes.Double => varSpace.unsafeWriteDouble(varIndex, operandStack.popAsDouble())
      case BasicTypes.Float => varSpace.unsafeWriteFloat(varIndex, operandStack.popAsFloat())
      case BasicTypes.Boolean => varSpace.unsafeWriteBoolean(varIndex, operandStack.popAsBoolean())
      case BasicTypes.Int => varSpace.unsafeWriteInt(varIndex, operandStack.popAsInt())
      case BasicTypes.Short => varSpace.unsafeWriteShort(varIndex, operandStack.popAsShort())
      case BasicTypes.Byte => varSpace.unsafeWriteByte(varIndex, operandStack.popAsByte())
      case BasicTypes.Char => varSpace.unsafeWriteChar(varIndex, operandStack.popAsChar())
      case _ => varSpace.unsafeWriteObject(varIndex, operandStack.popAsObject())
    }

  private def storeInVar(typeTag: Int, varIndex: Int, value: Int): Unit =
    (typeTag: @annotation.switch) match {
      case BasicTypes.Long => varSpace.unsafeWriteLong(varIndex, program.constantPool.getLong(value))
      case BasicTypes.Double => varSpace.unsafeWriteDouble(varIndex, program.constantPool.getDouble(value))
      case BasicTypes.Float => varSpace.unsafeWriteFloat(varIndex, program.constantPool.getFloat(value))
      case BasicTypes.Boolean => varSpace.unsafeWriteBoolean(varIndex, value != 0)
      case BasicTypes.Int => varSpace.unsafeWriteInt(varIndex, value)
      case BasicTypes.Short => varSpace.unsafeWriteShort(varIndex, value.toShort)
      case BasicTypes.Byte => varSpace.unsafeWriteByte(varIndex, value.toByte)
      case BasicTypes.Char => varSpace.unsafeWriteChar(varIndex, value.toChar)
      case _ => varSpace.unsafeWriteObject(varIndex, program.constantPool.getObject(value))
    }

  private def reset(initializer: Initializer,
                    targetFunction: UserFunction): Unit = {
    instructionPointer = 0
    callStack.clear()
    operandStack.clear()
    variableStack.clear()
    nativeContStack.clear()
    variableStack.expandFrame(targetFunction.frameSignature)
    varSpace.setSignature(targetFunction.varSpaceSignature)
    initializer(varSpace)
  }

  private[interpreter] def readAllVariables(): Array[Any] =
    varSpace.readAll()
}
