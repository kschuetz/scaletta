package software.kes.scaletta.internal.library.standard

import software.kes.scaletta.api.FunctionImpl._
import software.kes.scaletta.api._

object Strings {

  lazy val module: ScalettaModule[Unit] =
    ScalettaModule.withPureHint(value = true) {
      ScalettaModule { setup =>
        val st = setup.standardTypes
        val registry = setup.methodRegistry

        registerMethods(registry, st)
      }
    }

  def registerMethods(registry: MethodRegistry,
                      standardTypes: StandardTypes): Unit = {
    val receiverType = ReceiverType.instance(standardTypes.StringT)
    val stringT = standardTypes.StringT
    val intT = standardTypes.IntT
    val charT = standardTypes.CharT
    val booleanT = standardTypes.BooleanT
    val optionTc = TypeApplier.fromNode(standardTypes.OptionT)

    // --- Basic Inspection & Sizing ---
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.length),
      Vector.empty,
      intT,
      intResult(args => args.readObject(0).asInstanceOf[String].length)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.size),
      Vector.empty,
      intT,
      intResult(args => args.readObject(0).asInstanceOf[String].length)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.isEmpty),
      Vector.empty,
      booleanT,
      booleanResult(args => args.readObject(0).asInstanceOf[String].isEmpty)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.nonEmpty),
      Vector.empty,
      booleanT,
      booleanResult(args => args.readObject(0).asInstanceOf[String].nonEmpty)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.apply),
      Vector(FormalParameter.int(CommonParameterNames.index)),
      charT,
      charResult(args => args.readObject(0).asInstanceOf[String].charAt(args.readInt(1)))
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.charAt),
      Vector(FormalParameter.int(CommonParameterNames.index)),
      charT,
      charResult(args => args.readObject(0).asInstanceOf[String].charAt(args.readInt(1)))
    )

    // --- Concatenation (+) ---
    val addOverloads = registry.overloadRegistryFor(MethodName(receiverType, Name("+")))
    addOverloads.addOverload(
      Vector(FormalParameter.string(CommonParameterNames.other)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String] + args.readObject(1).asInstanceOf[String])
    )
    addOverloads.addOverload(
      Vector(FormalParameter.int(CommonParameterNames.other)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String] + args.readInt(1))
    )
    addOverloads.addOverload(
      Vector(FormalParameter(CommonParameterNames.other, standardTypes.LongT)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String] + args.readLong(1))
    )
    addOverloads.addOverload(
      Vector(FormalParameter(CommonParameterNames.other, standardTypes.DoubleT)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String] + args.readDouble(1))
    )
    addOverloads.addOverload(
      Vector(FormalParameter(CommonParameterNames.other, standardTypes.FloatT)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String] + args.readFloat(1))
    )
    addOverloads.addOverload(
      Vector(FormalParameter.boolean(CommonParameterNames.other)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String] + args.readBoolean(1))
    )
    addOverloads.addOverload(
      Vector(FormalParameter.char(CommonParameterNames.other)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String] + args.readChar(1))
    )
    addOverloads.addOverload(
      Vector(FormalParameter(CommonParameterNames.other, standardTypes.ShortT)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String] + args.readShort(1))
    )
    addOverloads.addOverload(
      Vector(FormalParameter(CommonParameterNames.other, standardTypes.ByteT)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String] + args.readByte(1))
    )
    addOverloads.addOverload(
      Vector(FormalParameter.any(CommonParameterNames.other)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String] + String.valueOf(args.read(1)))
    )

    // --- Substrings & Slicing ---
    val substringOverloads = registry.overloadRegistryFor(MethodName(receiverType, CommonMethodNames.substring))
    substringOverloads.addOverload(
      Vector(FormalParameter.int(CommonParameterNames.start)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String].substring(args.readInt(1)))
    )
    substringOverloads.addOverload(
      Vector(
        FormalParameter.int(CommonParameterNames.start),
        FormalParameter.int(CommonParameterNames.end)
      ),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String].substring(args.readInt(1), args.readInt(2)))
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.slice),
      Vector(
        FormalParameter.int(CommonParameterNames.from),
        FormalParameter.int(CommonParameterNames.until)
      ),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String].slice(args.readInt(1), args.readInt(2)))
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.take),
      Vector(FormalParameter.int(CommonParameterNames.n)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String].take(args.readInt(1)))
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.takeRight),
      Vector(FormalParameter.int(CommonParameterNames.n)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String].takeRight(args.readInt(1)))
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.drop),
      Vector(FormalParameter.int(CommonParameterNames.n)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String].drop(args.readInt(1)))
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.dropRight),
      Vector(FormalParameter.int(CommonParameterNames.n)),
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String].dropRight(args.readInt(1)))
    )

    // --- Searching & Predicates ---
    val containsOverloads = registry.overloadRegistryFor(MethodName(receiverType, CommonMethodNames.contains))
    containsOverloads.addOverload(
      Vector(FormalParameter.string(CommonParameterNames.s)),
      booleanT,
      booleanResult(args => args.readObject(0).asInstanceOf[String].contains(args.readObject(1).asInstanceOf[String]))
    )
    containsOverloads.addOverload(
      Vector(FormalParameter.char(CommonParameterNames.elem)),
      booleanT,
      booleanResult(args => args.readObject(0).asInstanceOf[String].contains(args.readChar(1)))
    )

    val startsWithOverloads = registry.overloadRegistryFor(MethodName(receiverType, CommonMethodNames.startsWith))
    startsWithOverloads.addOverload(
      Vector(FormalParameter.string(CommonParameterNames.prefix)),
      booleanT,
      booleanResult(args => args.readObject(0).asInstanceOf[String].startsWith(args.readObject(1).asInstanceOf[String]))
    )
    startsWithOverloads.addOverload(
      Vector(
        FormalParameter.string(CommonParameterNames.prefix),
        FormalParameter.int(CommonParameterNames.toffset)
      ),
      booleanT,
      booleanResult(args => args.readObject(0).asInstanceOf[String].startsWith(args.readObject(1).asInstanceOf[String], args.readInt(2)))
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.endsWith),
      Vector(FormalParameter.string(CommonParameterNames.suffix)),
      booleanT,
      booleanResult(args => args.readObject(0).asInstanceOf[String].endsWith(args.readObject(1).asInstanceOf[String]))
    )

    val indexOfOverloads = registry.overloadRegistryFor(MethodName(receiverType, CommonMethodNames.indexOf))
    indexOfOverloads.addOverload(
      Vector(FormalParameter.string(CommonParameterNames.str)),
      intT,
      intResult(args => args.readObject(0).asInstanceOf[String].indexOf(args.readObject(1).asInstanceOf[String]))
    )
    indexOfOverloads.addOverload(
      Vector(
        FormalParameter.string(CommonParameterNames.str),
        FormalParameter.int(CommonParameterNames.fromIndex)
      ),
      intT,
      intResult(args => args.readObject(0).asInstanceOf[String].indexOf(args.readObject(1).asInstanceOf[String], args.readInt(2)))
    )
    indexOfOverloads.addOverload(
      Vector(FormalParameter.char(CommonParameterNames.ch)),
      intT,
      intResult(args => args.readObject(0).asInstanceOf[String].indexOf(args.readChar(1).toInt))
    )
    indexOfOverloads.addOverload(
      Vector(
        FormalParameter.char(CommonParameterNames.ch),
        FormalParameter.int(CommonParameterNames.fromIndex)
      ),
      intT,
      intResult(args => args.readObject(0).asInstanceOf[String].indexOf(args.readChar(1).toInt, args.readInt(2)))
    )

    val lastIndexOfOverloads = registry.overloadRegistryFor(MethodName(receiverType, CommonMethodNames.lastIndexOf))
    lastIndexOfOverloads.addOverload(
      Vector(FormalParameter.string(CommonParameterNames.str)),
      intT,
      intResult(args => args.readObject(0).asInstanceOf[String].lastIndexOf(args.readObject(1).asInstanceOf[String]))
    )
    lastIndexOfOverloads.addOverload(
      Vector(
        FormalParameter.string(CommonParameterNames.str),
        FormalParameter.int(CommonParameterNames.fromIndex)
      ),
      intT,
      intResult(args => args.readObject(0).asInstanceOf[String].lastIndexOf(args.readObject(1).asInstanceOf[String], args.readInt(2)))
    )
    lastIndexOfOverloads.addOverload(
      Vector(FormalParameter.char(CommonParameterNames.ch)),
      intT,
      intResult(args => args.readObject(0).asInstanceOf[String].lastIndexOf(args.readChar(1).toInt))
    )
    lastIndexOfOverloads.addOverload(
      Vector(
        FormalParameter.char(CommonParameterNames.ch),
        FormalParameter.int(CommonParameterNames.fromIndex)
      ),
      intT,
      intResult(args => args.readObject(0).asInstanceOf[String].lastIndexOf(args.readChar(1).toInt, args.readInt(2)))
    )

    // --- Transformations & Formatting ---
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.toLowerCase),
      Vector.empty,
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String].toLowerCase)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.toUpperCase),
      Vector.empty,
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String].toUpperCase)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.trim),
      Vector.empty,
      stringT,
      objectResult(args => args.readObject(0).asInstanceOf[String].trim)
    )

    // --- Numeric & Boolean Parsing (Option-Safe) ---
    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.toIntOption),
      Vector.empty,
      optionTc.applyAll(intT),
      objectResult(args => args.readObject(0).asInstanceOf[String].toIntOption)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.toLongOption),
      Vector.empty,
      optionTc.applyAll(standardTypes.LongT),
      objectResult(args => args.readObject(0).asInstanceOf[String].toLongOption)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.toDoubleOption),
      Vector.empty,
      optionTc.applyAll(standardTypes.DoubleT),
      objectResult(args => args.readObject(0).asInstanceOf[String].toDoubleOption)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.toFloatOption),
      Vector.empty,
      optionTc.applyAll(standardTypes.FloatT),
      objectResult(args => args.readObject(0).asInstanceOf[String].toFloatOption)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.toBooleanOption),
      Vector.empty,
      optionTc.applyAll(booleanT),
      objectResult(args => args.readObject(0).asInstanceOf[String].toBooleanOption)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.toByteOption),
      Vector.empty,
      optionTc.applyAll(standardTypes.ByteT),
      objectResult(args => args.readObject(0).asInstanceOf[String].toByteOption)
    )

    registry.addMethod(
      MethodName(receiverType, CommonMethodNames.toShortOption),
      Vector.empty,
      optionTc.applyAll(standardTypes.ShortT),
      objectResult(args => args.readObject(0).asInstanceOf[String].toShortOption)
    )
  }

}
