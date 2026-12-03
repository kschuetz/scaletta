package software.kes.scaletta.internal.builtins

import software.kes.scaletta.api.ReceiverType.{Instance, Static}
import software.kes.scaletta.api._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.runtime.{CoreTypes, ParamsSignature}
import software.kes.scaletta.util.SettingsStack

object MethodUniverseBuilder {
  def create(): MethodUniverseBuilder =
    new MethodUniverseBuilder(FunctionSymbolTable.builder(),
      NativeFunctionTable.builder(), SettingsStack.create(MethodRegistry.Settings()))
}

final class MethodUniverseBuilder private(private val functionSymbolTableBuilder: FunctionSymbolTable.Builder,
                                          private val nativeFunctionTableBuilder: NativeFunctionTable.Builder,
                                          private val settingsStack: SettingsStack[MethodRegistry.Settings]) extends MethodRegistry {

  def addMethod(methodName: MethodName,
                parameters: Vector[FormalParameter],
                returnType: ProperType[TypeId],
                impl: FunctionImpl): NativeFunctionId = {
    addMultiParamGroupMethod(methodName, ParameterGroup.single(parameters: _*), returnType, impl)
  }

  def addVariadicMethod(methodName: MethodName,
                        parameters: Vector[FormalParameter],
                        variadic: VariadicParameter,
                        returnType: ProperType[TypeId],
                        impl: FunctionImpl): NativeFunctionId = {
    addMultiParamGroupMethod(methodName, Vector(ParameterGroup.variadic(parameters, variadic)), returnType, impl)
  }

  def addMultiParamGroupMethod(methodName: MethodName,
                               paramGroups: Vector[ParameterGroup],
                               returnType: ProperType[TypeId],
                               impl: FunctionImpl): NativeFunctionId = {
    val currentSettings = settings
    val receiverParam = methodName.receiverType match {
      case Instance(typ) => Some(FormalParameter(Name("this"), typ))
      case _ => None
    }
    val updatedParamGroups = receiverParam match {
      case Some(p) =>
        if (paramGroups.isEmpty) Vector(ParameterGroup(Vector(p)))
        else paramGroups.updated(0, paramGroups(0).copy(params = p +: paramGroups(0).params))
      case None => paramGroups
    }

    val flattenedParams = updatedParamGroups.flatMap { pg =>
      val regularTypes = pg.params.map(p => if (p.callByName) CoreTypes.AnyRefT else p.typ)
      pg.variadic.fold(regularTypes) { _ =>
        regularTypes :+ CoreTypes.AnyRefT
      }
    }
    val nativeFunction = NativeFunction(ParamsSignature.fromSeq(flattenedParams), BasicTypes.fromType(returnType).toInt, impl)

    val definition = nativeFunctionTableBuilder.add(
      nativeFunction,
      id => NativeFunctionDefinition(
        paramGroups = updatedParamGroups,
        returnType = returnType,
        pure = currentSettings.pureHint,
        nativeFunctionId = id,
        requireRuntimeContexts = currentSettings.requireRuntimeContexts
      )
    )

    methodName.receiverType match {
      case Static(path) =>
        functionSymbolTableBuilder.addStatic(QualifiedName.full(path, methodName.name), definition)
      case Instance(typ) =>
        functionSymbolTableBuilder.addInstance(typ, methodName.name, definition)
    }

    definition.nativeFunctionId
  }

  def overloadRegistryFor(methodName: MethodName): OverloadRegistry = new OverloadRegistry {
    def addOverload(parameters: Vector[FormalParameter],
                    returnType: ProperType[TypeId],
                    impl: FunctionImpl): NativeFunctionId =
      addMethod(methodName, parameters, returnType, impl)

    def addMultiParamGroupOverload(paramGroups: Vector[ParameterGroup],
                                   returnType: ProperType[TypeId],
                                   impl: FunctionImpl): NativeFunctionId =
      addMultiParamGroupMethod(methodName, paramGroups, returnType, impl)

    def addVariadicOverload(parameters: Vector[FormalParameter],
                            variadic: VariadicParameter,
                            returnType: ProperType[TypeId],
                            impl: FunctionImpl): NativeFunctionId =
      addVariadicMethod(methodName, parameters, variadic, returnType, impl)
  }

  def settings: MethodRegistry.Settings = settingsStack.current

  def modifySettings(fn: MethodRegistry.Settings => MethodRegistry.Settings): Unit =
    settingsStack.modify(fn)

  def pushSettings(fn: MethodRegistry.Settings => MethodRegistry.Settings): Unit =
    settingsStack.push(fn)

  def popSettings(): Unit =
    settingsStack.pop()

  def build(): MethodUniverse = {
    new MethodUniverse(functionSymbolTableBuilder.result(), nativeFunctionTableBuilder.result())
  }
}


