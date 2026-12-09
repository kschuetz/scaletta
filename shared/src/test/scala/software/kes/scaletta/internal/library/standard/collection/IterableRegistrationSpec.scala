package software.kes.scaletta.internal.library.standard.collection

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard.{CommonMethodNames, CommonParameterNames}
import software.kes.scaletta.testsupport.MockSetup

final class IterableRegistrationSpec extends AnyFunSpec with Matchers {

  describe("IterableOpsRegistration") {
    it("should register all subtype operations with correct signatures") {
      val setup = MockSetup.create()
      val st = setup.standardTypes

      var registeredMethods = Vector.empty[(MethodName, Vector[FormalParameter], ProperType[TypeId])]
      var registeredMultiParamMethods = Vector.empty[(MethodName, Vector[ParameterGroup], ProperType[TypeId])]

      val trackingRegistry = new MethodRegistry {
        def addMethod(methodName: MethodName,
                      parameters: Vector[FormalParameter],
                      returnType: ProperType[TypeId],
                      impl: FunctionImpl): NativeFunctionId = {
          registeredMethods :+= (methodName, parameters, returnType)
          NativeFunctionId(41)
        }

        def addMultiParamGroupMethod(methodName: MethodName,
                                     paramGroups: Vector[ParameterGroup],
                                     returnType: ProperType[TypeId],
                                     impl: FunctionImpl): NativeFunctionId = {
          registeredMultiParamMethods :+= (methodName, paramGroups, returnType)
          NativeFunctionId(43)
        }

        def addVariadicMethod(methodName: MethodName,
                              parameters: Vector[FormalParameter],
                              variadic: VariadicParameter,
                              returnType: ProperType[TypeId],
                              impl: FunctionImpl): NativeFunctionId = NativeFunctionId(47)

        def overloadRegistryFor(methodName: MethodName): OverloadRegistry = new OverloadRegistry {
          def addOverload(parameters: Vector[FormalParameter], returnType: ProperType[TypeId], impl: FunctionImpl): NativeFunctionId = NativeFunctionId(53)

          def addMultiParamGroupOverload(paramGroups: Vector[ParameterGroup], returnType: ProperType[TypeId], impl: FunctionImpl): NativeFunctionId = NativeFunctionId(59)

          def addVariadicOverload(parameters: Vector[FormalParameter], variadic: VariadicParameter, returnType: ProperType[TypeId], impl: FunctionImpl): NativeFunctionId = NativeFunctionId(61)
        }

        def settings: MethodRegistry.Settings = MethodRegistry.Settings()

        def modifySettings(fn: MethodRegistry.Settings => MethodRegistry.Settings): Unit = ()

        def pushSettings(fn: MethodRegistry.Settings => MethodRegistry.Settings): Unit = ()

        def popSettings(): Unit = ()
      }

      val allImpls = IterableOpsRegistration.Implementations(
        takeImpl = Some(_ => "take"),
        dropImpl = Some(_ => "drop"),
        sliceImpl = Some(_ => "slice"),
        tailImpl = Some(_ => "tail"),
        initImpl = Some(_ => "init"),
        splitAtImpl = Some(_ => ("split1", "split2")),
        concatImpl = Some(_ => "concat"),
        zipImpl = Some(_ => "zip"),
        zipWithIndexImpl = Some(_ => "zipWithIndex"),
        filterImpl = Some(_ => NativeStep.Done("filter")),
        filterNotImpl = Some(_ => NativeStep.Done("filterNot")),
        mapImpl = Some(_ => NativeStep.Done("map")),
        flatMapImpl = Some(_ => NativeStep.Done("flatMap")),
        scanLeftImpl = Some(_ => NativeStep.Done("scanLeft")),
        takeWhileImpl = Some(_ => NativeStep.Done("takeWhile")),
        dropWhileImpl = Some(_ => NativeStep.Done("dropWhile")),
        partitionImpl = Some(_ => NativeStep.Done("partition")),
        spanImpl = Some(_ => NativeStep.Done("span"))
      )

      IterableOpsRegistration.registerSubtypeOps(trackingRegistry, st)(st.VectorT, allImpls)

      val methodNames = registeredMethods.map(_._1.name)
      methodNames should contain allOf(
        CommonMethodNames.take,
        CommonMethodNames.drop,
        CommonMethodNames.slice,
        CommonMethodNames.tail,
        CommonMethodNames.init,
        CommonMethodNames.splitAt,
        CommonMethodNames.partition,
        CommonMethodNames.span,
        CommonMethodNames.filter,
        CommonMethodNames.filterNot,
        CommonMethodNames.takeWhile,
        CommonMethodNames.dropWhile,
        CommonMethodNames.map,
        CommonMethodNames.flatMap,
        CommonMethodNames.concat,
        CommonMethodNames.zip,
        CommonMethodNames.zipWithIndex
      )

      val multiParamMethodNames = registeredMultiParamMethods.map(_._1.name)
      multiParamMethodNames should contain(CommonMethodNames.scanLeft)

      val scanLeft = registeredMultiParamMethods.find(_._1.name == CommonMethodNames.scanLeft).get
      scanLeft._2.length shouldBe 2
      scanLeft._2(0).params.map(_.name) shouldBe Vector(CommonParameterNames.z)
      scanLeft._2(1).params.map(_.name) shouldBe Vector(CommonParameterNames.op)

      val slice = registeredMethods.find(_._1.name == CommonMethodNames.slice).get
      slice._2.map(_.name) shouldBe Vector(CommonParameterNames.from, CommonParameterNames.until)

      val concat = registeredMethods.find(_._1.name == CommonMethodNames.concat).get
      concat._2.map(_.name) shouldBe Vector(CommonParameterNames.suffix)

      val zip = registeredMethods.find(_._1.name == CommonMethodNames.zip).get
      zip._2.map(_.name) shouldBe Vector(CommonParameterNames.that)
    }
  }

  describe("IterableSupertypeRegistration") {
    it("should register all supertype operations with correct signatures and overloads") {
      val setup = MockSetup.create()
      val st = setup.standardTypes

      var registeredMethods = Vector.empty[(MethodName, Vector[FormalParameter], ProperType[TypeId])]
      var registeredMultiParamMethods = Vector.empty[(MethodName, Vector[ParameterGroup], ProperType[TypeId])]
      var registeredOverloads = Vector.empty[(MethodName, Vector[FormalParameter], ProperType[TypeId])]

      val trackingRegistry = new MethodRegistry {
        def addMethod(methodName: MethodName,
                      parameters: Vector[FormalParameter],
                      returnType: ProperType[TypeId],
                      impl: FunctionImpl): NativeFunctionId = {
          registeredMethods :+= (methodName, parameters, returnType)
          NativeFunctionId(41)
        }

        def addMultiParamGroupMethod(methodName: MethodName,
                                     paramGroups: Vector[ParameterGroup],
                                     returnType: ProperType[TypeId],
                                     impl: FunctionImpl): NativeFunctionId = {
          registeredMultiParamMethods :+= (methodName, paramGroups, returnType)
          NativeFunctionId(43)
        }

        def addVariadicMethod(methodName: MethodName,
                              parameters: Vector[FormalParameter],
                              variadic: VariadicParameter,
                              returnType: ProperType[TypeId],
                              impl: FunctionImpl): NativeFunctionId = NativeFunctionId(47)

        def overloadRegistryFor(methodName: MethodName): OverloadRegistry = new OverloadRegistry {
          def addOverload(parameters: Vector[FormalParameter], returnType: ProperType[TypeId], impl: FunctionImpl): NativeFunctionId = {
            registeredOverloads :+= (methodName, parameters, returnType)
            NativeFunctionId(53)
          }

          def addMultiParamGroupOverload(paramGroups: Vector[ParameterGroup], returnType: ProperType[TypeId], impl: FunctionImpl): NativeFunctionId = NativeFunctionId(59)

          def addVariadicOverload(parameters: Vector[FormalParameter], variadic: VariadicParameter, returnType: ProperType[TypeId], impl: FunctionImpl): NativeFunctionId = NativeFunctionId(61)
        }

        def settings: MethodRegistry.Settings = MethodRegistry.Settings()

        def modifySettings(fn: MethodRegistry.Settings => MethodRegistry.Settings): Unit = ()

        def pushSettings(fn: MethodRegistry.Settings => MethodRegistry.Settings): Unit = ()

        def popSettings(): Unit = ()
      }

      val allSuperImpls = IterableSupertypeRegistration.SupertypeImplementations(
        isEmptyImpl = _ => false,
        nonEmptyImpl = _ => true,
        sizeImpl = _ => 0,
        knownSizeImpl = _ => 0,
        hasDefiniteSizeImpl = _ => true,
        headImpl = _ => "head",
        headOptionImpl = _ => Some("head"),
        lastImpl = _ => "last",
        lastOptionImpl = _ => Some("last"),
        existsImpl = _ => NativeStep.Done(false),
        forallImpl = _ => NativeStep.Done(true),
        findImpl = _ => NativeStep.Done(None),
        countImpl = _ => NativeStep.Done(0),
        foldLeftImpl = _ => NativeStep.Done("foldLeft"),
        reduceLeftImpl = _ => NativeStep.Done("reduceLeft"),
        reduceLeftOptionImpl = _ => NativeStep.Done(Some("reduceLeftOption")),
        foreachImpl = _ => NativeStep.Done(()),
        mkStringNoArgImpl = _ => "",
        mkStringSepImpl = _ => "",
        mkStringPrefixSepSuffixImpl = _ => ""
      )

      IterableSupertypeRegistration.registerSupertypeOps(trackingRegistry, st)(allSuperImpls)

      val methodNames = registeredMethods.map(_._1.name)
      methodNames should contain allOf(
        CommonMethodNames.isEmpty,
        CommonMethodNames.nonEmpty,
        CommonMethodNames.size,
        CommonMethodNames.knownSize,
        CommonMethodNames.hasDefiniteSize,
        CommonMethodNames.head,
        CommonMethodNames.headOption,
        CommonMethodNames.last,
        CommonMethodNames.lastOption,
        CommonMethodNames.exists,
        CommonMethodNames.forall,
        CommonMethodNames.find,
        CommonMethodNames.count,
        CommonMethodNames.reduceLeft,
        CommonMethodNames.reduceLeftOption,
        CommonMethodNames.foreach
      )

      val foldLeft = registeredMultiParamMethods.find(_._1.name == CommonMethodNames.foldLeft).get
      foldLeft._2.length shouldBe 2
      foldLeft._2(0).params.map(_.name) shouldBe Vector(CommonParameterNames.z)
      foldLeft._2(1).params.map(_.name) shouldBe Vector(CommonParameterNames.op)

      val mkStringOverloads = registeredOverloads.filter(_._1.name == CommonMethodNames.mkString)
      mkStringOverloads.length shouldBe 3
      mkStringOverloads.map(_._2.map(_.name)) should contain theSameElementsAs Vector(
        Vector.empty,
        Vector(CommonParameterNames.sep),
        Vector(CommonParameterNames.start, CommonParameterNames.sep, CommonParameterNames.end)
      )
    }
  }
}
