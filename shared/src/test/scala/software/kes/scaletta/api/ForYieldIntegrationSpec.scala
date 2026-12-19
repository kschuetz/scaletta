package software.kes.scaletta.api

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.intermediate._
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.library.standard.testsupport.StandardLibraryLookup
import software.kes.scaletta.internal.library.standard.typeinfo.OptionTypeInfo
import software.kes.scaletta.internal.runtime._
import software.kes.scaletta.util.{NonEmptyVector, VectorTwoPlus}

final class ForYieldIntegrationSpec extends AnyFunSpec with Matchers {

  describe("For-Yield End-to-End Compilation and Linking") {
    val scaletta = Scaletta.builder.addModule(testModule).build

    it("should successfully compile single generator option comprehension") {
      val result = scaletta.compile(
        """{
          |  val opt = Some(41)
          |  for (x <- opt) yield x + 2
          |}""".stripMargin
      )
      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should successfully compile short-circuiting option comprehension") {
      val result = scaletta.compile(
        """{
          |  val opt1 = Some(41)
          |  val opt2: Option[Int] = None
          |  for {
          |    x <- opt1
          |    y <- opt2
          |  } yield x + y
          |}""".stripMargin
      )
      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should successfully compile list Cartesian product") {
      val result = scaletta.compile(
        """{
          |  val xs = List(1, 2, 3)
          |  val ys = List(10, 20)
          |  for {
          |    x <- xs
          |    y <- ys
          |  } yield x + y
          |}""".stripMargin
      )
      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should successfully compile list comprehension with multiple guards") {
      val result = scaletta.compile(
        """{
          |  val xs = List(1, 2, 3, 4, 5, 6)
          |  for {
          |    x <- xs
          |    if x > 2
          |    if x < 6
          |  } yield x * 10
          |}""".stripMargin
      )
      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should successfully compile SIP-62 value bindings referencing earlier generators") {
      val result = scaletta.compile(
        """{
          |  val xs = List(2, 3)
          |  val ys = List(10, 20)
          |  for {
          |    x <- xs
          |    sq = x * x
          |    y <- ys
          |  } yield sq + y
          |}""".stripMargin
      )
      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should successfully compile multiple consecutive value bindings") {
      val result = scaletta.compile(
        """{
          |  val xs = List(5)
          |  for {
          |    x <- xs
          |    a = x + 1
          |    b = a * 2
          |  } yield b + 1
          |}""".stripMargin
      )
      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should successfully compile tuple destructuring in generator") {
      val result = scaletta.compile(
        """{
          |  val pairs = List((1, 10), (2, 20))
          |  for {
          |    (a, b) <- pairs
          |  } yield a + b
          |}""".stripMargin
      )
      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should produce a clean missing-method diagnostic when target lacks map/flatMap") {
      val result = scaletta.compile("for (x <- (41: Int)) yield x + 2")
      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
      result.errors.exists(_.message.toLowerCase.contains("map")) shouldBe true
    }

    it("should produce a pattern refutability diagnostic when using refutable pattern without case") {
      val result = scaletta.compile(
        """{
          |  val items = List(Some(41))
          |  for {
          |    Some(x) <- items
          |  } yield x
          |}""".stripMargin
      )
      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
      result.errors.exists(_.message.contains("Pattern in val definition must be irrefutable")) shouldBe true
    }
  }

  describe("For-Yield Intermediate Bytecode Compilation and Interpreter Execution") {
    val interpreterFactory = TestInterpreterFactory.create()
    val facade = Scaletta.create().asInstanceOf[ScalettaFacade]
    val stdLib = StandardLibraryLookup.create(facade.universe)
    val nativeFunctions = facade.universe.methodUniverse.dispatchTable
    val compiler = facade.universe.compiler

    import IntermediateExpression.Value._
    import IntermediateExpression._

    it("should execute single generator Option comprehension (Option.map)") {
      // for (x <- opt) yield x + 2
      val signature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT))),
        BasicTypes.Object,
        1
      )

      val mapLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
          BasicTypes.Int,
          1
        ),
        captures = Vector.empty,
        body = NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 0), int(2)))
      )

      val body = NativeCall(
        stdLib.dataTypes.option.map,
        Vector(Reference(0, 0), mapLambda)
      )

      val program = compiler.compile(signature, body)
      val interpreter = interpreterFactory.create(program, nativeFunctions, facade.universe)

      val someRes = interpreter.run(Environment.default, vs => vs.unsafeWriteObject(0, Some(41)))
      someRes.value[Any]() shouldBe Some(43)

      val noneRes = interpreter.run(Environment.default, vs => vs.unsafeWriteObject(0, None))
      noneRes.value[Any]() shouldBe None
    }

    it("should execute short-circuiting Option comprehension (Option.flatMap -> Option.map)") {
      // for { x <- opt1; y <- opt2 } yield x + y
      val signature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT, CoreTypes.AnyRefT))),
        BasicTypes.Object,
        2
      )

      // inner: y => x + y (capturing x from outer scope)
      val mapLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
            CoreTypes.IntT, // y (param 0)
            CoreTypes.IntT // captured x (slot 1)
          ))),
          BasicTypes.Int,
          1
        ),
        captures = Vector(Reference(0, 0)),
        body = NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 1), Reference(0, 0)))
      )

      // outer: x => opt2.map(y => x + y) (capturing opt2 from caller scope)
      val flatMapLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
            CoreTypes.IntT, // x (param 0)
            CoreTypes.AnyRefT // captured opt2 (slot 1)
          ))),
          BasicTypes.Object,
          1
        ),
        captures = Vector(Reference(0, 1)),
        body = NativeCall(stdLib.dataTypes.option.map, Vector(Reference(0, 1), mapLambda))
      )

      val body = NativeCall(
        stdLib.dataTypes.option.flatMap,
        Vector(Reference(0, 0), flatMapLambda)
      )

      val program = compiler.compile(signature, body)
      val interpreter = interpreterFactory.create(program, nativeFunctions, facade.universe)

      // Some(41), Some(2) -> Some(43)
      val res1 = interpreter.run(Environment.default, vs => {
        vs.unsafeWriteObject(0, Some(41))
        vs.unsafeWriteObject(1, Some(2))
      })
      res1.value[Any]() shouldBe Some(43)

      // Some(41), None -> None
      val res2 = interpreter.run(Environment.default, vs => {
        vs.unsafeWriteObject(0, Some(41))
        vs.unsafeWriteObject(1, None)
      })
      res2.value[Any]() shouldBe None

      // None, Some(2) -> None
      val res3 = interpreter.run(Environment.default, vs => {
        vs.unsafeWriteObject(0, None)
        vs.unsafeWriteObject(1, Some(2))
      })
      res3.value[Any]() shouldBe None
    }

    it("should execute List Cartesian product comprehension (List.flatMap -> List.map)") {
      // for { x <- xs; y <- ys } yield x + y
      val signature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT, CoreTypes.AnyRefT))),
        BasicTypes.Object,
        2
      )

      val mapLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
            CoreTypes.IntT, // y (param 0)
            CoreTypes.IntT // captured x (slot 1)
          ))),
          BasicTypes.Int,
          1
        ),
        captures = Vector(Reference(0, 0)),
        body = NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 1), Reference(0, 0)))
      )

      val flatMapLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
            CoreTypes.IntT, // x (param 0)
            CoreTypes.AnyRefT // captured ys (slot 1)
          ))),
          BasicTypes.Object,
          1
        ),
        captures = Vector(Reference(0, 1)),
        body = NativeCall(stdLib.collections.list.map, Vector(Reference(0, 1), mapLambda))
      )

      val body = NativeCall(
        stdLib.collections.list.flatMap,
        Vector(Reference(0, 0), flatMapLambda)
      )

      val program = compiler.compile(signature, body)
      val interpreter = interpreterFactory.create(program, nativeFunctions, facade.universe)

      val res = interpreter.run(Environment.default, vs => {
        vs.unsafeWriteObject(0, List(1, 2, 3))
        vs.unsafeWriteObject(1, List(10, 20))
      })
      res.value[Any]() shouldBe List(11, 21, 12, 22, 13, 23)
    }

    it("should execute List comprehension with multiple guards (List.withFilter -> withFilter -> map)") {
      // for { x <- xs; if x > 2; if x < 6 } yield x * 10
      val signature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT))),
        BasicTypes.Object,
        1
      )

      val guard1Lambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
          BasicTypes.Boolean,
          1
        ),
        captures = Vector.empty,
        body = NativeCall(stdLib.comparison.int.gt.int, Vector(Reference(0, 0), int(2)))
      )

      val guard2Lambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
          BasicTypes.Boolean,
          1
        ),
        captures = Vector.empty,
        body = NativeCall(stdLib.comparison.int.lt.int, Vector(Reference(0, 0), int(6)))
      )

      val mapLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
          BasicTypes.Int,
          1
        ),
        captures = Vector.empty,
        body = NativeCall(stdLib.arithmetic.int.multiply.int, Vector(Reference(0, 0), int(10)))
      )

      // xs.withFilter(x > 2).withFilter(x < 6).map(x * 10)
      val filter1 = NativeCall(stdLib.collections.list.withFilter, Vector(Reference(0, 0), guard1Lambda))
      val filter2 = NativeCall(stdLib.collections.listWithFilter.withFilter, Vector(filter1, guard2Lambda))
      val body = NativeCall(stdLib.collections.listWithFilter.map, Vector(filter2, mapLambda))

      val program = compiler.compile(signature, body)
      val interpreter = interpreterFactory.create(program, nativeFunctions, facade.universe)

      val res = interpreter.run(Environment.default, vs => vs.unsafeWriteObject(0, List(1, 2, 3, 4, 5, 6)))
      res.value[Any]() shouldBe List(30, 40, 50)
    }

    it("should execute SIP-62 value bindings in comprehensions") {
      // for { x <- xs; sq = x * x; y <- ys } yield sq + y
      val signature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT, CoreTypes.AnyRefT))),
        BasicTypes.Object,
        2
      )

      // inner lambda: y => sq + y (capturing sq from outer lambda block)
      val innerMapLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
            CoreTypes.IntT, // y (param 0)
            CoreTypes.IntT // captured sq (slot 1)
          ))),
          BasicTypes.Int,
          1
        ),
        captures = Vector(Reference(0, 0)), // sq in WithBindings scope (scope 0, slot 0)
        body = NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 1), Reference(0, 0)))
      )

      // outer lambda body: { val sq = x * x; ys.map(y => sq + y) }
      // Outer lambda frame has: slot 0: x (param), slot 1: ys (captured)
      val outerLambdaBody = WithBindings(
        Vector(Binding.Val(NativeCall(stdLib.arithmetic.int.multiply.int, Vector(Reference(1, 0), Reference(1, 0))))),
        NativeCall(stdLib.collections.list.map, Vector(Reference(1, 1), innerMapLambda)) // ys is at scope 1, slot 1
      )

      val outerFlatMapLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
            CoreTypes.IntT, // x (param 0)
            CoreTypes.AnyRefT, // captured ys (slot 1)
            CoreTypes.IntT // sq (local val slot 2)
          ))),
          BasicTypes.Object,
          1
        ),
        captures = Vector(Reference(0, 1)), // ys from main frame
        body = outerLambdaBody
      )

      val body = NativeCall(
        stdLib.collections.list.flatMap,
        Vector(Reference(0, 0), outerFlatMapLambda)
      )

      val program = compiler.compile(signature, body)
      val interpreter = interpreterFactory.create(program, nativeFunctions, facade.universe)

      val res = interpreter.run(Environment.default, vs => {
        vs.unsafeWriteObject(0, List(2, 3))
        vs.unsafeWriteObject(1, List(10, 20))
      })
      res.value[Any]() shouldBe List(14, 24, 19, 29)
    }

    it("should execute refutable case generator in Vector comprehension") {
      // for { case Some(x) <- items } yield x
      val signature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT))),
        BasicTypes.Object,
        1
      )

      // filter lambda: item match { case Some(_) => true; case _ => false }
      val someTypeInfo = OptionTypeInfo.SomeT
      val filterMatch = Match(
        Reference(0, 0),
        NonEmptyVector(
          Case(Pattern.Typed(Pattern.Wildcard, someTypeInfo), None, boolean(true)),
          Case(Pattern.Wildcard, None, boolean(false))
        )
      )
      val filterLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT, CoreTypes.AnyRefT))),
          BasicTypes.Boolean,
          1
        ),
        captures = Vector.empty,
        body = filterMatch
      )

      // map lambda: item match { case Some(x) => x }
      // Frame has: slot 0: item (param), slot 1: x (extracted AnyRef), slot 2: temp for match
      val mapMatch = Match(
        Reference(0, 0),
        NonEmptyVector(
          Case(
            Pattern.Product(someTypeInfo, Vector(Pattern.Slot(0, 1))),
            None,
            Reference(0, 1)
          )
        )
      )
      val mapLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT, CoreTypes.AnyRefT, CoreTypes.AnyRefT))),
          BasicTypes.Object,
          1
        ),
        captures = Vector.empty,
        body = mapMatch
      )

      val filterCall = NativeCall(stdLib.collections.vector.withFilter, Vector(Reference(0, 0), filterLambda))
      val body = NativeCall(stdLib.collections.vectorWithFilter.map, Vector(filterCall, mapLambda))

      val program = compiler.compile(signature, body)
      val interpreter = interpreterFactory.create(program, nativeFunctions, facade.universe)

      val res = interpreter.run(Environment.default, vs => vs.unsafeWriteObject(0, Vector(Some(41), None, Some(43))))
      res.value[Any]() shouldBe Vector(41, 43)
    }

    it("should execute tuple destructuring generator in Vector comprehension") {
      // for { (a, b) <- pairs } yield a + b
      val signature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT))),
        BasicTypes.Object,
        1
      )

      // map lambda: pair match { case (a, b) => a + b }
      // Frame: slot 0: pair (param), slot 1: a (AnyRef), slot 2: b (AnyRef), slot 3: temp for match
      val tupleCase = Case(
        pattern = Pattern.Tuple(VectorTwoPlus(
          Pattern.Slot(0, 1),
          Pattern.Slot(0, 2)
        )),
        guard = None,
        body = NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 1), Reference(0, 2)))
      )
      val mapMatch = Match(
        Reference(0, 0),
        NonEmptyVector(tupleCase)
      )
      val mapLambda = Lambda(
        signature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT, CoreTypes.AnyRefT, CoreTypes.AnyRefT, CoreTypes.AnyRefT))),
          BasicTypes.Int,
          1
        ),
        captures = Vector.empty,
        body = mapMatch
      )

      val body = NativeCall(stdLib.collections.vector.map, Vector(Reference(0, 0), mapLambda))

      val program = compiler.compile(signature, body)
      val interpreter = interpreterFactory.create(program, nativeFunctions, facade.universe)

      val res = interpreter.run(Environment.default, vs => vs.unsafeWriteObject(0, Vector((1, 10), (2, 20))))
      res.value[Any]() shouldBe Vector(11, 22)
    }
  }

  private lazy val testModule: ScalettaModule[Unit] = ScalettaModule { setup =>
    val st = setup.standardTypes
    val typeA = Type.variable(0)
    val optionTc = TypeApplier.fromNode(st.OptionT)

    setup.methodRegistry.addMethod(
      MethodName(ReceiverType.Static(PackagePath.root), Name("Some")),
      Vector(FormalParameter(Name("value"), typeA)),
      optionTc.applyAll(typeA),
      FunctionImpl.objectResult(args => Option(args.readObject(0)))
    )

    setup.methodRegistry.addMethod(
      MethodName(ReceiverType.Static(PackagePath.root), Name("None")),
      Vector.empty,
      optionTc.applyAll(typeA),
      FunctionImpl.objectResult(_ => None)
    )
  }

}
