package software.kes.scaletta.internal.library.standard

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.builtins.NativeFunctionTable
import software.kes.scaletta.internal.intermediate.IntermediateExpression.Value._
import software.kes.scaletta.internal.intermediate.IntermediateExpression._
import software.kes.scaletta.internal.intermediate._
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.library.standard.testsupport.StandardLibraryLookup
import software.kes.scaletta.internal.runtime.{CoreTypes, FrameSignature, UserFunctionSignature, VarSpaceSignature}
import software.kes.scaletta.testsupport.emptyContextReader

final class CollectionsSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta: ScalettaFacade = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val stdLib: StandardLibraryLookup = StandardLibraryLookup.create(scaletta.universe)
  private val nativeFunctions: NativeFunctionTable = scaletta.universe.methodUniverse.dispatchTable
  private val compiler: IntermediateExpressionCompiler = scaletta.universe.compiler

  /**
   * Compiles and evaluates an intermediate expression to its resulting host value.
   */
  private def runExpression(expr: IntermediateExpression): Any = {
    val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
    val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
    interpreter.run(emptyContextReader).value[Any]()
  }

  /**
   * Constructs a unary lambda accepting an Int and returning an Int.
   */
  private def makeIntToIntLambda(bodyFn: Reference => IntermediateExpression): Lambda = {
    val sig = UserFunctionSignature(
      VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
      BasicTypes.Int,
      1
    )
    Lambda(sig, Vector.empty, bodyFn(Reference(0, 0)))
  }

  /**
   * Constructs a unary lambda accepting an Int and returning a String object.
   */
  private def makeIntToStringLambda(bodyFn: Reference => IntermediateExpression): Lambda = {
    val sig = UserFunctionSignature(
      VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
      BasicTypes.Object,
      1
    )
    Lambda(sig, Vector.empty, bodyFn(Reference(0, 0)))
  }

  /**
   * Constructs a unary lambda accepting an Int and returning an Object (such as a List or Vector).
   */
  private def makeIntToObjectLambda(bodyFn: Reference => IntermediateExpression): Lambda = {
    val sig = UserFunctionSignature(
      VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
      BasicTypes.Object,
      1
    )
    Lambda(sig, Vector.empty, bodyFn(Reference(0, 0)))
  }

  /**
   * Constructs a unary predicate lambda accepting an Int and returning a Boolean.
   */
  private def makeIntPredicateLambda(bodyFn: Reference => IntermediateExpression): Lambda = {
    val sig = UserFunctionSignature(
      VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
      BasicTypes.Boolean,
      1
    )
    Lambda(sig, Vector.empty, bodyFn(Reference(0, 0)))
  }

  describe("Collections standard library") {

    describe("List") {

      describe("map") {
        it("should return Nil when mapping over an empty List") {
          val lambda = makeIntToIntLambda(param =>
            NativeCall(stdLib.arithmetic.int.add.int, Vector(param, int(7)))
          )
          val expr = NativeCall(stdLib.collections.list.map, Vector(object_(Nil), lambda))

          runExpression(expr) shouldBe Nil
        }

        it("should perform homogeneous transformation (Int => Int) preserving element order") {
          val inputList = List(11, 23, 31, 41)
          val lambda = makeIntToIntLambda(param =>
            NativeCall(stdLib.arithmetic.int.add.int, Vector(param, int(7)))
          )
          val expr = NativeCall(stdLib.collections.list.map, Vector(object_(inputList), lambda))

          runExpression(expr) shouldBe List(18, 30, 38, 48)
        }

        it("should perform type transformation (Int => String)") {
          val inputList = List(13, 41, 53)
          val lambda = makeIntToStringLambda(param =>
            StringConcat(Vector(string("val-"), param))
          )
          val expr = NativeCall(stdLib.collections.list.map, Vector(object_(inputList), lambda))

          runExpression(expr) shouldBe List("val-13", "val-41", "val-53")
        }

        it("should support mapping with closures capturing lexical variables") {
          val inputList = List(7, 11, 13)
          val lambdaSignature = UserFunctionSignature(
            VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
              CoreTypes.IntT, // parameter
              CoreTypes.IntT // capture: multiplier
            ))),
            BasicTypes.Int,
            1
          )
          val lambdaBody = NativeCall(stdLib.arithmetic.int.multiply.int, Vector(Reference(0, 0), Reference(0, 1)))
          val lambda = Lambda(lambdaSignature, Vector(Reference(0, 0)), lambdaBody)

          val expr = WithBindings(
            Vector(Binding.Val(int(3))),
            NativeCall(stdLib.collections.list.map, Vector(object_(inputList), lambda))
          )

          val program = compiler.compile(
            UserFunctionSignature(VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))), BasicTypes.Object, 0),
            expr
          )
          val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
          interpreter.run(emptyContextReader).value[Any]() shouldBe List(21, 33, 39)
        }
      }

      describe("flatMap") {
        it("should return Nil when flatMapping over an empty List") {
          val lambda = makeIntToObjectLambda(_ => object_(List(7, 11)))
          val expr = NativeCall(stdLib.collections.list.flatMap, Vector(object_(Nil), lambda))

          runExpression(expr) shouldBe Nil
        }

        it("should return Nil when function returns Nil for all elements") {
          val inputList = List(11, 23, 31)
          val lambda = makeIntToObjectLambda(_ => object_(Nil))
          val expr = NativeCall(stdLib.collections.list.flatMap, Vector(object_(inputList), lambda))

          runExpression(expr) shouldBe Nil
        }

        it("should perform homogeneous expansion (Int => List[Int]) preserving element order") {
          val inputList = List(7, 13, 29)
          val lambda = makeIntToObjectLambda(param =>
            Conditional(
              NativeCall(stdLib.comparison.int.gt.int, Vector(param, int(10))),
              object_(List(31, 37)),
              object_(List(3, 5))
            )
          )
          val expr = NativeCall(stdLib.collections.list.flatMap, Vector(object_(inputList), lambda))

          runExpression(expr) shouldBe List(3, 5, 31, 37, 31, 37)
        }

        it("should perform type transformation (Int => List[String])") {
          val inputList = List(11, 23)
          val lambda = makeIntToObjectLambda(param =>
            Conditional(
              NativeCall(stdLib.comparison.int.gt.int, Vector(param, int(20))),
              object_(List("prime-gt-20-a", "prime-gt-20-b")),
              object_(List("prime-lte-20"))
            )
          )
          val expr = NativeCall(stdLib.collections.list.flatMap, Vector(object_(inputList), lambda))

          runExpression(expr) shouldBe List("prime-lte-20", "prime-gt-20-a", "prime-gt-20-b")
        }

        it("should support flatMapping with closures capturing lexical variables") {
          val inputList = List(7, 17, 31)
          val lambdaSignature = UserFunctionSignature(
            VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
              CoreTypes.IntT, // parameter
              CoreTypes.IntT // capture: threshold
            ))),
            BasicTypes.Object,
            1
          )
          val lambdaBody = Conditional(
            NativeCall(stdLib.comparison.int.gt.int, Vector(Reference(0, 0), Reference(0, 1))),
            object_(List(61, 67)),
            object_(Nil)
          )
          val lambda = Lambda(lambdaSignature, Vector(Reference(0, 0)), lambdaBody)

          val expr = WithBindings(
            Vector(Binding.Val(int(10))),
            NativeCall(stdLib.collections.list.flatMap, Vector(object_(inputList), lambda))
          )

          val program = compiler.compile(
            UserFunctionSignature(VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))), BasicTypes.Object, 0),
            expr
          )
          val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
          interpreter.run(emptyContextReader).value[Any]() shouldBe List(61, 67, 61, 67)
        }
      }

      describe("filter") {
        it("should return Nil when filtering an empty List") {
          val lambda = makeIntPredicateLambda(param =>
            NativeCall(stdLib.comparison.int.gt.int, Vector(param, int(20)))
          )
          val expr = NativeCall(stdLib.collections.list.filter, Vector(object_(Nil), lambda))

          runExpression(expr) shouldBe Nil
        }

        it("should retain all elements when predicate matches every element") {
          val inputList = List(11, 23, 31)
          val lambda = makeIntPredicateLambda(param =>
            NativeCall(stdLib.comparison.int.gt.int, Vector(param, int(5)))
          )
          val expr = NativeCall(stdLib.collections.list.filter, Vector(object_(inputList), lambda))

          runExpression(expr) shouldBe inputList
        }

        it("should return Nil when predicate matches no elements") {
          val inputList = List(11, 23, 31)
          val lambda = makeIntPredicateLambda(param =>
            NativeCall(stdLib.comparison.int.lt.int, Vector(param, int(5)))
          )
          val expr = NativeCall(stdLib.collections.list.filter, Vector(object_(inputList), lambda))

          runExpression(expr) shouldBe Nil
        }

        it("should retain only matching elements in sequence order") {
          val inputList = List(7, 43, 11, 61, 13)
          val lambda = makeIntPredicateLambda(param =>
            NativeCall(stdLib.comparison.int.gt.int, Vector(param, int(20)))
          )
          val expr = NativeCall(stdLib.collections.list.filter, Vector(object_(inputList), lambda))

          runExpression(expr) shouldBe List(43, 61)
        }

        it("should support filtering with closures capturing lexical variables") {
          val inputList = List(7, 43, 11, 61, 13)
          val lambdaSignature = UserFunctionSignature(
            VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
              CoreTypes.IntT, // parameter
              CoreTypes.IntT // capture: threshold
            ))),
            BasicTypes.Boolean,
            1
          )
          val lambdaBody = NativeCall(stdLib.comparison.int.gt.int, Vector(Reference(0, 0), Reference(0, 1)))
          val lambda = Lambda(lambdaSignature, Vector(Reference(0, 0)), lambdaBody)

          val expr = WithBindings(
            Vector(Binding.Val(int(20))),
            NativeCall(stdLib.collections.list.filter, Vector(object_(inputList), lambda))
          )

          val program = compiler.compile(
            UserFunctionSignature(VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))), BasicTypes.Object, 0),
            expr
          )
          val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
          interpreter.run(emptyContextReader).value[Any]() shouldBe List(43, 61)
        }
      }

      describe(":: (cons)") {
        it("should prepend element to Nil") {
          val expr = NativeCall(stdLib.collections.nilMethods.consOp, Vector(object_(Nil), int(41)))
          runExpression(expr) shouldBe List(41)
        }

        it("should prepend element to non-empty List") {
          val expr = NativeCall(stdLib.collections.list.consOp, Vector(object_(List(43, 47)), int(41)))
          runExpression(expr) shouldBe List(41, 43, 47)
        }
      }

      describe("::: (concatList)") {
        it("should concatenate prefix list with Nil") {
          val expr = NativeCall(stdLib.collections.nilMethods.concatListOp, Vector(object_(Nil), object_(List(41, 43))))
          runExpression(expr) shouldBe List(41, 43)
        }

        it("should concatenate prefix list with non-empty List") {
          val expr = NativeCall(stdLib.collections.list.concatListOp, Vector(object_(List(47, 53)), object_(List(41, 43))))
          runExpression(expr) shouldBe List(41, 43, 47, 53)
        }
      }
    }

    describe("Vector") {

      describe("map") {
        it("should return empty Vector when mapping over an empty Vector") {
          val lambda = makeIntToIntLambda(param =>
            NativeCall(stdLib.arithmetic.int.add.int, Vector(param, int(7)))
          )
          val expr = NativeCall(stdLib.collections.vector.map, Vector(object_(Vector.empty), lambda))

          runExpression(expr) shouldBe Vector.empty
        }

        it("should perform homogeneous transformation (Int => Int) preserving element order") {
          val inputVector = Vector(11, 23, 31, 41)
          val lambda = makeIntToIntLambda(param =>
            NativeCall(stdLib.arithmetic.int.add.int, Vector(param, int(7)))
          )
          val expr = NativeCall(stdLib.collections.vector.map, Vector(object_(inputVector), lambda))

          runExpression(expr) shouldBe Vector(18, 30, 38, 48)
        }

        it("should perform type transformation (Int => String)") {
          val inputVector = Vector(13, 41, 53)
          val lambda = makeIntToStringLambda(param =>
            StringConcat(Vector(string("val-"), param))
          )
          val expr = NativeCall(stdLib.collections.vector.map, Vector(object_(inputVector), lambda))

          runExpression(expr) shouldBe Vector("val-13", "val-41", "val-53")
        }

        it("should support mapping with closures capturing lexical variables") {
          val inputVector = Vector(7, 11, 13)
          val lambdaSignature = UserFunctionSignature(
            VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
              CoreTypes.IntT, // parameter
              CoreTypes.IntT // capture: multiplier
            ))),
            BasicTypes.Int,
            1
          )
          val lambdaBody = NativeCall(stdLib.arithmetic.int.multiply.int, Vector(Reference(0, 0), Reference(0, 1)))
          val lambda = Lambda(lambdaSignature, Vector(Reference(0, 0)), lambdaBody)

          val expr = WithBindings(
            Vector(Binding.Val(int(3))),
            NativeCall(stdLib.collections.vector.map, Vector(object_(inputVector), lambda))
          )

          val program = compiler.compile(
            UserFunctionSignature(VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))), BasicTypes.Object, 0),
            expr
          )
          val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
          interpreter.run(emptyContextReader).value[Any]() shouldBe Vector(21, 33, 39)
        }
      }

      describe("flatMap") {
        it("should return empty Vector when flatMapping over an empty Vector") {
          val lambda = makeIntToObjectLambda(_ => object_(Vector(7, 11)))
          val expr = NativeCall(stdLib.collections.vector.flatMap, Vector(object_(Vector.empty), lambda))

          runExpression(expr) shouldBe Vector.empty
        }

        it("should return empty Vector when function returns empty Vector for all elements") {
          val inputVector = Vector(11, 23, 31)
          val lambda = makeIntToObjectLambda(_ => object_(Vector.empty))
          val expr = NativeCall(stdLib.collections.vector.flatMap, Vector(object_(inputVector), lambda))

          runExpression(expr) shouldBe Vector.empty
        }

        it("should perform homogeneous expansion (Int => Vector[Int]) preserving element order") {
          val inputVector = Vector(7, 13, 29)
          val lambda = makeIntToObjectLambda(param =>
            Conditional(
              NativeCall(stdLib.comparison.int.gt.int, Vector(param, int(10))),
              object_(Vector(31, 37)),
              object_(Vector(3, 5))
            )
          )
          val expr = NativeCall(stdLib.collections.vector.flatMap, Vector(object_(inputVector), lambda))

          runExpression(expr) shouldBe Vector(3, 5, 31, 37, 31, 37)
        }

        it("should perform type transformation (Int => Vector[String])") {
          val inputVector = Vector(11, 23)
          val lambda = makeIntToObjectLambda(param =>
            Conditional(
              NativeCall(stdLib.comparison.int.gt.int, Vector(param, int(20))),
              object_(Vector("prime-gt-20-a", "prime-gt-20-b")),
              object_(Vector("prime-lte-20"))
            )
          )
          val expr = NativeCall(stdLib.collections.vector.flatMap, Vector(object_(inputVector), lambda))

          runExpression(expr) shouldBe Vector("prime-lte-20", "prime-gt-20-a", "prime-gt-20-b")
        }

        it("should support flatMapping with closures capturing lexical variables") {
          val inputVector = Vector(7, 17, 31)
          val lambdaSignature = UserFunctionSignature(
            VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
              CoreTypes.IntT, // parameter
              CoreTypes.IntT // capture: threshold
            ))),
            BasicTypes.Object,
            1
          )
          val lambdaBody = Conditional(
            NativeCall(stdLib.comparison.int.gt.int, Vector(Reference(0, 0), Reference(0, 1))),
            object_(Vector(61, 67)),
            object_(Vector.empty)
          )
          val lambda = Lambda(lambdaSignature, Vector(Reference(0, 0)), lambdaBody)

          val expr = WithBindings(
            Vector(Binding.Val(int(10))),
            NativeCall(stdLib.collections.vector.flatMap, Vector(object_(inputVector), lambda))
          )

          val program = compiler.compile(
            UserFunctionSignature(VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))), BasicTypes.Object, 0),
            expr
          )
          val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
          interpreter.run(emptyContextReader).value[Any]() shouldBe Vector(61, 67, 61, 67)
        }
      }

      describe("filter") {
        it("should return empty Vector when filtering an empty Vector") {
          val lambda = makeIntPredicateLambda(param =>
            NativeCall(stdLib.comparison.int.gt.int, Vector(param, int(20)))
          )
          val expr = NativeCall(stdLib.collections.vector.filter, Vector(object_(Vector.empty), lambda))

          runExpression(expr) shouldBe Vector.empty
        }

        it("should retain all elements when predicate matches every element") {
          val inputVector = Vector(11, 23, 31)
          val lambda = makeIntPredicateLambda(param =>
            NativeCall(stdLib.comparison.int.gt.int, Vector(param, int(5)))
          )
          val expr = NativeCall(stdLib.collections.vector.filter, Vector(object_(inputVector), lambda))

          runExpression(expr) shouldBe inputVector
        }

        it("should return empty Vector when predicate matches no elements") {
          val inputVector = Vector(11, 23, 31)
          val lambda = makeIntPredicateLambda(param =>
            NativeCall(stdLib.comparison.int.lt.int, Vector(param, int(5)))
          )
          val expr = NativeCall(stdLib.collections.vector.filter, Vector(object_(inputVector), lambda))

          runExpression(expr) shouldBe Vector.empty
        }

        it("should retain only matching elements in sequence order") {
          val inputVector = Vector(7, 43, 11, 61, 13)
          val lambda = makeIntPredicateLambda(param =>
            NativeCall(stdLib.comparison.int.gt.int, Vector(param, int(20)))
          )
          val expr = NativeCall(stdLib.collections.vector.filter, Vector(object_(inputVector), lambda))

          runExpression(expr) shouldBe Vector(43, 61)
        }

        it("should support filtering with closures capturing lexical variables") {
          val inputVector = Vector(7, 43, 11, 61, 13)
          val lambdaSignature = UserFunctionSignature(
            VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
              CoreTypes.IntT, // parameter
              CoreTypes.IntT // capture: threshold
            ))),
            BasicTypes.Boolean,
            1
          )
          val lambdaBody = NativeCall(stdLib.comparison.int.gt.int, Vector(Reference(0, 0), Reference(0, 1)))
          val lambda = Lambda(lambdaSignature, Vector(Reference(0, 0)), lambdaBody)

          val expr = WithBindings(
            Vector(Binding.Val(int(20))),
            NativeCall(stdLib.collections.vector.filter, Vector(object_(inputVector), lambda))
          )

          val program = compiler.compile(
            UserFunctionSignature(VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))), BasicTypes.Object, 0),
            expr
          )
          val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
          interpreter.run(emptyContextReader).value[Any]() shouldBe Vector(43, 61)
        }
      }

      describe("Vector companion") {
        describe("apply") {
          it("should construct an empty Vector when given no elements") {
            val expr = NativeCall(stdLib.collections.vectorCompanion.apply, Vector(object_(Vector), object_(Vector.empty)))
            runExpression(expr) shouldBe Vector.empty
          }

          it("should construct a Vector containing the passed elements") {
            val elements = Vector(41, 43, 47)
            val expr = NativeCall(stdLib.collections.vectorCompanion.apply, Vector(object_(Vector), object_(elements)))
            runExpression(expr) shouldBe elements
          }
        }

        describe("empty") {
          it("should construct an empty Vector") {
            val expr = NativeCall(stdLib.collections.vectorCompanion.empty, Vector(object_(Vector)))
            runExpression(expr) shouldBe Vector.empty
          }
        }
      }

      describe("List companion") {
        describe("apply") {
          it("should construct an empty List when given no elements") {
            val expr = NativeCall(stdLib.collections.listCompanion.apply, Vector(object_(List), object_(Vector.empty)))
            runExpression(expr) shouldBe Nil
          }

          it("should construct a List containing the passed elements") {
            val elements = Vector(41, 43, 47)
            val expr = NativeCall(stdLib.collections.listCompanion.apply, Vector(object_(List), object_(elements)))
            runExpression(expr) shouldBe List(41, 43, 47)
          }
        }

        describe("empty") {
          it("should construct an empty List") {
            val expr = NativeCall(stdLib.collections.listCompanion.empty, Vector(object_(List)))
            runExpression(expr) shouldBe Nil
          }
        }
      }

      describe("Set companion") {
        describe("apply") {
          it("should construct an empty Set when given no elements") {
            val expr = NativeCall(stdLib.collections.setCompanion.apply, Vector(object_(Set), object_(Vector.empty)))
            runExpression(expr) shouldBe Set.empty
          }

          it("should construct a Set containing the passed elements") {
            val elements = Vector(41, 43, 47)
            val expr = NativeCall(stdLib.collections.setCompanion.apply, Vector(object_(Set), object_(elements)))
            runExpression(expr) shouldBe Set(41, 43, 47)
          }
        }

        describe("empty") {
          it("should construct an empty Set") {
            val expr = NativeCall(stdLib.collections.setCompanion.empty, Vector(object_(Set)))
            runExpression(expr) shouldBe Set.empty
          }
        }
      }

      describe("Map companion") {
        describe("apply") {
          it("should construct an empty Map when given no elements") {
            val expr = NativeCall(stdLib.collections.mapCompanion.apply, Vector(object_(Map), object_(Vector.empty)))
            runExpression(expr) shouldBe Map.empty
          }

          it("should construct a Map containing the passed elements") {
            val elements = Vector((41, "a"), (43, "b"), (47, "c"))
            val expr = NativeCall(stdLib.collections.mapCompanion.apply, Vector(object_(Map), object_(elements)))
            runExpression(expr) shouldBe Map(41 -> "a", 43 -> "b", 47 -> "c")
          }
        }

        describe("empty") {
          it("should construct an empty Map") {
            val expr = NativeCall(stdLib.collections.mapCompanion.empty, Vector(object_(Map)))
            runExpression(expr) shouldBe Map.empty
          }
        }
      }

      describe("Nil") {
        it("should summon the Nil singleton value") {
          val expr = NativeCall(stdLib.collections.nil, Vector.empty)
          runExpression(expr) shouldBe Nil
        }
      }
    }
  }
}
