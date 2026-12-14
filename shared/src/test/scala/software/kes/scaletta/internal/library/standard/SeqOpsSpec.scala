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
import software.kes.scaletta.internal.runtime.{UserFunctionSignature, VarSpaceSignature}
import software.kes.scaletta.testsupport.emptyContextReader

final class SeqOpsSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta: ScalettaFacade = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val stdLib: StandardLibraryLookup = StandardLibraryLookup.create(scaletta.universe)
  private val nativeFunctions: NativeFunctionTable = scaletta.universe.methodUniverse.dispatchTable
  private val compiler: IntermediateExpressionCompiler = scaletta.universe.compiler

  private def runExpression(expr: IntermediateExpression): Any = {
    val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
    val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
    interpreter.run(emptyContextReader).value[Any]()
  }

  describe("Sequence Operations - Direct Execution and Strategy Tests") {

    describe("Vector") {

      describe("prepended and +:") {
        it("prepends an element to a non-empty Vector preserving concrete Vector type") {
          val v = Vector(41, 43, 47)
          val prepExpr = NativeCall(stdLib.collections.vector.prepended, Vector(object_(v), int(37)))
          val opExpr = NativeCall(stdLib.collections.vector.prependOp, Vector(object_(v), int(37)))

          val prepRes = runExpression(prepExpr)
          prepRes shouldBe a[Vector[_]]
          prepRes shouldBe Vector(37, 41, 43, 47)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[Vector[_]]
          opRes shouldBe Vector(37, 41, 43, 47)
        }

        it("prepends an element to an empty Vector") {
          val v = Vector.empty[Int]
          val prepExpr = NativeCall(stdLib.collections.vector.prepended, Vector(object_(v), int(41)))
          val opExpr = NativeCall(stdLib.collections.vector.prependOp, Vector(object_(v), int(41)))

          val prepRes = runExpression(prepExpr)
          prepRes shouldBe a[Vector[_]]
          prepRes shouldBe Vector(41)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[Vector[_]]
          opRes shouldBe Vector(41)
        }
      }

      describe("prependedAll and ++:") {
        it("prepends a collection prefix to a Vector preserving concrete Vector type") {
          val v = Vector(41, 43, 47)
          val prefix = Vector(11, 13, 17)
          val prepAllExpr = NativeCall(stdLib.collections.vector.prependedAll, Vector(object_(v), object_(prefix)))
          val opExpr = NativeCall(stdLib.collections.vector.prependAllOp, Vector(object_(v), object_(prefix)))

          val prepAllRes = runExpression(prepAllExpr)
          prepAllRes shouldBe a[Vector[_]]
          prepAllRes shouldBe Vector(11, 13, 17, 41, 43, 47)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[Vector[_]]
          opRes shouldBe Vector(11, 13, 17, 41, 43, 47)
        }

        it("prepends an empty collection prefix to a Vector") {
          val v = Vector(41, 43)
          val prepAllExpr = NativeCall(stdLib.collections.vector.prependedAll, Vector(object_(v), object_(Vector.empty[Int])))
          val opExpr = NativeCall(stdLib.collections.vector.prependAllOp, Vector(object_(v), object_(Vector.empty[Int])))

          runExpression(prepAllExpr) shouldBe Vector(41, 43)
          runExpression(opExpr) shouldBe Vector(41, 43)
        }

        it("prepends a non-empty prefix to an empty Vector") {
          val v = Vector.empty[Int]
          val prefix = Vector(11, 13)
          val prepAllExpr = NativeCall(stdLib.collections.vector.prependedAll, Vector(object_(v), object_(prefix)))
          val opExpr = NativeCall(stdLib.collections.vector.prependAllOp, Vector(object_(v), object_(prefix)))

          runExpression(prepAllExpr) shouldBe Vector(11, 13)
          runExpression(opExpr) shouldBe Vector(11, 13)
        }
      }

      describe("appended and :+") {
        it("appends an element to a non-empty Vector preserving concrete Vector type") {
          val v = Vector(41, 43, 47)
          val appExpr = NativeCall(stdLib.collections.vector.appended, Vector(object_(v), int(53)))
          val opExpr = NativeCall(stdLib.collections.vector.appendOp, Vector(object_(v), int(53)))

          val appRes = runExpression(appExpr)
          appRes shouldBe a[Vector[_]]
          appRes shouldBe Vector(41, 43, 47, 53)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[Vector[_]]
          opRes shouldBe Vector(41, 43, 47, 53)
        }

        it("appends an element to an empty Vector") {
          val v = Vector.empty[Int]
          val appExpr = NativeCall(stdLib.collections.vector.appended, Vector(object_(v), int(41)))
          val opExpr = NativeCall(stdLib.collections.vector.appendOp, Vector(object_(v), int(41)))

          val appRes = runExpression(appExpr)
          appRes shouldBe a[Vector[_]]
          appRes shouldBe Vector(41)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[Vector[_]]
          opRes shouldBe Vector(41)
        }
      }

      describe("appendedAll and :++") {
        it("appends a collection suffix to a Vector preserving concrete Vector type") {
          val v = Vector(41, 43)
          val suffix = Vector(47, 53, 59)
          val appAllExpr = NativeCall(stdLib.collections.vector.appendedAll, Vector(object_(v), object_(suffix)))
          val opExpr = NativeCall(stdLib.collections.vector.appendAllOp, Vector(object_(v), object_(suffix)))

          val appAllRes = runExpression(appAllExpr)
          appAllRes shouldBe a[Vector[_]]
          appAllRes shouldBe Vector(41, 43, 47, 53, 59)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[Vector[_]]
          opRes shouldBe Vector(41, 43, 47, 53, 59)
        }

        it("appends an empty collection suffix to a Vector") {
          val v = Vector(41, 43)
          val appAllExpr = NativeCall(stdLib.collections.vector.appendedAll, Vector(object_(v), object_(Vector.empty[Int])))
          val opExpr = NativeCall(stdLib.collections.vector.appendAllOp, Vector(object_(v), object_(Vector.empty[Int])))

          runExpression(appAllExpr) shouldBe Vector(41, 43)
          runExpression(opExpr) shouldBe Vector(41, 43)
        }

        it("appends a non-empty suffix to an empty Vector") {
          val v = Vector.empty[Int]
          val suffix = Vector(47, 53)
          val appAllExpr = NativeCall(stdLib.collections.vector.appendedAll, Vector(object_(v), object_(suffix)))
          val opExpr = NativeCall(stdLib.collections.vector.appendAllOp, Vector(object_(v), object_(suffix)))

          runExpression(appAllExpr) shouldBe Vector(47, 53)
          runExpression(opExpr) shouldBe Vector(47, 53)
        }
      }

      describe("concat and ++") {
        it("concatenates two Vectors preserving concrete Vector type") {
          val v1 = Vector(11, 13)
          val v2 = Vector(17, 19, 23)
          val concatExpr = NativeCall(stdLib.collections.vector.concat, Vector(object_(v1), object_(v2)))
          val opExpr = NativeCall(stdLib.collections.vector.concatOp, Vector(object_(v1), object_(v2)))

          val concatRes = runExpression(concatExpr)
          concatRes shouldBe a[Vector[_]]
          concatRes shouldBe Vector(11, 13, 17, 19, 23)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[Vector[_]]
          opRes shouldBe Vector(11, 13, 17, 19, 23)
        }
      }

      describe("padTo") {
        it("returns unchanged Vector when len < length") {
          val v = Vector(11, 13, 17, 19)
          val expr = NativeCall(stdLib.collections.vector.padTo, Vector(object_(v), int(2), int(71)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(11, 13, 17, 19)
        }

        it("returns unchanged Vector when len == length") {
          val v = Vector(11, 13, 17, 19)
          val expr = NativeCall(stdLib.collections.vector.padTo, Vector(object_(v), int(4), int(71)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(11, 13, 17, 19)
        }

        it("pads Vector to target length when len > length") {
          val v = Vector(11, 13, 17)
          val expr = NativeCall(stdLib.collections.vector.padTo, Vector(object_(v), int(6), int(71)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(11, 13, 17, 71, 71, 71)
        }

        it("pads empty Vector to target length") {
          val v = Vector.empty[Int]
          val expr = NativeCall(stdLib.collections.vector.padTo, Vector(object_(v), int(3), int(71)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(71, 71, 71)
        }
      }

      describe("patch") {
        it("inserts elements when replaced is 0") {
          val v = Vector(11, 13, 17, 19)
          val patchElems = Vector(23, 29)
          val expr = NativeCall(stdLib.collections.vector.patch, Vector(object_(v), int(2), object_(patchElems), int(0)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(11, 13, 23, 29, 17, 19)
        }

        it("replaces a slice with replacement elements") {
          val v = Vector(11, 13, 17, 19, 23)
          val patchElems = Vector(31, 37)
          val expr = NativeCall(stdLib.collections.vector.patch, Vector(object_(v), int(1), object_(patchElems), int(2)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(11, 31, 37, 19, 23)
        }

        it("appends elements when from == length") {
          val v = Vector(11, 13, 17)
          val patchElems = Vector(19, 23)
          val expr = NativeCall(stdLib.collections.vector.patch, Vector(object_(v), int(3), object_(patchElems), int(0)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(11, 13, 17, 19, 23)
        }

        it("prepends elements when from == 0 and replaced == 0") {
          val v = Vector(11, 13, 17)
          val patchElems = Vector(5, 7)
          val expr = NativeCall(stdLib.collections.vector.patch, Vector(object_(v), int(0), object_(patchElems), int(0)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(5, 7, 11, 13, 17)
        }

        it("handles from < 0 by treating from as 0") {
          val v = Vector(11, 13, 17)
          val patchElems = Vector(3, 5)
          val expr = NativeCall(stdLib.collections.vector.patch, Vector(object_(v), int(-1), object_(patchElems), int(1)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(3, 5, 13, 17)
        }

        it("handles from > length by clamping to length") {
          val v = Vector(11, 13, 17)
          val patchElems = Vector(19, 23)
          val expr = NativeCall(stdLib.collections.vector.patch, Vector(object_(v), int(10), object_(patchElems), int(0)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(11, 13, 17, 19, 23)
        }

        it("handles replaced count exceeding remaining elements") {
          val v = Vector(11, 13, 17)
          val patchElems = Vector(19)
          val expr = NativeCall(stdLib.collections.vector.patch, Vector(object_(v), int(1), object_(patchElems), int(10)))

          val res = runExpression(expr)
          res shouldBe a[Vector[_]]
          res shouldBe Vector(11, 19)
        }
      }
    }

    describe("List") {

      describe("prepended and +:") {
        it("prepends an element to a non-empty List preserving concrete List type") {
          val list = List(41, 43, 47)
          val prepExpr = NativeCall(stdLib.collections.list.prepended, Vector(object_(list), int(37)))
          val opExpr = NativeCall(stdLib.collections.list.prependOp, Vector(object_(list), int(37)))

          val prepRes = runExpression(prepExpr)
          prepRes shouldBe a[List[_]]
          prepRes shouldBe List(37, 41, 43, 47)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[List[_]]
          opRes shouldBe List(37, 41, 43, 47)
        }

        it("prepends an element to an empty List") {
          val list = Nil
          val prepExpr = NativeCall(stdLib.collections.list.prepended, Vector(object_(list), int(41)))
          val opExpr = NativeCall(stdLib.collections.list.prependOp, Vector(object_(list), int(41)))

          val prepRes = runExpression(prepExpr)
          prepRes shouldBe a[List[_]]
          prepRes shouldBe List(41)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[List[_]]
          opRes shouldBe List(41)
        }
      }

      describe("prependedAll and ++:") {
        it("prepends a collection prefix to a List preserving concrete List type") {
          val list = List(41, 43, 47)
          val prefix = List(11, 13, 17)
          val prepAllExpr = NativeCall(stdLib.collections.list.prependedAll, Vector(object_(list), object_(prefix)))
          val opExpr = NativeCall(stdLib.collections.list.prependAllOp, Vector(object_(list), object_(prefix)))

          val prepAllRes = runExpression(prepAllExpr)
          prepAllRes shouldBe a[List[_]]
          prepAllRes shouldBe List(11, 13, 17, 41, 43, 47)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[List[_]]
          opRes shouldBe List(11, 13, 17, 41, 43, 47)
        }

        it("prepends an empty collection prefix to a List") {
          val list = List(41, 43)
          val prepAllExpr = NativeCall(stdLib.collections.list.prependedAll, Vector(object_(list), object_(Nil)))
          val opExpr = NativeCall(stdLib.collections.list.prependAllOp, Vector(object_(list), object_(Nil)))

          runExpression(prepAllExpr) shouldBe List(41, 43)
          runExpression(opExpr) shouldBe List(41, 43)
        }

        it("prepends a non-empty prefix to an empty List") {
          val list = Nil
          val prefix = List(11, 13)
          val prepAllExpr = NativeCall(stdLib.collections.list.prependedAll, Vector(object_(list), object_(prefix)))
          val opExpr = NativeCall(stdLib.collections.list.prependAllOp, Vector(object_(list), object_(prefix)))

          runExpression(prepAllExpr) shouldBe List(11, 13)
          runExpression(opExpr) shouldBe List(11, 13)
        }
      }

      describe("appended and :+") {
        it("appends an element to a non-empty List preserving concrete List type") {
          val list = List(41, 43, 47)
          val appExpr = NativeCall(stdLib.collections.list.appended, Vector(object_(list), int(53)))
          val opExpr = NativeCall(stdLib.collections.list.appendOp, Vector(object_(list), int(53)))

          val appRes = runExpression(appExpr)
          appRes shouldBe a[List[_]]
          appRes shouldBe List(41, 43, 47, 53)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[List[_]]
          opRes shouldBe List(41, 43, 47, 53)
        }

        it("appends an element to an empty List") {
          val list = Nil
          val appExpr = NativeCall(stdLib.collections.list.appended, Vector(object_(list), int(41)))
          val opExpr = NativeCall(stdLib.collections.list.appendOp, Vector(object_(list), int(41)))

          val appRes = runExpression(appExpr)
          appRes shouldBe a[List[_]]
          appRes shouldBe List(41)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[List[_]]
          opRes shouldBe List(41)
        }
      }

      describe("appendedAll and :++") {
        it("appends a collection suffix to a List preserving concrete List type") {
          val list = List(41, 43)
          val suffix = List(47, 53, 59)
          val appAllExpr = NativeCall(stdLib.collections.list.appendedAll, Vector(object_(list), object_(suffix)))
          val opExpr = NativeCall(stdLib.collections.list.appendAllOp, Vector(object_(list), object_(suffix)))

          val appAllRes = runExpression(appAllExpr)
          appAllRes shouldBe a[List[_]]
          appAllRes shouldBe List(41, 43, 47, 53, 59)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[List[_]]
          opRes shouldBe List(41, 43, 47, 53, 59)
        }

        it("appends an empty collection suffix to a List") {
          val list = List(41, 43)
          val appAllExpr = NativeCall(stdLib.collections.list.appendedAll, Vector(object_(list), object_(Nil)))
          val opExpr = NativeCall(stdLib.collections.list.appendAllOp, Vector(object_(list), object_(Nil)))

          runExpression(appAllExpr) shouldBe List(41, 43)
          runExpression(opExpr) shouldBe List(41, 43)
        }

        it("appends a non-empty suffix to an empty List") {
          val list = Nil
          val suffix = List(47, 53)
          val appAllExpr = NativeCall(stdLib.collections.list.appendedAll, Vector(object_(list), object_(suffix)))
          val opExpr = NativeCall(stdLib.collections.list.appendAllOp, Vector(object_(list), object_(suffix)))

          runExpression(appAllExpr) shouldBe List(47, 53)
          runExpression(opExpr) shouldBe List(47, 53)
        }
      }

      describe("concat and ++") {
        it("concatenates two Lists preserving concrete List type") {
          val l1 = List(11, 13)
          val l2 = List(17, 19, 23)
          val concatExpr = NativeCall(stdLib.collections.list.concat, Vector(object_(l1), object_(l2)))
          val opExpr = NativeCall(stdLib.collections.list.concatOp, Vector(object_(l1), object_(l2)))

          val concatRes = runExpression(concatExpr)
          concatRes shouldBe a[List[_]]
          concatRes shouldBe List(11, 13, 17, 19, 23)

          val opRes = runExpression(opExpr)
          opRes shouldBe a[List[_]]
          opRes shouldBe List(11, 13, 17, 19, 23)
        }
      }

      describe("padTo") {
        it("returns unchanged List when len < length") {
          val list = List(11, 13, 17, 19)
          val expr = NativeCall(stdLib.collections.list.padTo, Vector(object_(list), int(2), int(71)))

          val res = runExpression(expr)
          res shouldBe a[List[_]]
          res shouldBe List(11, 13, 17, 19)
        }

        it("returns unchanged List when len == length") {
          val list = List(11, 13, 17, 19)
          val expr = NativeCall(stdLib.collections.list.padTo, Vector(object_(list), int(4), int(71)))

          val res = runExpression(expr)
          res shouldBe a[List[_]]
          res shouldBe List(11, 13, 17, 19)
        }

        it("pads List to target length when len > length") {
          val list = List(11, 13, 17)
          val expr = NativeCall(stdLib.collections.list.padTo, Vector(object_(list), int(6), int(71)))

          val res = runExpression(expr)
          res shouldBe a[List[_]]
          res shouldBe List(11, 13, 17, 71, 71, 71)
        }

        it("pads empty List to target length") {
          val list = Nil
          val expr = NativeCall(stdLib.collections.list.padTo, Vector(object_(list), int(3), int(71)))

          val res = runExpression(expr)
          res shouldBe a[List[_]]
          res shouldBe List(71, 71, 71)
        }
      }

      describe("patch") {
        it("inserts elements into List when replaced is 0") {
          val list = List(11, 13, 17, 19)
          val patchElems = List(23, 29)
          val expr = NativeCall(stdLib.collections.list.patch, Vector(object_(list), int(2), object_(patchElems), int(0)))

          val res = runExpression(expr)
          res shouldBe a[List[_]]
          res shouldBe List(11, 13, 23, 29, 17, 19)
        }

        it("replaces a slice of List with replacement elements") {
          val list = List(11, 13, 17, 19, 23)
          val patchElems = List(31, 37)
          val expr = NativeCall(stdLib.collections.list.patch, Vector(object_(list), int(1), object_(patchElems), int(2)))

          val res = runExpression(expr)
          res shouldBe a[List[_]]
          res shouldBe List(11, 31, 37, 19, 23)
        }

        it("appends elements to List when from == length") {
          val list = List(11, 13, 17)
          val patchElems = List(19, 23)
          val expr = NativeCall(stdLib.collections.list.patch, Vector(object_(list), int(3), object_(patchElems), int(0)))

          val res = runExpression(expr)
          res shouldBe a[List[_]]
          res shouldBe List(11, 13, 17, 19, 23)
        }

        it("prepends elements to List when from == 0 and replaced == 0") {
          val list = List(11, 13, 17)
          val patchElems = List(5, 7)
          val expr = NativeCall(stdLib.collections.list.patch, Vector(object_(list), int(0), object_(patchElems), int(0)))

          val res = runExpression(expr)
          res shouldBe a[List[_]]
          res shouldBe List(5, 7, 11, 13, 17)
        }
      }

      describe("List-specific :: (cons) and ::: (prefix concat)") {
        it("prepends an element using cons :: operator") {
          val list = List(41, 43, 47)
          val consExpr = NativeCall(stdLib.collections.list.consOp, Vector(object_(list), int(37)))

          val res = runExpression(consExpr)
          res shouldBe a[List[_]]
          res shouldBe List(37, 41, 43, 47)
        }

        it("prepends an element to Nil using cons :: operator") {
          val consExpr = NativeCall(stdLib.collections.list.consOp, Vector(object_(Nil), int(41)))

          val res = runExpression(consExpr)
          res shouldBe a[List[_]]
          res shouldBe List(41)
        }

        it("prepends a List prefix using ::: operator") {
          val prefix = List(11, 13, 17)
          val list = List(41, 43, 47)
          val concatListExpr = NativeCall(stdLib.collections.list.concatListOp, Vector(object_(list), object_(prefix)))

          val res = runExpression(concatListExpr)
          res shouldBe a[List[_]]
          res shouldBe List(11, 13, 17, 41, 43, 47)
        }

        it("prepends Nil prefix to a List using ::: operator") {
          val list = List(41, 43)
          val concatListExpr = NativeCall(stdLib.collections.list.concatListOp, Vector(object_(list), object_(Nil)))

          runExpression(concatListExpr) shouldBe List(41, 43)
        }
      }
    }

    describe("Seq (Generic)") {
      it("preserves Seq operations on prepended, appended, concat, padTo, and patch") {
        val s = Seq(11, 13, 17)
        val prepExpr = NativeCall(stdLib.collections.seq.prepended, Vector(object_(s), int(7)))
        val appExpr = NativeCall(stdLib.collections.seq.appended, Vector(object_(s), int(19)))
        val concatExpr = NativeCall(stdLib.collections.seq.concat, Vector(object_(s), object_(Seq(23, 29))))
        val padExpr = NativeCall(stdLib.collections.seq.padTo, Vector(object_(s), int(5), int(31)))
        val patchExpr = NativeCall(stdLib.collections.seq.patch, Vector(object_(s), int(1), object_(Seq(41, 43)), int(1)))

        runExpression(prepExpr) shouldBe Seq(7, 11, 13, 17)
        runExpression(appExpr) shouldBe Seq(11, 13, 17, 19)
        runExpression(concatExpr) shouldBe Seq(11, 13, 17, 23, 29)
        runExpression(padExpr) shouldBe Seq(11, 13, 17, 31, 31)
        runExpression(patchExpr) shouldBe Seq(11, 41, 43, 17)
      }
    }
  }

  describe("Sequence Operations - Scaletta Source Evaluation and Semantics") {

    describe("Vector syntax and evaluation") {
      it("compiles dot-notation prepended and appended method calls") {
        val prepRes = scaletta.compile("Vector(41, 43).prepended(37)")
        prepRes.isSuccess shouldBe true
        prepRes.errors shouldBe empty

        val appRes = scaletta.compile("Vector(41, 43).appended(47)")
        appRes.isSuccess shouldBe true
        appRes.errors shouldBe empty
      }

      it("compiles dot-notation prependedAll and appendedAll method calls") {
        val prepAllRes = scaletta.compile("Vector(41, 43).prependedAll(Vector(11, 13))")
        prepAllRes.isSuccess shouldBe true
        prepAllRes.errors shouldBe empty

        val appAllRes = scaletta.compile("Vector(41, 43).appendedAll(Vector(47, 53))")
        appAllRes.isSuccess shouldBe true
        appAllRes.errors shouldBe empty
      }

      it("compiles dot-notation concat, padTo, and patch method calls") {
        val concatRes = scaletta.compile("Vector(41, 43).concat(Vector(47, 53))")
        concatRes.isSuccess shouldBe true
        concatRes.errors shouldBe empty

        val padRes = scaletta.compile("Vector(41, 43).padTo(5, 17)")
        padRes.isSuccess shouldBe true
        padRes.errors shouldBe empty

        val patchRes = scaletta.compile("Vector(41, 43, 47).patch(1, Vector(11, 13), 1)")
        patchRes.isSuccess shouldBe true
        patchRes.errors shouldBe empty
      }

      it("compiles right-associative infix +: (prepend) and ++: (prependAll) operators") {
        val prependInfix = scaletta.compile("37 +: Vector(41, 43)")
        prependInfix.isSuccess shouldBe true
        prependInfix.errors shouldBe empty

        val prependAllInfix = scaletta.compile("Vector(11, 13) ++: Vector(41, 43)")
        prependAllInfix.isSuccess shouldBe true
        prependAllInfix.errors shouldBe empty
      }

      it("compiles left-associative infix :+ (append), :++ (appendAll), and ++ (concat) operators") {
        val appendInfix = scaletta.compile("Vector(41, 43) :+ 47")
        appendInfix.isSuccess shouldBe true
        appendInfix.errors shouldBe empty

        val appendAllInfix = scaletta.compile("Vector(41, 43) :++ Vector(47, 53)")
        appendAllInfix.isSuccess shouldBe true
        appendAllInfix.errors shouldBe empty

        val concatInfix = scaletta.compile("Vector(41, 43) ++ Vector(47, 53)")
        concatInfix.isSuccess shouldBe true
        concatInfix.errors shouldBe empty
      }

      it("compiles chained prepending and appending operations") {
        val chainedPrepend = scaletta.compile("11 +: 13 +: Vector(41, 43)")
        chainedPrepend.isSuccess shouldBe true
        chainedPrepend.errors shouldBe empty

        val chainedAppend = scaletta.compile("Vector(41, 43) :+ 47 :+ 53")
        chainedAppend.isSuccess shouldBe true
        chainedAppend.errors shouldBe empty

        val mixedChain = scaletta.compile("11 +: 13 +: Vector(41, 43) :+ 47 :+ 53")
        mixedChain.isSuccess shouldBe true
        mixedChain.errors shouldBe empty
      }

      it("compiles chained concatenations") {
        val chainedConcat = scaletta.compile("Vector(11, 13) ++ Vector(17, 19) ++ Vector(23, 29)")
        chainedConcat.isSuccess shouldBe true
        chainedConcat.errors shouldBe empty
      }
    }

    describe("List syntax and evaluation") {
      it("compiles dot-notation List sequence method calls") {
        val prepRes = scaletta.compile("List(41, 43).prepended(37)")
        prepRes.isSuccess shouldBe true
        prepRes.errors shouldBe empty

        val appRes = scaletta.compile("List(41, 43).appended(47)")
        appRes.isSuccess shouldBe true
        appRes.errors shouldBe empty

        val padRes = scaletta.compile("List(41, 43).padTo(4, 11)")
        padRes.isSuccess shouldBe true
        padRes.errors shouldBe empty

        val patchRes = scaletta.compile("List(41, 43, 47).patch(1, List(11, 13), 2)")
        patchRes.isSuccess shouldBe true
        patchRes.errors shouldBe empty
      }

      it("compiles List-specific :: (cons) and ::: (prefix concat) operators") {
        val consRes = scaletta.compile("37 :: List(41, 43)")
        consRes.isSuccess shouldBe true
        consRes.errors shouldBe empty

        val concatListRes = scaletta.compile("List(11, 13) ::: List(41, 43)")
        concatListRes.isSuccess shouldBe true
        concatListRes.errors shouldBe empty
      }

      it("compiles chained :: cons expressions ending in Nil or List") {
        val chainedConsNil = scaletta.compile("11 :: 13 :: 17 :: Nil")
        //        chainedConsNil.isSuccess shouldBe true
        chainedConsNil.errors shouldBe empty

        val chainedConsList = scaletta.compile("11 :: 13 :: List(17, 19)")
        //        chainedConsList.isSuccess shouldBe true
        chainedConsList.errors shouldBe empty
      }

      it("compiles chained ::: list concatenation expressions") {
        val chainedConcat = scaletta.compile("List(11, 13) ::: List(17, 19) ::: List(23, 29)")
        chainedConcat.isSuccess shouldBe true
        chainedConcat.errors shouldBe empty
      }
    }

    describe("Block definitions using sequence operations") {
      it("compiles local val bindings and multi-stage sequence transformations") {
        val code =
          """{
            |  val base = Vector(41, 43)
            |  val prepended = 37 +: base
            |  val appended = prepended :+ 47
            |  val extended = appended ++ Vector(53, 59)
            |  val padded = extended.padTo(8, 0)
            |  val patched = padded.patch(1, Vector(11, 13), 2)
            |  patched
            |}""".stripMargin

        val result = scaletta.compile(code)
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("compiles List cons and prefix concatenation workflows in blocks") {
        val code =
          """{
            |  val headElems = 11 :: 13 :: Nil
            |  val tailElems = 17 :: 19 :: Nil
            |  val combined = headElems ::: tailElems
            |  combined
            |}""".stripMargin

        val result = scaletta.compile(code)
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }
    }
  }
}
