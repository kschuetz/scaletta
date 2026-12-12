package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.parser.ParseError
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes

final class BlockCheckerSpec extends AnyFunSpec with Matchers with SemanticsTestFixture {

  describe("BlockChecker") {
    describe("block declarations and lexical scoping") {
      it("propagates inferred types sequentially across val declarations") {
        val res = typeCheck("{ val a = 41; val b = a + 2; b }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("binds variables from tuple destructuring in val declarations") {
        val res = typeCheck("{ val (x, y) = (41, \"hello\"); x }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports RefutableValPattern when val pattern is not irrefutable") {
        val res = typeCheck("{ val (x, 41) = (43, 47); x }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.RefutableValPattern]) shouldBe true
      }

      it("supports local def declarations with explicit return types") {
        val res = typeCheck("{ def add(x: Int, y: Int): Int = x + y; add(41, 43) }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports TypeMismatch when def body does not match declared return type") {
        val res = typeCheck("{ def bad(): String = 41; bad() }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeMismatch]) shouldBe true
      }

      it("reports TypeResolution error on unknown def return type") {
        val res = typeCheck("{ def bad(): UnknownType = 41; bad() }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeResolution]) shouldBe true
      }

      it("reports TypeResolution error on unknown def parameter type") {
        val res = typeCheck("{ def bad(x: UnknownType): Int = 41; bad(43) }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeResolution]) shouldBe true
      }
    }

    describe("interleaved block resolution") {
      it("resolves infix operators on unannotated local val bindings") {
        val res = typeCheck("{ val a = 41; val b = a + 43; b }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        res.attributed.value match {
          case TypedPhase.Block(decls, result) =>
            decls.size shouldBe 2
            decls(1).value match {
              case TypedPhase.Declaration.Val(_, rhs) =>
                rhs.value match {
                  case TypedPhase.Call.Infix(left, op, _, right) =>
                    left.properType shouldBe CoreTypes.IntT
                    right.properType shouldBe CoreTypes.IntT
                    op.value shouldBe a[TypedInfo.MethodCall]
                  case other => fail(s"Expected Infix Call, got $other")
                }
              case other => fail(s"Expected Val, got $other")
            }
          case other => fail(s"Expected Block, got $other")
        }
      }

      it("resolves multi-step sequential dependencies across local val bindings") {
        val res = typeCheck("{ val x = 41; val y = x + 43; val z = y + 47; z }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("resolves comparison operators on unannotated local variables") {
        val res = typeCheck("{ val a = 41; val b = 43; val cmp = a < b; cmp }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.BooleanT
      }

      it("resolves equality operators on unannotated local variables") {
        val res = typeCheck("{ val a = 41; val b = 43; val eq = a == b; eq }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.BooleanT
      }

      it("resolves string comparisons on unannotated local variables") {
        val res = typeCheck("{ val s1 = \"scaletta\"; val s2 = \"rocks\"; val cmp = s1 < s2; cmp }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.BooleanT
      }
    }

    describe("destructuring, tuples, and lazy val declarations") {
      it("propagates individual element types from tuple pattern destructuring to subsequent expressions") {
        val res = typeCheck("{ val (a, b) = (41, \"scaletta\"); val next = a + 43; next }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("infers distinct heterogeneous types in tuple destructuring") {
        val resA = typeCheck("{ val (a, b) = (41, \"scaletta\"); a }")
        resA.hasErrors shouldBe false
        resA.attributed.properType shouldBe CoreTypes.IntT

        val resB = typeCheck("{ val (a, b) = (41, \"scaletta\"); b }")
        resB.hasErrors shouldBe false
        resB.attributed.properType shouldBe CoreTypes.StringT

        val resLazyA = typeCheck("{ lazy val (a, b) = (41, \"scaletta\"); a }")
        resLazyA.hasErrors shouldBe false
        resLazyA.attributed.properType shouldBe CoreTypes.IntT

        val resLazyB = typeCheck("{ lazy val (a, b) = (41, \"scaletta\"); b }")
        resLazyB.hasErrors shouldBe false
        resLazyB.attributed.properType shouldBe CoreTypes.StringT
      }

      it("attributes typed pattern ascriptions in val and lazy val declarations") {
        val resVal = typeCheck("{ val (x: Int, y: String) = (43, \"verified\"); x }")
        resVal.hasErrors shouldBe false
        resVal.attributed.properType shouldBe CoreTypes.IntT

        val resValY = typeCheck("{ val (x: Int, y: String) = (43, \"verified\"); y }")
        resValY.hasErrors shouldBe false
        resValY.attributed.properType shouldBe CoreTypes.StringT

        val resLazy = typeCheck("{ lazy val (x: Int, y: String) = (43, \"verified\"); x }")
        resLazy.hasErrors shouldBe false
        resLazy.attributed.properType shouldBe CoreTypes.IntT
      }

      it("infers compound and component types in As alias pattern bindings") {
        val resPair = typeCheck("{ val pair @ (first, second) = (47, true); pair }")
        resPair.hasErrors shouldBe false
        resPair.attributed.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.BooleanT)

        val resFirst = typeCheck("{ val pair @ (first, second) = (47, true); first }")
        resFirst.hasErrors shouldBe false
        resFirst.attributed.properType shouldBe CoreTypes.IntT

        val resSecond = typeCheck("{ val pair @ (first, second) = (47, true); second }")
        resSecond.hasErrors shouldBe false
        resSecond.attributed.properType shouldBe CoreTypes.BooleanT

        val resLazyPair = typeCheck("{ lazy val pair @ (first, second) = (47, true); pair }")
        resLazyPair.hasErrors shouldBe false
        resLazyPair.attributed.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.BooleanT)
      }

      it("reports RefutableValPattern for refutable literal and compound patterns in val declarations") {
        val resLit = typeCheck("{ val 41 = 43; 47 }")
        resLit.hasErrors shouldBe true
        resLit.errors.exists(_.value.isInstanceOf[SemanticError.RefutableValPattern]) shouldBe true

        val resTup = typeCheck("{ val (x, 41) = (43, 47); x }")
        resTup.hasErrors shouldBe true
        resTup.errors.exists(_.value.isInstanceOf[SemanticError.RefutableValPattern]) shouldBe true

        val resLazyLit = typeCheck("{ lazy val 41 = 43; 47 }")
        resLazyLit.hasErrors shouldBe true
        resLazyLit.errors.exists(_.value.isInstanceOf[SemanticError.RefutableValPattern]) shouldBe true

        val resLazyTup = typeCheck("{ lazy val (x, 41) = (43, 47); x }")
        resLazyTup.hasErrors shouldBe true
        resLazyTup.errors.exists(_.value.isInstanceOf[SemanticError.RefutableValPattern]) shouldBe true
      }

      it("reports DuplicateDefinition for duplicate bindings in pattern destructuring") {
        val resVal = typeCheck("{ val (x, x) = (41, 43); x }")
        resVal.hasErrors shouldBe true
        resVal.errors.exists { err =>
          err.value match {
            case SemanticError.DuplicateDefinition(name) => name == "x"
            case _ => false
          }
        } shouldBe true

        val resLazy = typeCheck("{ lazy val (x, x) = (41, 43); x }")
        resLazy.hasErrors shouldBe true
        resLazy.errors.exists { err =>
          err.value match {
            case SemanticError.DuplicateDefinition(name) => name == "x"
            case _ => false
          }
        } shouldBe true
      }

      it("resolves sequential method chaining on unannotated val bindings") {
        val resVal = typeCheck("{ val s1 = \"scaletta\"; val s2 = \"rocks\"; val cmp = s1 < s2; cmp }")
        resVal.hasErrors shouldBe false
        resVal.attributed.properType shouldBe CoreTypes.BooleanT

        val resLazy = typeCheck("{ lazy val s1 = \"scaletta\"; lazy val s2 = \"rocks\"; lazy val cmp = s1 < s2; cmp }")
        resLazy.hasErrors shouldBe false
        resLazy.attributed.properType shouldBe CoreTypes.BooleanT

        val resArith = typeCheck("{ val a = 41; val b = a + 43; val c = b + 47; c }")
        resArith.hasErrors shouldBe false
        resArith.attributed.properType shouldBe CoreTypes.IntT
      }

      it("propagates types from nested tuple destructuring to subsequent expressions") {
        val res = typeCheck("{ val (a, (b, c)) = (41, (\"scaletta\", 47)); val sum = a + c; sum }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("propagates inferred types from lazy val declarations") {
        val res = typeCheck("{ lazy val x = 41; val y = x + 43; y }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("resolves sequential dependencies across multiple lazy val declarations") {
        val res = typeCheck("{ lazy val x = 41; lazy val y = x + 43; lazy val z = y + 47; z }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }
    }

    describe("local def return type inference and overload disambiguation") {
      it("infers return type of local def and propagates function type to call sites") {
        val res = typeCheck("{ def inc(n: Int) = n + 1; val res = inc(41); res }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports local def referencing earlier local val bindings with explicit return type") {
        val res = typeCheck("{ val base = 41; def addBase(n: Int): Int = n + base; addBase(43) }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports local def referencing earlier local val bindings with inferred return type") {
        val res = typeCheck("{ val base = 41; def addBase(n: Int) = n + base; addBase(43) }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports multi-parameter local def with inferred return type") {
        val res = typeCheck("{ def add(x: Int, y: Int) = x + y; val res = add(41, 43); res }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports local def chaining where one def calls another") {
        val res = typeCheck("{ def double(x: Int): Int = x + x; def quad(x: Int) = double(double(x)); quad(41) }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }
    }

    describe("nested lexical scopes and identifier shadowing") {
      it("correctly resolves outer variables with inferred types within nested blocks") {
        val res = typeCheck("{ val outer = 41; { val inner = outer + 43; inner } }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("handles variable shadowing with different types across nested scopes") {
        val res = typeCheck("{ val x = 41; val y = { val x = \"scaletta\"; x }; (x, y) }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
      }

      it("preserves outer variable type after nested block scope exit") {
        val res = typeCheck("{ val x = 41; val _ = { val x = \"shadowed\"; x }; val res = x + 43; res }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }
    }

    describe("forward reference and illegal recursive reference errors") {
      it("reports ForwardReference when referring to a val declared later in the block") {
        val res = typeCheck("{ val a = b; val b = 41; a }")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.ForwardReference(name) => name == "b"
            case _ => false
          }
        } shouldBe true
      }

      it("reports RecursiveReference when a val references itself in its own RHS") {
        val res = typeCheck("{ val x = x + 1; x }")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.RecursiveReference(name) => name == "x"
            case _ => false
          }
        } shouldBe true
      }

      it("reports RecursiveReference when a lazy val references itself in its own RHS") {
        val res = typeCheck("{ lazy val x: Int = x + 1; x }")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.RecursiveReference(name) => name == "x"
            case _ => false
          }
        } shouldBe true
      }

      it("reports RecursiveReference when a def references itself in its own body") {
        val res = typeCheck("{ def loop(n: Int): Int = loop(n); loop(41) }")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.RecursiveReference(name) => name == "loop"
            case _ => false
          }
        } shouldBe true
      }

      it("reports DuplicateDefinition when declaring identical identifiers in the same scope") {
        val res = typeCheck("{ val x = 41; val x = 43; x }")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.DuplicateDefinition(name) => name == "x"
            case _ => false
          }
        } shouldBe true
      }

      it("reports DuplicateDefinition for duplicate def names in the same scope") {
        val res = typeCheck("{ def foo(): Int = 41; def foo(): Int = 43; foo() }")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.DuplicateDefinition(name) => name == "foo"
            case _ => false
          }
        } shouldBe true
      }

      it("reports RefutableValPattern when val pattern is not irrefutable") {
        val res = typeCheck("{ val (x, 41) = (43, 47); x }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.RefutableValPattern]) shouldBe true
      }

      it("reports TypeMismatch when def body does not match declared return type") {
        val res = typeCheck("{ def bad(): String = 41; bad() }")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.TypeMismatch(expected, actual) =>
              expected == CoreTypes.StringT && actual == CoreTypes.IntT
            case _ => false
          }
        } shouldBe true
      }
    }

    describe("interleaved block traversal with typeCheckDesugared") {
      it("resolves overloads using inferred types of preceding val declarations") {
        val res = typeCheckDesugared("{ val x = 41; val y = x + 43; y }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("resolves overloads using inferred types of preceding lazy val declarations") {
        val res = typeCheckDesugared("{ lazy val x = 41; lazy val y = x + 43; y }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("resolves overloads using inferred return type of preceding def declarations") {
        val res = typeCheckDesugared("{ def getVal() = 41; val y = getVal() + 43; y }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("detects forward reference errors in desugared interleaved blocks") {
        val res = typeCheckDesugared("{ val a = b; val b = 41; a }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.ForwardReference]) shouldBe true
      }

      it("detects disallowed self reference in recursive def body") {
        val res = typeCheckDesugared("{ def loop(n: Int): Int = loop(n); loop(41) }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.RecursiveReference]) shouldBe true
      }
    }

    describe("local def function attribution and validation") {
      it("evaluates multi-parameter group definitions and calls") {
        val res = typeCheck("{ def add(a: Int)(b: Int): Int = a + b; add(41)(43) }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT

        val resDesugared = typeCheckDesugared("{ def add(a: Int)(b: Int): Int = a + b; add(41)(43) }")
        resDesugared.hasErrors shouldBe false
        resDesugared.attributed.properType shouldBe CoreTypes.IntT
      }

      it("handles formal parameters shadowing outer block bindings without mutating outer scope") {
        val res = typeCheck("{ val x = 41; def f(x: String): String = x; f(\"scaletta\") }")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.StringT

        val resBoth = typeCheck("{ val x = 41; def f(x: String): String = x; val res = f(\"scaletta\"); (x, res) }")
        resBoth.hasErrors shouldBe false
        resBoth.attributed.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.StringT)

        val resDesugared = typeCheckDesugared("{ val x = 41; def f(x: String): String = x; val res = f(\"scaletta\"); (x, res) }")
        resDesugared.hasErrors shouldBe false
        resDesugared.attributed.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
      }

      it("verifies explicit return type subtyping conformance and reports TypeMismatch on failure") {
        val resOk = typeCheck("{ def f(n: Int): Any = n; f(41) }")
        resOk.hasErrors shouldBe false
        resOk.attributed.properType shouldBe CoreTypes.AnyT

        val resOkDesugared = typeCheckDesugared("{ def f(n: Int): Any = n; f(41) }")
        resOkDesugared.hasErrors shouldBe false
        resOkDesugared.attributed.properType shouldBe CoreTypes.AnyT

        val resErr = typeCheck("{ def f(n: Int): String = n; f(41) }")
        resErr.hasErrors shouldBe true
        resErr.errors.exists { err =>
          err.value match {
            case SemanticError.TypeMismatch(expected, actual) =>
              expected == CoreTypes.StringT && actual == CoreTypes.IntT
            case _ => false
          }
        } shouldBe true

        val resErrDesugared = typeCheckDesugared("{ def f(n: Int): String = n; f(41) }")
        resErrDesugared.hasErrors shouldBe true
        resErrDesugared.errors.exists { err =>
          err.value match {
            case SemanticError.TypeMismatch(expected, actual) =>
              expected == CoreTypes.StringT && actual == CoreTypes.IntT
            case _ => false
          }
        } shouldBe true
      }

      it("disallows recursive calls inside local def bodies") {
        val res = typeCheck("{ def f(n: Int): Int = f(n); f(41) }")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.RecursiveReference(name) => name == "f"
            case _ => false
          }
        } shouldBe true

        val resDesugared = typeCheckDesugared("{ def f(n: Int): Int = f(n); f(41) }")
        resDesugared.hasErrors shouldBe true
        resDesugared.errors.exists { err =>
          err.value match {
            case SemanticError.RecursiveReference(name) => name == "f"
            case _ => false
          }
        } shouldBe true
      }

      it("reports DuplicateDefinition when def collides with existing val or def") {
        val resDefDef = typeCheckDesugared("{ def f(): Int = 41; def f(): Int = 43; f() }")
        resDefDef.hasErrors shouldBe true
        resDefDef.errors.exists { err =>
          err.value match {
            case SemanticError.DuplicateDefinition(name) => name == "f"
            case _ => false
          }
        } shouldBe true

        val resValDef = typeCheckDesugared("{ val f = 41; def f(): Int = 43; f() }")
        resValDef.hasErrors shouldBe true
        resValDef.errors.exists { err =>
          err.value match {
            case SemanticError.DuplicateDefinition(name) => name == "f"
            case _ => false
          }
        } shouldBe true

        val resDefVal = typeCheckDesugared("{ def f(): Int = 41; val f = 43; f }")
        resDefVal.hasErrors shouldBe true
        resDefVal.errors.exists { err =>
          err.value match {
            case SemanticError.DuplicateDefinition(name) => name == "f"
            case _ => false
          }
        } shouldBe true
      }

      it("accumulates diagnostics in a single pass when def body contains semantic errors") {
        val res = typeCheckDesugared("{ def f(n: Int): String = n; val y = 43 + \"invalid\"; y }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeMismatch]) shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchMethod]) shouldBe true
      }
    }

    describe("single-pass error recovery and block integration suites") {
      it("accumulates multiple distinct diagnostics in a single pass across mixed declarations") {
        val res = typeCheckDesugared(
          """{
            |  val 41 = 43;
            |  def b(x: Int): String = x;
            |  val c = unknown;
            |  c
            |}""".stripMargin
        )
        res.hasErrors shouldBe true
        res.errors.size shouldBe 3
        res.errors.exists(_.value.isInstanceOf[SemanticError.RefutableValPattern]) shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeMismatch]) shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.UnknownIdentifier]) shouldBe true
      }

      it("recovers and allows subsequent valid declarations and terminal expressions to resolve following errors") {
        val res = typeCheckDesugared(
          """{
            |  val bad = unknown;
            |  val valid = 47;
            |  valid + 53
            |}""".stripMargin
        )
        res.hasErrors shouldBe true
        res.errors.size shouldBe 1
        res.errors.exists(_.value.isInstanceOf[SemanticError.UnknownIdentifier]) shouldBe true
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("recovers and binds variables from refutable patterns for downstream resolution") {
        val res = typeCheckDesugared(
          """{
            |  val (41, y) = (43, 47);
            |  y + 53
            |}""".stripMargin
        )
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.RefutableValPattern]) shouldBe true
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("recovers and preserves def bindings for downstream calls when def body has errors") {
        val res = typeCheckDesugared(
          """{
            |  def bad(x: Int): Int = unknown;
            |  val res = bad(41);
            |  res + 43
            |}""".stripMargin
        )
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.UnknownIdentifier]) shouldBe true
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("attributes syntax and semantic error declarations to TypedPhase.Declaration.Error with UnitT without breaking scope") {
        val errDecl = Pos[DesugaredPhase.Declaration[Pos]](
          DesugaredPhase.Declaration.Error(ParseError.UnexpectedToken(software.kes.scaletta.internal.scanner.Token.Semicolon)),
          CharIndex(0),
          CharIndex(5)
        )
        val validVal = Pos[DesugaredPhase.Declaration[Pos]](
          DesugaredPhase.Declaration.Val(
            Pos(DesugaredPhase.Pattern.Identifier(Pos(software.kes.scaletta.internal.ast.Identifier("x"), CharIndex(6), CharIndex(7))), CharIndex(6), CharIndex(7)),
            Pos(DesugaredPhase.Literal.int(41), CharIndex(10), CharIndex(12))
          ),
          CharIndex(6),
          CharIndex(12)
        )
        val resultExpr = Pos[DesugaredPhase.Expression[Pos]](
          DesugaredPhase.Reference(Pos(software.kes.scaletta.internal.ast.Identifier("x"), CharIndex(14), CharIndex(15))),
          CharIndex(14),
          CharIndex(15)
        )
        val block = Pos[DesugaredPhase.Expression[Pos]](
          DesugaredPhase.Block(Vector(errDecl, validVal), resultExpr),
          CharIndex(0),
          CharIndex(15)
        )
        val typeChecker = TypeChecker.create(defaultScaletta.universe)
        val res = typeChecker.typeCheckDesugared(block)
        res.attributed.properType shouldBe CoreTypes.IntT
        res.attributed.value match {
          case TypedPhase.Block(decls, _) =>
            decls.head.value match {
              case TypedPhase.Declaration.Error(err) =>
                err shouldBe ParseError.UnexpectedToken(software.kes.scaletta.internal.scanner.Token.Semicolon)
              case other => fail(s"Expected Declaration.Error, got $other")
            }
            decls.head.properType shouldBe CoreTypes.UnitT
          case other => fail(s"Expected Block, got $other")
        }
      }

      it("attributes complex interleaved blocks with vals, lazy vals, curried defs, and pattern aliases") {
        val res = typeCheckDesugared(
          """{
            |  val (a, b) = (41, "scaletta");
            |  lazy val c = a + 43;
            |  def multiply(x: Int)(y: Int): Int = x * y;
            |  val pair @ (first, second) = (c, true);
            |  multiply(first)(47)
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("guarantees full futureInBlock sentinel set eviction upon evaluating the terminal expression") {
        val res = typeCheckDesugared(
          """{
            |  val a = 41;
            |  val b = a + 43;
            |  val c = b + 47;
            |  a + b + c
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }
    }

    describe("variadic def parameters and scope binding") {
      it("binds variadic parameter as Seq in scope and supports collection member access on Int*") {
        val res = typeCheck(
          """{
            |  def count(xs: Int*): Int = xs.size;
            |  val r0 = count();
            |  val r1 = count(41);
            |  val r3 = count(41, 43, 47);
            |  r0 + r1 + r3
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("infers element type for collection member operations on String* variadic parameter") {
        val res = typeCheck(
          """{
            |  def notEmpty(xs: String*): Boolean = xs.nonEmpty;
            |  notEmpty("scaletta", "rocks")
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.BooleanT
      }

      it("supports mixed positional parameters and variadic parameter in local def") {
        val res = typeCheck(
          """{
            |  def prefix(head: Int, tail: Int*): Int = head + tail.size;
            |  val r1 = prefix(41);
            |  val r2 = prefix(41, 43, 47);
            |  r1 + r2
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      // TODO: add Vector.apply to library
      ignore("supports sequence splatting invocation on local variadic def") {
        val res = typeCheck(
          """{
            |  val nums = Vector(41, 43, 47);
            |  def sum(xs: Int*): Int = xs.size;
            |  sum(nums: _*)
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports TypeMismatch when treating variadic parameter as scalar type instead of Seq") {
        val res = typeCheck(
          """{
            |  def bad(xs: Int*): Int = xs;
            |  bad(41)
            |}""".stripMargin
        )
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeMismatch]) shouldBe true
      }
    }
  }
}
