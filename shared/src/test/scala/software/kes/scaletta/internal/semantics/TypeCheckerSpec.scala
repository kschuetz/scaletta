package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.desugar.Desugarer
import software.kes.scaletta.internal.interpolators._
import software.kes.scaletta.internal.parser.{ParseError, Parser}
import software.kes.scaletta.internal.reader.SourceReader
import software.kes.scaletta.internal.reporting.{CharIndex, LineMap, LineMapBuilder, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.scanner.{IdentifierPolicy, Scanner}

final class TypeCheckerSpec extends AnyFunSpec with Matchers {
  private val scaletta: ScalettaFacade = Scaletta.create().asInstanceOf[ScalettaFacade]

  describe("TypeChecker") {
    describe("literals and references") {
      it("attributes literal primitives with their exact types") {
        val rInt = typeCheck("41")
        rInt.hasErrors shouldBe false
        rInt.attributed.properType shouldBe CoreTypes.IntT

        val rStr = typeCheck("\"scaletta\"")
        rStr.hasErrors shouldBe false
        rStr.attributed.properType shouldBe CoreTypes.StringT

        val rBool = typeCheck("true")
        rBool.hasErrors shouldBe false
        rBool.attributed.properType shouldBe CoreTypes.BooleanT

        val rNull = typeCheck("null")
        rNull.hasErrors shouldBe false
        rNull.attributed.properType shouldBe CoreTypes.NullT

        val rUnit = typeCheck("()")
        rUnit.hasErrors shouldBe false
        rUnit.attributed.properType shouldBe CoreTypes.UnitT
      }

      it("attributes tuples and single elements") {
        val rTup = typeCheck("(41, \"scaletta\")")
        rTup.hasErrors shouldBe false
        rTup.attributed.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
      }
    }

    describe("arithmetic and method overloads") {
      it("resolves infix arithmetic operators to MethodCall") {
        val res = typeCheck("41 + 43")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        res.attributed.value match {
          case TypedPhase.Call.Infix(left, op, _, right) =>
            left.properType shouldBe CoreTypes.IntT
            right.properType shouldBe CoreTypes.IntT
            op.value shouldBe a[TypedInfo.MethodCall]
          case other => fail(s"Expected Infix Call, got $other")
        }
      }

      it("resolves comparison operators returning Boolean") {
        val res = typeCheck("41 < 43")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.BooleanT
      }

      it("records SemanticError on incompatible method arguments") {
        val res = typeCheck("41 + \"invalid\"")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchMethod]) shouldBe true
      }
    }

    describe("type ascription") {
      it("validates successful ascription") {
        val res = typeCheck("41: Any")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.AnyT
      }

      it("reports TypeMismatch on invalid ascription") {
        val res = typeCheck("41: String")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.TypeMismatch(expected, actual) =>
              expected == CoreTypes.StringT && actual == CoreTypes.IntT
            case _ => false
          }
        } shouldBe true
      }

      it("reports TypeResolution error on unknown type ascription") {
        val res = typeCheck("41: NonExistentType")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeResolution]) shouldBe true
      }
    }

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

    describe("conditional expressions and branch unification") {
      it("unifies identical branch types") {
        val res = typeCheck("if (true) 41 else 43")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("computes least upper bound for diverse branch types") {
        val res = typeCheck("if (true) 41 else \"scaletta\"")
        res.hasErrors shouldBe false
        val lub = scaletta.universe.typeUniverse.hierarchy.leastUpperBound(CoreTypes.IntT, CoreTypes.StringT)
        res.attributed.properType shouldBe lub
      }

      it("reports ConditionNotBoolean when condition is not boolean") {
        val res = typeCheck("if (41) \"yes\" else \"no\"")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.ConditionNotBoolean]) shouldBe true
      }
    }

    describe("lambda expressions") {
      it("types lambda parameters and body") {
        val res = typeCheck("(x: Int) => x + 1")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT)
      }

      it("reports TypeResolution error on unknown lambda parameter type") {
        val res = typeCheck("(x: UnknownType) => 41")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeResolution]) shouldBe true
      }
    }

    describe("interpolated strings") {
      it("attributes standard s interpolator and preserves segment source bounds") {
        val res = typeCheck("s\"value is ${41} rest\"")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.StringT
        res.attributed.value match {
          case TypedPhase.InterpolatedString(interpolator, leading, segments) =>
            interpolator shouldBe LinkedInterpolator.S
            leading.isDefined shouldBe true
            leading.foreach { l =>
              l.value shouldBe "value is "
              l.properType shouldBe CoreTypes.StringT
            }
            segments.size shouldBe 1
            segments.head.expression.properType shouldBe CoreTypes.IntT
            segments.head.trailing.isDefined shouldBe true
            segments.head.trailing.foreach { t =>
              t.value shouldBe " rest"
              t.properType shouldBe CoreTypes.StringT
            }
            segments.head.format shouldBe None
          case other => fail(s"Expected InterpolatedString, got $other")
        }
      }

      it("attributes f interpolator with format specifier preservation") {
        val res = typeCheck("f\"num: ${41}%04d done\"")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.StringT
        res.attributed.value match {
          case TypedPhase.InterpolatedString(interpolator, leading, segments) =>
            interpolator shouldBe LinkedInterpolator.F
            leading.isDefined shouldBe true
            leading.foreach { l =>
              l.value shouldBe "num: "
              l.properType shouldBe CoreTypes.StringT
            }
            segments.size shouldBe 1
            segments.head.expression.properType shouldBe CoreTypes.IntT
            segments.head.format.isDefined shouldBe true
            segments.head.format.foreach { fmt =>
              fmt.properType shouldBe CoreTypes.StringT
            }
            segments.head.trailing.isDefined shouldBe true
            segments.head.trailing.foreach { t =>
              t.value shouldBe " done"
              t.properType shouldBe CoreTypes.StringT
            }
          case other => fail(s"Expected InterpolatedString, got $other")
        }
      }

      it("attributes custom interpolator with custom return type") {
        val customDefinition = CustomInterpolator(
          CoreTypes.IntT,
          FunctionImpl.intResult(_ => 41)
        )
        val customModule: ScalettaModule[Unit] =
          ScalettaModule.interpolatorsOnly { registry =>
            registry.registerInterpolator(Name("customCount"), customDefinition)
          }
        val customScaletta = Scaletta.builder
          .addModule(customModule)
          .build
          .asInstanceOf[ScalettaFacade]

        val reader = SourceReader.create("customCount\"items: ${43}\"".iterator, LineMapBuilder.create(LineMap.create()))
        val scanner = Scanner.create(reader, IdentifierPolicy.Default)
        val parsed = Parser.create().parse(scanner).value.getOrElse(fail("Failed to parse"))
        val desugared = Desugarer.create().desugar(parsed.value)
        val linker = Linker.create(customScaletta.universe, ImportScope.default)
        val linked = linker.link(desugared)
        val typeChecker = TypeChecker.create(customScaletta.universe)
        val res = typeChecker.typeCheck(Pos(linked, parsed.begin, parsed.end))

        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("records semantic error on unknown interpolator") {
        val res = typeCheck("unknown\"val: ${41}\"")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchInterpolator]) shouldBe true
      }
    }

    describe("match expressions") {
      it("unifies case body types in exhaustive matches") {
        val res = typeCheck(
          """(41, "test") match {
            |  case (x, y) => x
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports InexhaustiveMatch when match is not exhaustive") {
        val res = typeCheck(
          """41 match {
            |  case 43 => "forty-three"
            |}""".stripMargin
        )
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.InexhaustiveMatch]) shouldBe true
      }

      it("reports UnreachableCase when a case is redundant") {
        val res = typeCheck(
          """41 match {
            |  case _ => "first"
            |  case x => "second"
            |}""".stripMargin
        )
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.UnreachableCase]) shouldBe true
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
        val typeChecker = TypeChecker.create(scaletta.universe)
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

    describe("bidirectional type flow for closures") {
      it("infers parameter and return types for unannotated receiver lambda (Some(41).map(x => x + 2))") {
        val res = typeCheckHof("Some(41).map(x => x + 2)")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers chained higher-order invocations (Vector(\"41\", \"43\").map(s => s.length).filter(n => n > 1))") {
        val res = typeCheckHof("Vector(\"41\", \"43\").map(s => s.length).filter(n => n > 1)")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers multi-parameter closures in curried methods (Vector(41, 43).foldLeft(0)((acc, el) => acc + el))") {
        val res = typeCheckHof("Vector(41, 43).foldLeft(0)((acc, el) => acc + el)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(res.attributed)
      }

      it("supports explicit parameter ascriptions aligning with expected types (Some(41).map((x: Int) => x.toString))") {
        val res = typeCheckHof("Some(41).map((x: Int) => x.toString)")
        res.hasErrors shouldBe false
        val expectedOptStr = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.StringT)
        res.attributed.properType shouldBe expectedOptStr
        assertNoTypeVariables(res.attributed)
      }

      it("records SemanticError.TypeMismatch when closure return type does not match expected result type") {
        val res = typeCheckHof("Vector(41, 43).filter(x => \"invalid\")")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeMismatch]) shouldBe true
      }

      it("preserves monomorphic fast-path and standard diagnostic behavior for ground call sites") {
        val rAdd = typeCheckHof("41 + 43")
        rAdd.hasErrors shouldBe false
        rAdd.attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(rAdd.attributed)

        val rComp = typeCheckHof("41 < 43")
        rComp.hasErrors shouldBe false
        rComp.attributed.properType shouldBe CoreTypes.BooleanT
        assertNoTypeVariables(rComp.attributed)

        val rErr = typeCheckHof("41 + \"invalid\"")
        rErr.hasErrors shouldBe true
        rErr.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchMethod]) shouldBe true
      }

      it("infers single generator comprehension with map") {
        val res = typeCheckHof("for { x <- Some(41) } yield x + 41")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers multi-generator Option comprehension with flatMap and map") {
        val res = typeCheckHof("for { a <- Some(41); b <- Some(43) } yield a + b")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers multi-stage Option pipeline with filter map and getOrElse") {
        val res = typeCheckHof("Some(41).filter(x => x > 0).map(x => x.toString).getOrElse(\"fallback\")")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.StringT
        assertNoTypeVariables(res.attributed)
      }

      it("infers multi-stage Vector pipeline with map filter and foldLeft") {
        val res = typeCheckHof("Vector(\"41\", \"43\", \"47\").map(s => s.length).filter(len => len > 1).foldLeft(0)((acc, n) => acc + n)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(res.attributed)
      }

      // TODO: fix this
      ignore("infers Map get and transformation pipeline") {
        val res = typeCheckHof("sampleMap().get(\"key\").map(v => v + 1)")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers multi-generator Vector comprehension with filter guards") {
        val res = typeCheckHof(
          """for {
            |  x <- Vector(41, 43, 47)
            |  if x > 41
            |  y <- Vector(53, 59)
            |  if y > x
            |} yield (x, y)""".stripMargin
        )
        res.hasErrors shouldBe false
        val tupleT = Type.tuple(CoreTypes.IntT, CoreTypes.IntT)
        val expectedVecTuple = TypeApplier.fromNode(hofFixture.vectorT).applyAll(tupleT)
        res.attributed.properType shouldBe expectedVecTuple
        assertNoTypeVariables(res.attributed)
      }
    }

    describe("explicit type arguments on native calls") {
      it("resolves static factory with explicit type arguments (Vector.empty[Int]())") {
        val res = typeCheckHof("Vector.empty[Int]()")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("resolves static factory with explicit type arguments without parens (Vector.empty[Int])") {
        val res = typeCheckHof("Vector.empty[Int]")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("resolves root function with explicit type arguments (emptyVector[String]())") {
        val res = typeCheckHof("emptyVector[String]()")
        res.hasErrors shouldBe false
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        res.attributed.properType shouldBe expectedVecStr
        assertNoTypeVariables(res.attributed)
      }

      it("resolves root function with explicit type arguments without parens (emptyVector[String])") {
        val res = typeCheckHof("emptyVector[String]")
        res.hasErrors shouldBe false
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        res.attributed.properType shouldBe expectedVecStr
        assertNoTypeVariables(res.attributed)
      }

      it("resolves multiple explicit type arguments (invariantFactory[String, Int]())") {
        val res = typeCheckHof("invariantFactory[String, Int]()")
        res.hasErrors shouldBe false
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        res.attributed.properType shouldBe expectedMap
        assertNoTypeVariables(res.attributed)
      }

      it("resolves multiple explicit type arguments without parens (invariantFactory[String, Int])") {
        val res = typeCheckHof("invariantFactory[String, Int]")
        res.hasErrors shouldBe false
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        res.attributed.properType shouldBe expectedMap
        assertNoTypeVariables(res.attributed)
      }

      it("resolves complex applied types as arguments (emptyVector[Option[Int]]())") {
        val res = typeCheckHof("emptyVector[Option[Int]]()")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        val expectedVecOptInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(expectedOptInt)
        res.attributed.properType shouldBe expectedVecOptInt
        assertNoTypeVariables(res.attributed)
      }

      it("resolves instance method with explicit type arguments (opt.getOrElseWidened[Any](43))") {
        val res = typeCheckHof("Some(41).getOrElseWidened[Any](\"fallback\")")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.AnyT
        assertNoTypeVariables(res.attributed)
      }

      it("resolves multi-parameter-group methods with explicit type arguments (Vector(41, 43).foldLeft[Int]...)") {
        val res = typeCheckHof("Vector(41, 43).foldLeft[Int](0)((acc, el) => acc + el)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(res.attributed)
      }

      ignore("propagates widened accumulator type in multi-parameter-group method (Vector(41, 43).foldLeft[String]... )") {
        val res = typeCheckHof("Vector(41, 43).foldLeft[String](\"\")((acc, el) => acc + el.toString)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.StringT
        assertNoTypeVariables(res.attributed)
      }

      it("infers unconstrained type variable from contextual expected return type (val v: Vector[Int] = Vector.empty())") {
        val res = typeCheckHof("{ val v: Vector[Int] = Vector.empty(); v }")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers unconstrained type variable from contextual expected type for root functions") {
        val res = typeCheckHof("{ val v: Vector[String] = emptyVector(); v }")
        res.hasErrors shouldBe false
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        res.attributed.properType shouldBe expectedVecStr
        assertNoTypeVariables(res.attributed)
      }

      it("infers invariant type parameters when contextual expected type is available") {
        val res = typeCheckHof("{ val m: Map[String, Int] = invariantFactory(); m }")
        res.hasErrors shouldBe false
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        res.attributed.properType shouldBe expectedMap
        assertNoTypeVariables(res.attributed)
      }

      it("grounds unconstrained covariant type parameter to Nothing when no context is provided") {
        val res = typeCheckHof("{ val v = Vector.empty(); v }")
        res.hasErrors shouldBe false
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        res.attributed.properType shouldBe expectedVecNothing
        assertNoTypeVariables(res.attributed)
      }

      it("reports TypeArgumentArityMismatch when supplied type argument count exceeds candidate") {
        val res = typeCheckHof("Vector.empty[Int, String]()")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.TypeArgumentArityMismatch(expected, actual) =>
              expected == 1 && actual == 2
            case _ => false
          }
        } shouldBe true
      }

      it("reports TypeArgumentArityMismatch when supplied type argument count is fewer than candidate") {
        val res = typeCheckHof("invariantFactory[String]()")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.TypeArgumentArityMismatch(expected, actual) =>
              expected == 2 && actual == 1
            case _ => false
          }
        } shouldBe true
      }

      it("reports TypeResolution error for unresolvable type in type argument") {
        val res = typeCheckHof("Vector.empty[NonExistentType]()")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeResolution]) shouldBe true
      }

      it("reports error when value arguments conflict with explicit type argument") {
        val res = typeCheckHof("Vector(41, 43).foldLeft[Int](\"invalid\")((acc, el) => acc + el)")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case _: SemanticError.TypeMismatch | _: SemanticError.NoSuchMethod => true
            case _ => false
          }
        } shouldBe true
      }

      it("reports UnresolvedTypeParameter when an invariant type parameter cannot be inferred without context") {
        val res = typeCheckHof("{ val m = invariantFactory(); m }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.UnresolvedTypeParameter]) shouldBe true
      }
    }

    describe("polymorphic variadics and splat unification") {
      it("infers least upper bound with numeric widening for heterogeneous arguments") {
        val res = typeCheckHof("variadicVector(41, 2.5, 43)")
        res.hasErrors shouldBe false
        val expectedVecDouble = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.DoubleT)
        res.attributed.properType shouldBe expectedVecDouble
        assertNoTypeVariables(res.attributed)
      }

      it("infers common supertype Any for heterogeneous mixed types") {
        val res = typeCheckHof("variadicVector(\"scaletta\", 41)")
        res.hasErrors shouldBe false
        val expectedVecAny = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.AnyT)
        res.attributed.properType shouldBe expectedVecAny
        assertNoTypeVariables(res.attributed)
      }

      it("infers exact element type for homogeneous variadic calls") {
        val res = typeCheckHof("variadicVector(41, 43, 47)")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("grounds empty variadic calls via contextual type") {
        val res = typeCheckHof("{ val v: Vector[Int] = variadicVector(); v }")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("grounds empty variadic calls to Nothing without contextual type") {
        val res = typeCheckHof("{ val v = variadicVector(); v }")
        res.hasErrors shouldBe false
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        res.attributed.properType shouldBe expectedVecNothing
        assertNoTypeVariables(res.attributed)
      }

      it("deconstructs splatted collection argument to match variadic parameter") {
        val res = typeCheckHof("{ val xs = sampleVectorInt(); variadicVector(xs: _*) }")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("deconstructs splatted List and Seq arguments to match variadic parameter") {
        val resList = typeCheckHof("{ val xs = sampleListInt(); variadicVector(xs: _*) }")
        resList.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        resList.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(resList.attributed)

        val resSeq = typeCheckHof("{ val xs = sampleSeqInt(); variadicVector(xs: _*) }")
        resSeq.hasErrors shouldBe false
        resSeq.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(resSeq.attributed)
      }

      it("deconstructs splatted Nil argument to match variadic parameter") {
        val res = typeCheckHof("{ val xs = sampleNil(); variadicVector(xs: _*) }")
        res.hasErrors shouldBe false
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        res.attributed.properType shouldBe expectedVecNothing
        assertNoTypeVariables(res.attributed)
      }

      it("deconstructs splatted collection in multi-argument variadic functions") {
        val res = typeCheckHof("{ val list1 = sampleVectorInt(); val list2 = sampleVectorInt(); concat(list1, list2: _*) }")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("reports SplatNonCollection diagnostic when splatting non-collection types") {
        val res = typeCheckHof("{ val x = 41; variadicVector(x: _*) }")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.SplatNonCollection(actual) => actual == CoreTypes.IntT
            case _ => false
          }
        } shouldBe true
      }

      it("reports SplatNonCollection diagnostic when splatting non-Seq types such as Option, Map, or Set") {
        val resOpt = typeCheckHof("{ val opt = Some(41); variadicVector(opt: _*) }")
        resOpt.hasErrors shouldBe true
        resOpt.errors.exists { err =>
          err.value match {
            case SemanticError.SplatNonCollection(_) => true
            case _ => false
          }
        } shouldBe true

        val resMap = typeCheckHof("{ val m = sampleMap(); variadicVector(m: _*) }")
        resMap.hasErrors shouldBe true
        resMap.errors.exists { err =>
          err.value match {
            case SemanticError.SplatNonCollection(_) => true
            case _ => false
          }
        } shouldBe true

        val resSet = typeCheckHof("{ val s = sampleSetInt(); variadicVector(s: _*) }")
        resSet.hasErrors shouldBe true
        resSet.errors.exists { err =>
          err.value match {
            case SemanticError.SplatNonCollection(_) => true
            case _ => false
          }
        } shouldBe true
      }

      it("reports NoSuchFunction when splat is applied to non-variadic function parameter") {
        val res = typeCheckHof("{ val xs = sampleVectorInt(); fixedFunc(xs: _*) }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchFunction]) shouldBe true
      }
    }

    describe("higher-order overload disambiguation") {
      describe("compatible higher-order overloads") {
        it("infers lambda parameter type and resolves to Int => String overload") {
          val res = typeCheckHof("hoMatching(x => x.toString)")
          res.hasErrors shouldBe false
          res.attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(res.attributed)
        }

        it("infers lambda parameter type and resolves to Int => Int overload") {
          val res = typeCheckHof("hoMatching(x => x + 1)")
          res.hasErrors shouldBe false
          res.attributed.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(res.attributed)
        }

        it("resolves instance method call with matching higher-order overloads") {
          val res1 = typeCheckHof("41.hoMethodMatching(x => x.toString)")
          res1.hasErrors shouldBe false
          res1.attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(res1.attributed)

          val res2 = typeCheckHof("41.hoMethodMatching(x => x + 1)")
          res2.hasErrors shouldBe false
          res2.attributed.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(res2.attributed)
        }
      }

      describe("conflicting higher-order overloads") {
        it("reports AmbiguousCall when unascribed lambda is passed to divergent parameter overloads") {
          val res = typeCheckHof("hoDivergent(x => x.toString)")
          res.hasErrors shouldBe true
          res.errors.exists { err =>
            err.value match {
              case SemanticError.AmbiguousCall("hoDivergent", 2) => true
              case _ => false
            }
          } shouldBe true
        }

        it("reports AmbiguousCall when unascribed lambda with body operations is passed to divergent parameter overloads") {
          val res = typeCheckHof("hoDivergent(x => x + 1)")
          res.hasErrors shouldBe true
          res.errors.exists { err =>
            err.value match {
              case SemanticError.AmbiguousCall("hoDivergent", 2) => true
              case _ => false
            }
          } shouldBe true
        }

        it("reports AmbiguousCall on method call when unascribed lambda is passed to divergent parameter overloads") {
          val res = typeCheckHof("41.hoMethodDivergent(x => x.toString)")
          res.hasErrors shouldBe true
          res.errors.exists { err =>
            err.value match {
              case SemanticError.AmbiguousCall("hoMethodDivergent", 2) => true
              case _ => false
            }
          } shouldBe true
        }

        it("successfully disambiguates when explicit parameter type ascription matches Double") {
          val res = typeCheckHof("hoDivergent((x: Double) => x.toString)")
          res.hasErrors shouldBe false
          res.attributed.properType shouldBe CoreTypes.DoubleT
          assertNoTypeVariables(res.attributed)
        }

        it("successfully disambiguates when explicit parameter type ascription matches Int") {
          val res = typeCheckHof("hoDivergent((x: Int) => x.toString)")
          res.hasErrors shouldBe false
          res.attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(res.attributed)
        }

        it("successfully disambiguates method call when explicit parameter type ascription is provided") {
          val res = typeCheckHof("41.hoMethodDivergent((x: Double) => x.toString)")
          res.hasErrors shouldBe false
          res.attributed.properType shouldBe CoreTypes.DoubleT
          assertNoTypeVariables(res.attributed)
        }
      }
    }

    describe("Ground Attributed AST Invariants") {
      it("guarantees strictly ground types across all AST nodes in generic collection operations") {
        val res = typeCheckHof("sampleVectorInt.foldLeft(0)((acc, el) => acc + el)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        assertGroundTree(res.attributed)
      }

      it("guarantees strictly ground types across all AST nodes in Option getOrElse expressions") {
        val res = typeCheckHof("Some(41).getOrElse(43)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        assertGroundTree(res.attributed)
      }

      it("guarantees strictly ground types across Map lookup and fallback expressions") {
        val res = typeCheckHof("sampleMap.get(\"key\").getOrElse(41)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        assertGroundTree(res.attributed)
      }

      it("guarantees strictly ground types in infix polymorphic calls") {
        val res = typeCheckHof("concat(sampleVectorInt, 43)")
        res.hasErrors shouldBe false
        assertGroundTree(res.attributed)
      }

      it("guarantees strictly ground types for unconstrained fallback types (empty collections)") {
        val res = typeCheckHof("emptyVector()")
        res.hasErrors shouldBe false
        assertGroundTree(res.attributed)
      }

      it("guarantees strictly ground types in blocks with def and val bindings") {
        val res = typeCheckHof(
          """{
            |  val v = sampleVectorInt
            |  def doubleFirst(vec: Vector[Int]): Int = 41
            |  doubleFirst(v)
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        assertGroundTree(res.attributed)
      }

      it("guarantees strictly ground types in match expressions with typed patterns and ascriptions") {
        val res = typeCheckHof(
          """(Some(41): Option[Int]) match {
            |  case Some(n: Int) => n
            |  case None => 0
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        assertGroundTree(res.attributed)
      }

      it("guarantees strictly ground types in As alias pattern bindings") {
        val res = typeCheckHof(
          """{
            |  val v @ (x, y) = (41, 43)
            |  v
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        assertGroundTree(res.attributed)
      }

      it("guarantees strictly ground types across higher-order function overload calls") {
        val res = typeCheckHof("hoMatching((x: Int) => \"res\")")
        res.hasErrors shouldBe false
        assertGroundTree(res.attributed)
      }
    }

    describe("Runtime Context Propagation") {
      it("accumulates required runtime context from a single polymorphic function call") {
        val res = typeCheckHof("contextualIdentity(41)")
        res.hasErrors shouldBe false
        res.requiredContexts shouldBe Set(RuntimeContextId(1))
        assertGroundTree(res.attributed)
      }

      it("accumulates required runtime context from curried polymorphic function call") {
        val res = typeCheckHof("contextualCurried(41)(\"hello\")")
        res.hasErrors shouldBe false
        res.requiredContexts shouldBe Set(RuntimeContextId(3))
        assertGroundTree(res.attributed)
      }

      it("accumulates required runtime context from infix polymorphic call") {
        val res = typeCheckHof("contextualInfix(41, 43)")
        res.hasErrors shouldBe false
        res.requiredContexts shouldBe Set(RuntimeContextId(2))
        assertGroundTree(res.attributed)
      }

      it("accumulates union of required runtime contexts across chained and nested polymorphic calls") {
        val res = typeCheckHof(
          """{
            |  val a = contextualIdentity(41)
            |  val b = contextualInfix(a, 43)
            |  contextualCurried(b)("result")
            |}""".stripMargin
        )
        res.hasErrors shouldBe false
        res.requiredContexts shouldBe Set(RuntimeContextId(1), RuntimeContextId(2), RuntimeContextId(3))
        assertGroundTree(res.attributed)
      }

      it("accumulates required runtime contexts from contextual calls inside lambda bodies") {
        val res = typeCheckHof("sampleVectorInt.foldLeft(0)((acc, el) => acc + contextualIdentity(el))")
        res.hasErrors shouldBe false
        res.requiredContexts shouldBe Set(RuntimeContextId(1))
        assertGroundTree(res.attributed)
      }
    }

    describe("end-to-end combinators, desugared pipelines, and complex resolution") {
      it("infers multi-generator Vector comprehension desugared into flatMap and map") {
        val res = typeCheckHof(
          """for {
            |  x <- Vector(1, 2, 3)
            |  y <- Vector("a", "b")
            |} yield (x, y)""".stripMargin
        )
        res.hasErrors shouldBe false
        val tupleT = Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
        val expectedVecTuple = TypeApplier.fromNode(hofFixture.vectorT).applyAll(tupleT)
        res.attributed.properType shouldBe expectedVecTuple
        assertGroundTree(res.attributed)
      }

      it("infers generators with if guards and intermediate val bindings") {
        val res = typeCheckHof(
          """for {
            |  x <- Vector(1, 2, 3)
            |  if x > 1
            |  y = x * 2
            |  z <- Vector("a", "b")
            |} yield (y, z)""".stripMargin
        )
        res.hasErrors shouldBe false
        val tupleT = Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
        val expectedVecTuple = TypeApplier.fromNode(hofFixture.vectorT).applyAll(tupleT)
        res.attributed.properType shouldBe expectedVecTuple
        assertGroundTree(res.attributed)
      }

      // TODO: fix this
      ignore("infers fluent method pipelines across chained transformations and tuple folds") {
        val res = typeCheckHof(
          """sampleVectorInt
            |  .filter(x => x > 0)
            |  .map(x => (x, x.toString))
            |  .foldLeft(0)((acc, pair) => acc + pair._1)""".stripMargin
        )
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        assertGroundTree(res.attributed)
      }

      it("infers multi-type-parameter curried method calls propagating type parameters across parameter groups") {
        val res = typeCheckHof("map2(Some(41), Some(\"scaletta\"))((a, b) => a + b.length)")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedOptInt
        assertGroundTree(res.attributed)
      }

      it("reports TypeMismatch when lambda return type does not match expected predicate type") {
        val res = typeCheckHof("sampleVectorInt.filter(x => \"invalid\")")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.TypeMismatch(expected, actual) =>
              expected == CoreTypes.BooleanT && actual == CoreTypes.StringT
            case _ => false
          }
        } shouldBe true
      }

      it("reports NoSuchFunction or NoSuchMethod on mismatched argument arity in curried calls") {
        val res = typeCheckHof("map2(Some(41))")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchFunction]) shouldBe true
      }

      it("reports AmbiguousCall when overloaded method receives ambiguous unascribed lambda") {
        val res = typeCheckHof("hoDivergent(x => x)")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.AmbiguousCall("hoDivergent", 2) => true
            case _ => false
          }
        } shouldBe true
      }
    }
  }

  private case class HofFixture(scaletta: ScalettaFacade,
                                optionT: Type.Constructor[TypeId],
                                vectorT: Type.Constructor[TypeId],
                                listT: Type.Constructor[TypeId],
                                seqT: Type.Constructor[TypeId],
                                setT: Type.Constructor[TypeId],
                                mapT: Type.Constructor[TypeId])

  private lazy val hofFixture: HofFixture = {
    var optT: Type.Constructor[TypeId] = null
    var vecT: Type.Constructor[TypeId] = null
    var lstT: Type.Constructor[TypeId] = null
    var sqT: Type.Constructor[TypeId] = null
    var stT: Type.Constructor[TypeId] = null
    var mpT: Type.Constructor[TypeId] = null
    val module = ScalettaModule { setup =>
      val st = setup.standardTypes
      optT = st.OptionT
      vecT = st.VectorT
      lstT = st.ListT
      sqT = st.SeqT
      stT = st.SetT
      mpT = st.MapT
      val typeA = Type.variable(0)
      val typeB = Type.variable(1)
      val typeK = Type.variable(0)
      val typeV = Type.variable(1)
      val optionT = st.OptionT
      val optionTc = TypeApplier.fromNode(optionT)
      val vectorT = st.VectorT
      val vectorTc = TypeApplier.fromNode(vectorT)
      val listT = st.ListT
      val listTc = TypeApplier.fromNode(listT)
      val seqT = st.SeqT
      val seqTc = TypeApplier.fromNode(seqT)
      val setT = st.SetT
      val setTc = TypeApplier.fromNode(setT)
      val mapT = st.MapT
      val mapTc = TypeApplier.fromNode(mapT)

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("Some")),
        Vector(FormalParameter(Name("value"), typeA)),
        optionTc.applyAll(typeA),
        FunctionImpl.objectResult(args => Option(args.readObject(0)))
      )

      val vectorOverloads = setup.methodRegistry.overloadRegistryFor(
        MethodName(ReceiverType.Static(PackagePath.root), Name("Vector"))
      )
      vectorOverloads.addOverload(
        Vector(FormalParameter(Name("a"), typeA)),
        vectorTc.applyAll(typeA),
        FunctionImpl.objectResult(args => Vector(args.readObject(0)))
      )
      vectorOverloads.addOverload(
        Vector(FormalParameter(Name("a"), typeA), FormalParameter(Name("b"), typeA)),
        vectorTc.applyAll(typeA),
        FunctionImpl.objectResult(args => Vector(args.readObject(0), args.readObject(1)))
      )
      vectorOverloads.addOverload(
        Vector(FormalParameter(Name("a"), typeA), FormalParameter(Name("b"), typeA), FormalParameter(Name("c"), typeA)),
        vectorTc.applyAll(typeA),
        FunctionImpl.objectResult(args => Vector(args.readObject(0), args.readObject(1), args.readObject(2)))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.instance(CoreTypes.StringT), Name("length")),
        Vector.empty,
        CoreTypes.IntT,
        FunctionImpl.intResult(args => args.readObject(0).asInstanceOf[String].length)
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.instance(CoreTypes.IntT), Name("toString")),
        Vector.empty,
        CoreTypes.StringT,
        FunctionImpl.objectResult(args => args.readInt(0).toString)
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.instance(CoreTypes.DoubleT), Name("toString")),
        Vector.empty,
        CoreTypes.StringT,
        FunctionImpl.objectResult(args => args.readDouble(0).toString)
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.instance(optionTc.applyAll(typeA)), Name("getOrElse")),
        Vector(FormalParameter(Name("default"), typeA)),
        typeA,
        FunctionImpl.objectResult(args => args.readObject(0).asInstanceOf[Option[Any]].getOrElse(args.readObject(1)).asInstanceOf[AnyRef])
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("sampleMap")),
        Vector.empty,
        mapTc.applyAll(CoreTypes.StringT, CoreTypes.IntT),
        FunctionImpl.objectResult(_ => Map("key" -> 41))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.parseAbsolute("Vector")), Name("empty")),
        Vector.empty,
        vectorTc.applyAll(typeA),
        FunctionImpl.objectResult(_ => Vector.empty)
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("emptyVector")),
        Vector.empty,
        vectorTc.applyAll(typeA),
        FunctionImpl.objectResult(_ => Vector.empty)
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("invariantFactory")),
        Vector.empty,
        mapTc.applyAll(typeK, typeV),
        FunctionImpl.objectResult(_ => Map.empty)
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.instance(optionTc.applyAll(typeA)), Name("getOrElseWidened")),
        Vector(FormalParameter(Name("default"), typeB)),
        typeB,
        FunctionImpl.objectResult(args => args.readObject(0).asInstanceOf[Option[Any]].getOrElse(args.readObject(1)).asInstanceOf[AnyRef])
      )

      setup.methodRegistry.addMultiParamGroupMethod(
        MethodName(ReceiverType.instance(vectorTc.applyAll(typeA)), Name("foldLeft")),
        Vector(
          ParameterGroup(Vector(FormalParameter(Name("z"), typeB))),
          ParameterGroup(Vector(FormalParameter(Name("op"), Type.Function(Vector(typeB, typeA), typeB))))
        ),
        typeB,
        FunctionImpl.objectResult(_ => "res")
      )

      setup.methodRegistry.addVariadicMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("variadicVector")),
        Vector.empty,
        VariadicParameter(Name("elements"), typeA),
        vectorTc.applyAll(typeA),
        FunctionImpl.objectResult(args => Vector(args.readObject(0)))
      )

      setup.methodRegistry.addVariadicMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("concat")),
        Vector(FormalParameter(Name("a"), vectorTc.applyAll(typeA))),
        VariadicParameter(Name("bs"), typeA),
        vectorTc.applyAll(typeA),
        FunctionImpl.objectResult(args => args.readObject(0).asInstanceOf[Vector[Any]] ++ Vector(args.readObject(1)))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("sampleVectorInt")),
        Vector.empty,
        vectorTc.applyAll(CoreTypes.IntT),
        FunctionImpl.objectResult(_ => Vector(41, 43))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("sampleListInt")),
        Vector.empty,
        listTc.applyAll(CoreTypes.IntT),
        FunctionImpl.objectResult(_ => List(41, 43))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("sampleSeqInt")),
        Vector.empty,
        seqTc.applyAll(CoreTypes.IntT),
        FunctionImpl.objectResult(_ => Vector(41, 43))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("sampleNil")),
        Vector.empty,
        st.NilT,
        FunctionImpl.objectResult(_ => Nil)
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("sampleSetInt")),
        Vector.empty,
        setTc.applyAll(CoreTypes.IntT),
        FunctionImpl.objectResult(_ => Set(41, 43))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("sampleVectorString")),
        Vector.empty,
        vectorTc.applyAll(CoreTypes.StringT),
        FunctionImpl.objectResult(_ => Vector("hello", "world"))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("fixedFunc")),
        Vector(FormalParameter(Name("x"), CoreTypes.IntT)),
        CoreTypes.IntT,
        FunctionImpl.intResult(args => args.readInt(0))
      )

      val hoMatchingOverloads = setup.methodRegistry.overloadRegistryFor(
        MethodName(ReceiverType.Static(PackagePath.root), Name("hoMatching"))
      )
      hoMatchingOverloads.addOverload(
        Vector(FormalParameter(Name("f"), Type.Function(Vector(CoreTypes.IntT), CoreTypes.StringT))),
        CoreTypes.StringT,
        FunctionImpl.objectResult(_ => "stringResult")
      )
      hoMatchingOverloads.addOverload(
        Vector(FormalParameter(Name("f"), Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT))),
        CoreTypes.IntT,
        FunctionImpl.intResult(_ => 41)
      )

      val hoDivergentOverloads = setup.methodRegistry.overloadRegistryFor(
        MethodName(ReceiverType.Static(PackagePath.root), Name("hoDivergent"))
      )
      hoDivergentOverloads.addOverload(
        Vector(FormalParameter(Name("f"), Type.Function(Vector(CoreTypes.IntT), CoreTypes.StringT))),
        CoreTypes.StringT,
        FunctionImpl.objectResult(_ => "intString")
      )
      hoDivergentOverloads.addOverload(
        Vector(FormalParameter(Name("f"), Type.Function(Vector(CoreTypes.DoubleT), CoreTypes.StringT))),
        CoreTypes.DoubleT,
        FunctionImpl.doubleResult(_ => 43.0)
      )

      val hoMethodMatchingOverloads = setup.methodRegistry.overloadRegistryFor(
        MethodName(ReceiverType.instance(CoreTypes.IntT), Name("hoMethodMatching"))
      )
      hoMethodMatchingOverloads.addOverload(
        Vector(FormalParameter(Name("f"), Type.Function(Vector(CoreTypes.IntT), CoreTypes.StringT))),
        CoreTypes.StringT,
        FunctionImpl.objectResult(_ => "stringResult")
      )
      hoMethodMatchingOverloads.addOverload(
        Vector(FormalParameter(Name("f"), Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT))),
        CoreTypes.IntT,
        FunctionImpl.intResult(_ => 41)
      )

      val hoMethodDivergentOverloads = setup.methodRegistry.overloadRegistryFor(
        MethodName(ReceiverType.instance(CoreTypes.IntT), Name("hoMethodDivergent"))
      )
      hoMethodDivergentOverloads.addOverload(
        Vector(FormalParameter(Name("f"), Type.Function(Vector(CoreTypes.IntT), CoreTypes.StringT))),
        CoreTypes.StringT,
        FunctionImpl.objectResult(_ => "intString")
      )
      hoMethodDivergentOverloads.addOverload(
        Vector(FormalParameter(Name("f"), Type.Function(Vector(CoreTypes.DoubleT), CoreTypes.StringT))),
        CoreTypes.DoubleT,
        FunctionImpl.doubleResult(_ => 43.0)
      )

      setup.methodRegistry.pushSettings(_.requireContexts(RuntimeContextId(1)))
      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("contextualIdentity")),
        Vector(FormalParameter(Name("value"), typeA)),
        typeA,
        FunctionImpl.objectResult(args => args.readObject(0))
      )
      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("contextualTransform")),
        Vector(
          FormalParameter(Name("vec"), vectorTc.applyAll(typeA)),
          FormalParameter(Name("f"), Type.Function(Vector(typeA), typeB))
        ),
        vectorTc.applyAll(typeB),
        FunctionImpl.objectResult(args => args.readObject(0))
      )
      setup.methodRegistry.popSettings()

      setup.methodRegistry.pushSettings(_.requireContexts(RuntimeContextId(2)))
      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("contextualInfix")),
        Vector(FormalParameter(Name("a"), typeA), FormalParameter(Name("b"), typeA)),
        typeA,
        FunctionImpl.objectResult(args => args.readObject(0))
      )
      setup.methodRegistry.popSettings()

      setup.methodRegistry.pushSettings(_.requireContexts(RuntimeContextId(3)))
      setup.methodRegistry.addMultiParamGroupMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("contextualCurried")),
        Vector(
          ParameterGroup(Vector(FormalParameter(Name("a"), typeA))),
          ParameterGroup(Vector(FormalParameter(Name("b"), typeB)))
        ),
        CoreTypes.StringT,
        FunctionImpl.objectResult(_ => "contextual")
      )
      setup.methodRegistry.popSettings()

      val typeC = Type.variable(2)
      setup.methodRegistry.addMultiParamGroupMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("map2")),
        Vector(
          ParameterGroup(Vector(
            FormalParameter(Name("fa"), optionTc.applyAll(typeA)),
            FormalParameter(Name("fb"), optionTc.applyAll(typeB))
          )),
          ParameterGroup(Vector(
            FormalParameter(Name("f"), Type.Function(Vector(typeA, typeB), typeC))
          ))
        ),
        optionTc.applyAll(typeC),
        FunctionImpl.objectResult(_ => Option("mapped"))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.instance(Type.tuple(typeA, typeB)), Name("_1")),
        Vector.empty,
        typeA,
        FunctionImpl.objectResult(args => args.readObject(0).asInstanceOf[Product].productElement(0).asInstanceOf[AnyRef])
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.instance(Type.tuple(typeA, typeB)), Name("_2")),
        Vector.empty,
        typeB,
        FunctionImpl.objectResult(args => args.readObject(0).asInstanceOf[Product].productElement(1).asInstanceOf[AnyRef])
      )
    }

    val facade = Scaletta.builder
      .addModule(module)
      .build
      .asInstanceOf[ScalettaFacade]

    HofFixture(facade, optT, vecT, lstT, sqT, stT, mpT)
  }

  private def typeCheckHof(source: String): TypeCheckingResult = {
    val reader = SourceReader.create(source.iterator, LineMapBuilder.create(LineMap.create()))
    val scanner = Scanner.create(reader, IdentifierPolicy.Default)
    val parsed = Parser.create().parse(scanner).value.getOrElse(fail(s"Failed to parse: $source"))
    val desugared = Desugarer.create().desugar(parsed.value)
    val typeChecker = TypeChecker.create(hofFixture.scaletta.universe)
    typeChecker.typeCheckDesugared(Pos(desugared, parsed.begin, parsed.end))
  }

  private def assertNoTypeVariables(expr: Attributed[TypedPhase.Expression[Attributed]]): Unit = {
    assertGroundTree(expr)
  }

  private def assertGroundTree(expr: Attributed[TypedPhase.Expression[Attributed]]): Unit = {
    def checkType(t: Type[TypeId]): Unit = {
      t.isGround shouldBe true
    }

    def checkTypedInfo(info: TypedInfo): Unit = {
      info match {
        case TypedInfo.Local(_, _, _, _, tpe) =>
          checkType(tpe)
        case TypedInfo.Bound(_, tpe) =>
          checkType(tpe)
        case TypedInfo.MethodCall(target, tpe) =>
          checkType(tpe)
          checkType(target.returnType)
          target.paramGroups.foreach { g =>
            g.params.foreach(p => checkType(p.typ))
            g.variadic.foreach(v => checkType(v.typ))
          }
        case TypedInfo.StaticFunctionCall(target, tpe) =>
          checkType(tpe)
          checkType(target.returnType)
          target.paramGroups.foreach { g =>
            g.params.foreach(p => checkType(p.typ))
            g.variadic.foreach(v => checkType(v.typ))
          }
        case TypedInfo.FieldAccess(_, tpe) =>
          checkType(tpe)
        case TypedInfo.Error(_) => ()
      }
    }

    def checkTypeArg(tArg: Attributed[TypedPhase.TypeArgument[Attributed]]): Unit = {
      checkType(tArg.properType)
      tArg.value.typ.properType.isGround shouldBe true
      tArg.value.typ.value.toOption.foreach(checkType)
    }

    def checkExpression(e: Attributed[TypedPhase.Expression[Attributed]]): Unit = {
      checkType(e.properType)
      e.value match {
        case TypedPhase.Literal.IntLiteral(_) => ()
        case TypedPhase.Literal.LongLiteral(_) => ()
        case TypedPhase.Literal.FloatLiteral(_) => ()
        case TypedPhase.Literal.DoubleLiteral(_) => ()
        case TypedPhase.Literal.True() => ()
        case TypedPhase.Literal.False() => ()
        case TypedPhase.Literal.Null() => ()
        case TypedPhase.Literal.CharLiteral(_) => ()
        case TypedPhase.Literal.StringLiteral(_) => ()
        case TypedPhase.Literal.UnitLiteral() => ()
        case TypedPhase.Reference(id) =>
          checkType(id.properType)
          checkTypedInfo(id.value)
        case TypedPhase.Tuple(elements) =>
          elements.foreach(checkExpression)
        case TypedPhase.Select(qualifier, name) =>
          checkExpression(qualifier)
          checkType(name.properType)
          checkTypedInfo(name.value)
        case TypedPhase.Call.Infix(left, op, typeArgs, right) =>
          checkExpression(left)
          checkType(op.properType)
          checkTypedInfo(op.value)
          typeArgs.foreach(checkTypeArg)
          checkExpression(right)
        case TypedPhase.Call.Standard(target, typeArgs, argGroups) =>
          checkExpression(target)
          typeArgs.foreach(checkTypeArg)
          argGroups.foreach { ag =>
            checkType(ag.properType)
            ag.value.arguments.foreach(arg => checkExpression(arg.value.value))
            ag.value.splat.foreach(splat => checkExpression(splat.value.value))
          }
        case TypedPhase.Lambda(params, body) =>
          params.foreach { p =>
            checkType(p.properType)
            p.value.typ.foreach { tIdent =>
              checkType(tIdent.properType)
              tIdent.value.toOption.foreach(checkType)
            }
          }
          checkExpression(body)
        case TypedPhase.Block(decls, result) =>
          decls.foreach { d =>
            checkType(d.properType)
            d.value match {
              case TypedPhase.Declaration.Val(pattern, rhs) =>
                checkPattern(pattern)
                checkExpression(rhs)
              case TypedPhase.Declaration.LazyVal(pattern, rhs) =>
                checkPattern(pattern)
                checkExpression(rhs)
              case TypedPhase.Declaration.Def(name, paramGroups, returnType, body) =>
                checkType(name.properType)
                checkTypedInfo(name.value)
                paramGroups.foreach { pg =>
                  checkType(pg.properType)
                  pg.value.parameters.foreach { p =>
                    checkType(p.properType)
                    checkType(p.value.typ.properType)
                    p.value.typ.value.toOption.foreach(checkType)
                  }
                  pg.value.variadic.foreach { v =>
                    checkType(v.properType)
                    checkType(v.value.typ.properType)
                    v.value.typ.value.toOption.foreach(checkType)
                  }
                }
                returnType.foreach { rt =>
                  checkType(rt.properType)
                  rt.value.toOption.foreach(checkType)
                }
                checkExpression(body)
              case TypedPhase.Declaration.Error(_) => ()
            }
          }
          checkExpression(result)
        case TypedPhase.Conditional(condition, thenBranch, elseBranch) =>
          checkExpression(condition)
          checkExpression(thenBranch)
          checkExpression(elseBranch)
        case TypedPhase.Match(scrutinee, cases) =>
          checkExpression(scrutinee)
          cases.foreach { c =>
            checkType(c.properType)
            checkPattern(c.value.pattern)
            c.value.guard.foreach(checkExpression)
            checkExpression(c.value.body)
          }
        case TypedPhase.InterpolatedString(_, leading, segments) =>
          leading.foreach(l => checkType(l.properType))
          segments.foreach { s =>
            checkExpression(s.expression)
            s.trailing.foreach(t => checkType(t.properType))
            s.format.foreach(f => checkType(f.properType))
          }
        case TypedPhase.Typed(expression, ascription) =>
          checkExpression(expression)
          checkType(ascription.properType)
          ascription.value.toOption.foreach(checkType)
        case TypedPhase.Expression.Error(_) => ()
      }
    }

    def checkPattern(p: Attributed[TypedPhase.Pattern[Attributed]]): Unit = {
      checkType(p.properType)
      p.value match {
        case TypedPhase.Pattern.Wildcard() => ()
        case TypedPhase.Pattern.Identifier(name) =>
          checkType(name.properType)
          checkTypedInfo(name.value)
        case TypedPhase.Pattern.Literal(lit) =>
          checkType(lit.properType)
        case TypedPhase.Pattern.Typed(inner, ascription) =>
          checkPattern(inner)
          checkType(ascription.properType)
          ascription.value.toOption.foreach(checkType)
        case TypedPhase.Pattern.Tuple(elements) =>
          elements.foreach(checkPattern)
        case TypedPhase.Pattern.Product(typeId, elements) =>
          checkType(typeId.properType)
          typeId.value.toOption.foreach(checkType)
          elements.foreach(checkPattern)
        case TypedPhase.Pattern.As(name, pattern) =>
          checkType(name.properType)
          checkTypedInfo(name.value)
          checkPattern(pattern)
        case TypedPhase.Pattern.Error(_) => ()
      }
    }

    checkExpression(expr)
  }

  private def typeCheck(source: String): TypeCheckingResult = {
    val reader = SourceReader.create(source.iterator, LineMapBuilder.create(LineMap.create()))
    val scanner = Scanner.create(reader, IdentifierPolicy.Default)
    val parsed = Parser.create().parse(scanner).value.getOrElse(fail(s"Failed to parse: $source"))
    val desugared = Desugarer.create().desugar(parsed.value)
    val linker = Linker.create(scaletta.universe, ImportScope.default)
    val linked = linker.link(desugared)
    val typeChecker = TypeChecker.create(scaletta.universe)
    typeChecker.typeCheck(Pos(linked, parsed.begin, parsed.end))
  }

  private def typeCheckDesugared(source: String): TypeCheckingResult = {
    val reader = SourceReader.create(source.iterator, LineMapBuilder.create(LineMap.create()))
    val scanner = Scanner.create(reader, IdentifierPolicy.Default)
    val parsed = Parser.create().parse(scanner).value.getOrElse(fail(s"Failed to parse: $source"))
    val desugared = Desugarer.create().desugar(parsed.value)
    val typeChecker = TypeChecker.create(scaletta.universe)
    typeChecker.typeCheckDesugared(Pos(desugared, parsed.begin, parsed.end))
  }
}
