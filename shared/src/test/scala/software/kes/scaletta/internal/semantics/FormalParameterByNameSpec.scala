package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.desugar.Desugarer
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}

final class FormalParameterByNameSpec extends AnyFunSpec with Matchers {
  private val scaletta: ScalettaFacade = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val desugarer: Desugarer = Desugarer.create()
  private val linker: Linker = Linker.create(scaletta.universe, ImportScope.default)
  private val typeChecker: TypeChecker = TypeChecker.create(scaletta.universe)

  private def pos[A](value: A, begin: Int, end: Int): Pos[A] =
    Pos(value, CharIndex(begin), CharIndex(end))

  describe("FormalParameter callByName preservation") {
    it("should preserve callByName = false and callByName = true through Desugarer, Linker, and TypeChecker") {
      val defName = pos(Identifier("myDef"), 4, 9)
      val intType = pos[TypeIdentifier[Pos]](TypeIdentifier.Name(pos(Identifier("Int"), 13, 16)), 13, 16)
      val boolType = pos[TypeIdentifier[Pos]](TypeIdentifier.Name(pos(Identifier("Boolean"), 21, 28)), 21, 28)

      val paramVal = pos(ParsedPhase.FormalParameter(pos(Identifier("x"), 10, 11), intType, None, callByName = false), 10, 16)
      val paramName = pos(ParsedPhase.FormalParameter(pos(Identifier("y"), 18, 19), boolType, None, callByName = true), 18, 28)
      val paramGroup = pos(ParsedPhase.FormalParameterGroup(Vector(paramVal, paramName), None), 9, 29)

      val body = pos[ParsedPhase.Expression[Pos]](ParsedPhase.Literal.int(41), 32, 34)
      val defDecl = pos[ParsedPhase.Declaration[Pos]](
        ParsedPhase.Declaration.def_(defName, Vector(paramGroup), Some(intType), body),
        0,
        34
      )
      val block = pos[ParsedPhase.Expression[Pos]](
        ParsedPhase.Block(Vector(defDecl), body),
        0,
        34
      )

      val desugared = desugarer.desugar(block)
      val desugaredDecls = desugared.value.asInstanceOf[DesugaredPhase.Block[Pos]].declarations
      val desugaredDef = desugaredDecls.head.value.asInstanceOf[DesugaredPhase.Declaration.Def[Pos]]
      val desugaredParams = desugaredDef.params.head.value.parameters
      desugaredParams(0).value.callByName shouldBe false
      desugaredParams(1).value.callByName shouldBe true

      val linked = linker.link(desugared.value)
      val linkedDecls = linked.asInstanceOf[LinkedPhase.Block[Pos]].declarations
      val linkedDef = linkedDecls.head.value.asInstanceOf[LinkedPhase.Declaration.Def[Pos]]
      val linkedParams = linkedDef.params.head.value.parameters
      linkedParams(0).value.callByName shouldBe false
      linkedParams(1).value.callByName shouldBe true

      val checked = typeChecker.typeCheck(Pos(linked, block.begin, block.end))
      checked.hasErrors shouldBe false
      val checkedDecls = checked.attributed.value.asInstanceOf[TypedPhase.Block[Attributed]].declarations
      val checkedDef = checkedDecls.head.value.asInstanceOf[TypedPhase.Declaration.Def[Attributed]]
      val checkedParams = checkedDef.params.head.value.parameters
      checkedParams(0).value.callByName shouldBe false
      checkedParams(1).value.callByName shouldBe true
    }

    it("should preserve callByName on variadic formal parameters through Linker and TypeChecker") {
      val defName = pos(Identifier("varDef"), 4, 10)
      val intType = pos[TypeIdentifier[Pos]](TypeIdentifier.Name(pos(Identifier("Int"), 14, 17)), 14, 17)

      val variadicParam = pos(ParsedPhase.FormalParameter(pos(Identifier("args"), 11, 15), intType, None, callByName = true), 11, 18)
      val paramGroup = pos(ParsedPhase.FormalParameterGroup(Vector.empty, Some(variadicParam)), 10, 19)

      val body = pos[ParsedPhase.Expression[Pos]](ParsedPhase.Literal.unit(), 22, 24)
      val defDecl = pos[ParsedPhase.Declaration[Pos]](
        ParsedPhase.Declaration.def_(defName, Vector(paramGroup), None, body),
        0,
        24
      )
      val block = pos[ParsedPhase.Expression[Pos]](
        ParsedPhase.Block(Vector(defDecl), body),
        0,
        24
      )

      val desugared = desugarer.desugar(block)
      val desugaredDecls = desugared.value.asInstanceOf[DesugaredPhase.Block[Pos]].declarations
      val desugaredDef = desugaredDecls.head.value.asInstanceOf[DesugaredPhase.Declaration.Def[Pos]]
      desugaredDef.params.head.value.variadic.get.value.callByName shouldBe true

      val linked = linker.link(desugared.value)
      val linkedDecls = linked.asInstanceOf[LinkedPhase.Block[Pos]].declarations
      val linkedDef = linkedDecls.head.value.asInstanceOf[LinkedPhase.Declaration.Def[Pos]]
      linkedDef.params.head.value.variadic.get.value.callByName shouldBe true

      val checked = typeChecker.typeCheck(Pos(linked, block.begin, block.end))
      checked.hasErrors shouldBe false
      val checkedDecls = checked.attributed.value.asInstanceOf[TypedPhase.Block[Attributed]].declarations
      val checkedDef = checkedDecls.head.value.asInstanceOf[TypedPhase.Declaration.Def[Attributed]]
      checkedDef.params.head.value.variadic.get.value.callByName shouldBe true
    }
  }
}
