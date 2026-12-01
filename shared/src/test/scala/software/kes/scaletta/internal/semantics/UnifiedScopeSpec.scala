package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api.{ProperType, Type, TypeId}

final class UnifiedScopeSpec extends AnyFunSpec with Matchers {

  private val typeInt: ProperType[TypeId] = Type.nominal(TypeId(3))
  private val typeString: ProperType[TypeId] = Type.nominal(TypeId(5))
  private val typeBoolean: ProperType[TypeId] = Type.nominal(TypeId(7))

  describe("UnifiedScope") {

    it("should keep empty-scope invariants") {
      val scope = UnifiedScope.empty

      scope.depth shouldBe 0
      scope.lookup("x") shouldBe None
      scope.lookup("alpha") shouldBe None
      scope.isFutureInBlock("x") shouldBe false
      scope.isDisallowedSelfRef("x") shouldBe false
    }

    it("should assign sequential slot indices starting from 0 in the top frame") {
      val scope0 = UnifiedScope.empty.pushFrame()
      val (bindingA, scope1) = scope0.bind("a", LocalBindingKind.Val, Some(typeInt))
      val (bindingB, scope2) = scope1.bind("b", LocalBindingKind.LazyVal, Some(typeString))
      val (bindingC, scope3) = scope2.bind("c", LocalBindingKind.Def)

      bindingA.slot shouldBe 0
      bindingB.slot shouldBe 1
      bindingC.slot shouldBe 2

      scope3.lookup("a") shouldBe Some((0, bindingA))
      scope3.lookup("b") shouldBe Some((0, bindingB))
      scope3.lookup("c") shouldBe Some((0, bindingC))
    }

    it("should resolve lexical coordinates by relative frame depth") {
      val (_, outer) = UnifiedScope.empty.bind("outer", LocalBindingKind.Val, Some(typeInt))
      val (_, middle) = outer.pushFrame().bind("middle", LocalBindingKind.Parameter, Some(typeString))
      val (_, inner) = middle.pushFrame().bind("inner", LocalBindingKind.PatternBinding, Some(typeBoolean))

      inner.depth shouldBe 3
      inner.lookup("inner").fold(-1)(_._1) shouldBe 0
      inner.lookup("middle").fold(-1)(_._1) shouldBe 1
      inner.lookup("outer").fold(-1)(_._1) shouldBe 2
      inner.lookup("missing") shouldBe None
    }

    it("should resolve a shadowed identifier to the inner binding at depth 0") {
      val (outerX, outer) = UnifiedScope.empty.bind("x", LocalBindingKind.Val, Some(typeInt))
      val (outerY, outerWithY) = outer.bind("y", LocalBindingKind.Val, Some(typeString))
      val (innerX, inner) = outerWithY.pushFrame().bind("x", LocalBindingKind.PatternBinding, Some(typeBoolean))

      inner.lookup("x") shouldBe Some((0, innerX))
      inner.lookup("y") shouldBe Some((1, outerY))
      outerWithY.lookup("x") shouldBe Some((0, outerX))
    }

    it("should track sentinel sets and evict a name when it is bound") {
      val pending = ScopeFrame(
        bindings = Vector.empty,
        futureInBlock = Set("a", "b"),
        disallowedSelfRefs = Set("a")
      )
      val before = UnifiedScope.empty.pushFrame(pending)

      before.isFutureInBlock("a") shouldBe true
      before.isFutureInBlock("b") shouldBe true
      before.isDisallowedSelfRef("a") shouldBe true
      before.isDisallowedSelfRef("b") shouldBe false

      val (_, afterA) = before.bind("a", LocalBindingKind.Val, Some(typeInt))

      afterA.isFutureInBlock("a") shouldBe false
      afterA.isDisallowedSelfRef("a") shouldBe false
      afterA.isFutureInBlock("b") shouldBe true
      afterA.lookup("a").fold(-1)(_._1) shouldBe 0
    }

    it("should restore parent depth and hide local bindings after popFrame") {
      val (_, outer) = UnifiedScope.empty.bind("outer", LocalBindingKind.Val, Some(typeInt))
      val (local, inner) = outer.pushFrame().bind("local", LocalBindingKind.Val, Some(typeString))

      inner.depth shouldBe 2
      inner.lookup("local") shouldBe Some((0, local))
      inner.lookup("outer").fold(-1)(_._1) shouldBe 1

      val (popped, restored) = inner.popFrame
      popped.isDefined shouldBe true
      restored.depth shouldBe 1
      restored.lookup("local") shouldBe None
      restored.lookup("outer").fold(-1)(_._1) shouldBe 0
    }

    it("should leave the previous scope unchanged after bind and pushFrame") {
      val original = UnifiedScope.empty.pushFrame()
      val (binding, bound) = original.bind("x", LocalBindingKind.Val, Some(typeInt))
      val nested = bound.pushFrame()

      original.depth shouldBe 1
      original.lookup("x") shouldBe None
      bound.lookup("x") shouldBe Some((0, binding))
      nested.depth shouldBe 2
      bound.depth shouldBe 1
    }

    it("should evict multiple pending names when addBindings is applied") {
      val pending = ScopeFrame(
        bindings = Vector.empty,
        futureInBlock = Set("p", "q", "r"),
        disallowedSelfRefs = Set("p", "q")
      )
      val first = UnifiedScopeBinding("p", slot = 0, LocalBindingKind.Val, Some(typeInt))
      val second = UnifiedScopeBinding("q", slot = 1, LocalBindingKind.Val, Some(typeString))
      val updated = pending.addBindings(Vector(first, second))

      updated.slotCount shouldBe 2
      updated.futureInBlock shouldBe Set("r")
      updated.disallowedSelfRefs shouldBe Set.empty
      updated.findBinding("p") shouldBe Some(first)
      updated.findBinding("q") shouldBe Some(second)
    }

    it("should return None when popping an empty scope") {
      val (popped, remaining) = UnifiedScope.empty.popFrame

      popped shouldBe None
      remaining shouldBe UnifiedScope.empty
      remaining.depth shouldBe 0
    }
  }
}
