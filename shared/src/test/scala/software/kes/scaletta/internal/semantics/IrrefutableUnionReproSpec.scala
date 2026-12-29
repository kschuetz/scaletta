package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.ast.LinkedPhase
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes

final class IrrefutableUnionReproSpec extends AnyFunSpec with Matchers {
  it("rejects a typed field that only matches one tuple alternative") {
    val checker = PatternChecker.create(Scaletta.create().asInstanceOf[ScalettaFacade].universe.typeUniverse)

    def pos[A](value: A): Pos[A] = Pos(value, CharIndex(0))

    val wildcard: Pos[LinkedPhase.Pattern[Pos]] = pos(LinkedPhase.Pattern.Wildcard[Pos]())
    val typed: Pos[LinkedPhase.Pattern[Pos]] = pos(LinkedPhase.Pattern.Typed[Pos](wildcard, pos(Right(CoreTypes.LongT))))
    val pattern: Pos[LinkedPhase.Pattern[Pos]] = pos(LinkedPhase.Pattern.Tuple[Pos](Vector(typed, wildcard)))
    val target = Type.union(Type.tuple(CoreTypes.IntT, CoreTypes.BooleanT), Type.tuple(CoreTypes.LongT, CoreTypes.StringT))

    checker.checkValPatternIrrefutable(pattern, target) should not be empty
  }
}
