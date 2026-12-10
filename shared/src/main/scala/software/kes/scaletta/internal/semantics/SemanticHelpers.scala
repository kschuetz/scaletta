package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.builtins.ResolutionError
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.types.TypeResolutionError

private[semantics] object SemanticHelpers {
  def attrIdent(info: TypedInfo,
                begin: CharIndex,
                end: CharIndex,
                tpe: ProperType[TypeId]): Attributed[TypedPhase.Ident] =
    Attributed[TypedPhase.Ident](info, begin, end, tpe)

  def attrTypeIdent(typ: Either[TypeResolutionError, ProperType[TypeId]],
                    begin: CharIndex,
                    end: CharIndex,
                    tpe: ProperType[TypeId]): Attributed[TypedPhase.TypeIdent[Attributed]] =
    Attributed[TypedPhase.TypeIdent[Attributed]](typ, begin, end, tpe)

  def makeErrorIdent(err: SemanticError,
                     begin: CharIndex,
                     end: CharIndex): Attributed[TypedPhase.Ident] = {
    val typedInfo = TypedInfo.Error(err)
    attrIdent(typedInfo, begin, end, CoreTypes.NothingT)
  }

  def reportErrorIdent(err: SemanticError,
                       begin: CharIndex,
                       end: CharIndex,
                       state: TypeCheckerState): (Attributed[TypedPhase.Ident], TypeCheckerState) = {
    val s1 = state.addError(Pos(err, begin, end))
    (makeErrorIdent(err, begin, end), s1)
  }

  def checkTypeIdent(typeIdent: Pos[LinkedPhase.TypeIdent[Pos]],
                     state: TypeCheckerState,
                     fallback: ProperType[TypeId] = CoreTypes.NothingT): (ProperType[TypeId], Attributed[TypedPhase.TypeIdent[Attributed]], TypeCheckerState) = {
    typeIdent.value match {
      case Right(tpe) =>
        (tpe, attrTypeIdent(Right(tpe), typeIdent.begin, typeIdent.end, tpe), state)
      case Left(err) =>
        val sErr = state.addError(Pos(SemanticError.TypeResolution(err), typeIdent.begin, typeIdent.end))
        (fallback, attrTypeIdent(Left(err), typeIdent.begin, typeIdent.end, CoreTypes.NothingT), sErr)
    }
  }

  def toSemanticError(resError: ResolutionError,
                      name: String,
                      argTypes: Vector[ProperType[TypeId]],
                      receiverType: Option[ProperType[TypeId]] = None,
                      candidateCount: Int = 0): SemanticError = resError match {
    case ResolutionError.NotFound =>
      receiverType match {
        case Some(recv) => SemanticError.NoSuchMethod(recv, name, argTypes)
        case None => SemanticError.NoSuchFunction(name, argTypes)
      }
    case ResolutionError.Ambiguous =>
      SemanticError.AmbiguousCall(name, candidateCount)
    case ResolutionError.UnresolvedTypeParameter(paramName) =>
      SemanticError.UnresolvedTypeParameter(paramName)
  }

  def attrNamespaceQualifier(expr: Pos[LinkedPhase.Expression[Pos]]): Attributed[TypedPhase.Expression[Attributed]] = {
    expr.value match {
      case LinkedPhase.Reference(id) =>
        val attrId = attrIdent(TypedInfo.Local(0, 0, id.value.toString, LocalBindingKind.Val, CoreTypes.UnitT), id.begin, id.end, CoreTypes.UnitT)
        Attributed(TypedPhase.Reference(attrId), expr.begin, expr.end, CoreTypes.UnitT)
      case LinkedPhase.Select(q, n) =>
        val attrQ = attrNamespaceQualifier(q)
        val attrN = attrIdent(TypedInfo.FieldAccess(n.value.toString, CoreTypes.UnitT), n.begin, n.end, CoreTypes.UnitT)
        Attributed(TypedPhase.Select(attrQ, attrN), expr.begin, expr.end, CoreTypes.UnitT)
      case _ =>
        Attributed(TypedPhase.Literal.UnitLiteral(), expr.begin, expr.end, CoreTypes.UnitT)
    }
  }
}
