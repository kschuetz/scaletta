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

  def errorFromExpression(expr: Attributed[TypedPhase.Expression[Attributed]]): Option[SemanticError] = expr.value match {
    case TypedPhase.Typed(inner, _) => errorFromExpression(inner)
    case TypedPhase.Block(_, result) => errorFromExpression(result)
    case TypedPhase.Reference(id) => errorFromTypedInfo(id.value)
    case TypedPhase.Select(_, name) => errorFromTypedInfo(name.value)
    case TypedPhase.Call.Standard(target, _, _) => errorFromExpression(target)
    case TypedPhase.Call.Infix(_, operation, _, _) => errorFromTypedInfo(operation.value)
    case _ => None
  }

  private def errorFromTypedInfo(info: TypedInfo): Option[SemanticError] = info match {
    case TypedInfo.Error(err) => Some(err)
    case _ => None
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

  /**
   * Recursively extracts all identifier binding names introduced by a desugared pattern.
   */
  def extractPatternVarNames(pattern: Pos[DesugaredPhase.Pattern[Pos]]): Vector[String] =
    pattern.value match {
      case DesugaredPhase.Pattern.Identifier(name) =>
        Vector(name.value.name)
      case DesugaredPhase.Pattern.Wildcard() =>
        Vector.empty
      case DesugaredPhase.Pattern.Literal(_) =>
        Vector.empty
      case DesugaredPhase.Pattern.As(name, inner) =>
        name.value.name +: extractPatternVarNames(inner)
      case DesugaredPhase.Pattern.Typed(inner, _) =>
        extractPatternVarNames(inner)
      case DesugaredPhase.Pattern.Tuple(elements) =>
        elements.foldLeft(Vector.empty[String]) { (acc, el) =>
          acc ++ extractPatternVarNames(el)
        }
      case DesugaredPhase.Pattern.Product(_, args) =>
        args.foldLeft(Vector.empty[String]) { (acc, arg) =>
          acc ++ extractPatternVarNames(arg)
        }
      case DesugaredPhase.Pattern.Error(_) =>
        Vector.empty
    }

  /**
   * Gathers all top-level identifier names declared within a desugared declaration.
   */
  def declaredNamesIn(decl: Pos[DesugaredPhase.Declaration[Pos]]): Set[String] =
    decl.value match {
      case DesugaredPhase.Declaration.Val(pattern, _) =>
        extractPatternVarNames(pattern).toSet
      case DesugaredPhase.Declaration.LazyVal(pattern, _) =>
        extractPatternVarNames(pattern).toSet
      case DesugaredPhase.Declaration.Def(name, _, _, _) =>
        Set(name.value.name)
      case DesugaredPhase.Declaration.UnboundExpression(_) =>
        Set.empty
      case DesugaredPhase.Declaration.Error(_) =>
        Set.empty
    }
}
