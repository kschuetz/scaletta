package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api.{DiagnosticMessage, ParameterGroup, ProperType, Type, TypeId, VariadicParameter, FormalParameter => ApiFormalParameter}
import software.kes.scaletta.internal.ast.LinkedPhase._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.interpolators.LinkedInterpolator
import software.kes.scaletta.internal.reporting.{LineMap, Pos}
import software.kes.scaletta.internal.types.{TypeNameIndex, TypeResolutionError}

object SemanticDiagnostics {

  /**
   * Traverses a linked AST expression to collect all semantic and type resolution
   * errors into diagnostic messages mapped to source positions.
   */
  def collect(expression: Expression[Pos], lineMap: LineMap): Vector[DiagnosticMessage] = {
    val collector = new SemanticDiagnostics(lineMap)
    collector.collectFromExpression(expression)
  }

  /**
   * Traverses a positioned linked AST expression to collect all semantic and type resolution
   * errors into diagnostic messages mapped to source positions.
   */
  def collect(posExpression: Pos[Expression[Pos]], lineMap: LineMap): Vector[DiagnosticMessage] = {
    val collector = new SemanticDiagnostics(lineMap)
    collector.collectFromPosExpression(posExpression)
  }

  def toDiagnostic(posError: Pos[SemanticError], lineMap: LineMap): DiagnosticMessage =
    toDiagnostic(posError, lineMap, None)

  def toDiagnostic(posError: Pos[SemanticError], lineMap: LineMap, typeNameIndex: TypeNameIndex): DiagnosticMessage =
    toDiagnostic(posError, lineMap, Some(typeNameIndex))

  private def toDiagnostic(posError: Pos[SemanticError],
                           lineMap: LineMap,
                           typeNameIndex: Option[TypeNameIndex]): DiagnosticMessage = {
    val begin = lineMap.indexToPosition(posError.begin)
    val end = lineMap.indexToPosition(posError.end)
    DiagnosticMessage(formatSemanticError(posError.value, typeNameIndex), begin, end)
  }

  def toDiagnostics(errors: Vector[Pos[SemanticError]], lineMap: LineMap): Vector[DiagnosticMessage] =
    toDiagnostics(errors, lineMap, None)

  def toDiagnostics(errors: Vector[Pos[SemanticError]],
                    lineMap: LineMap,
                    typeNameIndex: TypeNameIndex): Vector[DiagnosticMessage] =
    toDiagnostics(errors, lineMap, Some(typeNameIndex))

  private def toDiagnostics(errors: Vector[Pos[SemanticError]],
                            lineMap: LineMap,
                            typeNameIndex: Option[TypeNameIndex]): Vector[DiagnosticMessage] =
    errors.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, err) =>
      acc :+ toDiagnostic(err, lineMap, typeNameIndex)
    }

  def formatSemanticError(error: SemanticError): String =
    formatSemanticError(error, None)

  def formatSemanticError(error: SemanticError, typeNameIndex: TypeNameIndex): String =
    formatSemanticError(error, Some(typeNameIndex))

  private def formatSemanticError(error: SemanticError, typeNameIndex: Option[TypeNameIndex]): String = error match {
    case SemanticError.ForwardReference(name) =>
      s"Forward reference to '$name' is not allowed"
    case SemanticError.RecursiveReference(name) =>
      s"Recursive reference to '$name' is not allowed"
    case SemanticError.UnknownIdentifier(name) =>
      s"Unknown identifier '$name'"
    case SemanticError.DuplicateDefinition(name) =>
      s"Duplicate definition of '$name'"
    case SemanticError.TypeMismatch(expected, actual) =>
      s"Type mismatch: expected ${formatType(expected, typeNameIndex, 0)}, found ${formatType(actual, typeNameIndex, 0)}"
    case SemanticError.ConditionNotBoolean(actual) =>
      s"Condition expression must be of type Boolean, but found ${formatType(actual, typeNameIndex, 0)}"
    case SemanticError.UnboundExpressionNotUnit(actual) =>
      s"Unbound expression in block must be of type Unit, but found ${formatType(actual, typeNameIndex, 0)}"
    case SemanticError.NoSuchMethod(receiverType, name, argTypes) =>
      val argsFormatted = formatTypeList(argTypes, typeNameIndex)
      s"No matching method '$name' on type ${formatType(receiverType, typeNameIndex, 0)} with arguments ($argsFormatted)"
    case SemanticError.NoSuchFunction(name, argTypes) =>
      val argsFormatted = formatTypeList(argTypes, typeNameIndex)
      s"No matching function '$name' with arguments ($argsFormatted)"
    case SemanticError.AmbiguousCall(name, candidateCount) =>
      s"Ambiguous call to '$name' ($candidateCount candidates)"
    case SemanticError.NoSuchField(receiverType, name) =>
      s"No field '$name' found on type ${formatType(receiverType, typeNameIndex, 0)}"
    case SemanticError.NotCallable(targetType) =>
      s"Expression of type ${formatType(targetType, typeNameIndex, 0)} cannot be called as a function"
    case SemanticError.NoSuchInterpolator(name) =>
      s"Unknown interpolator '$name'"
    case SemanticError.PositionalAfterNamed() =>
      "Positional arguments are not allowed after named arguments"
    case SemanticError.UnknownParameterName(paramName, targetName) =>
      s"Unknown parameter '$paramName' for '$targetName'"
    case SemanticError.DuplicateArgument(paramName) =>
      s"Duplicate argument for parameter '$paramName'"
    case SemanticError.MissingArgument(paramName, targetName) =>
      s"Missing required argument for parameter '$paramName' of '$targetName'"
    case SemanticError.TooManyArguments(targetName, expectedCount, actualCount) =>
      s"Too many arguments for '$targetName': expected $expectedCount, but got $actualCount"
    case SemanticError.LambdaArityMismatch(expectedArity, actualArity) =>
      s"Lambda arity mismatch: expected $expectedArity parameters, but found $actualArity"
    case SemanticError.RefutableValPattern(description) =>
      s"Pattern in val definition must be irrefutable: $description"
    case SemanticError.InexhaustiveMatch(description) =>
      s"Match expression is not exhaustive: $description"
    case SemanticError.UnreachableCase() =>
      "Unreachable case pattern in match expression"
    case SemanticError.UnsatisfiedContextRequirement(contextType) =>
      s"Required runtime context '${formatTypeId(contextType, typeNameIndex)}' is not satisfied"
    case SemanticError.TypeArgumentArityMismatch(expectedCount, actualCount) =>
      s"Type argument arity mismatch: expected $expectedCount, but got $actualCount"
    case SemanticError.UnresolvedTypeParameter(variable) =>
      s"Cannot resolve type parameter '${formatType(variable, typeNameIndex, 0)}' without contextual type or fallback"
    case SemanticError.SplatNonCollection(actual) =>
      s"Sequence argument (: _*) requires a collection type, but found ${formatType(actual, typeNameIndex, 0)}"
    case SemanticError.TypeResolution(error) =>
      formatTypeResolutionError(error)
  }

  def formatTypeResolutionError(error: TypeResolutionError): String = error match {
    case TypeResolutionError.UnknownType(name) =>
      s"Unknown type '$name'"
    case TypeResolutionError.AmbiguousType(name, candidateCount) =>
      s"Ambiguous type '$name' ($candidateCount candidates)"
    case TypeResolutionError.NotAProperType(name) =>
      s"Type '$name' is not a proper type"
    case TypeResolutionError.NotApplicable(name) =>
      s"Type '$name' is not applicable"
    case TypeResolutionError.WrongArity(name, expected, actual) =>
      s"Type '$name' expects $expected type arguments, but got $actual"
    case TypeResolutionError.UnknownTerm(name) =>
      s"Unknown term '$name'"
    case TypeResolutionError.AmbiguousTerm(name, candidateCount) =>
      s"Ambiguous term '$name' ($candidateCount candidates)"
    case TypeResolutionError.ForwardReference(name) =>
      s"Forward reference to '$name' is not allowed"
    case TypeResolutionError.RecursiveReference(name) =>
      s"Recursive reference to '$name' is not allowed"
    case TypeResolutionError.InvalidSingletonPath(name) =>
      s"Invalid singleton path '$name'"
  }

  def formatParameter(param: ApiFormalParameter): String =
    s"${param.name.toString}: ${formatType(param.typ)}"

  def formatVariadicParameter(variadic: VariadicParameter): String =
    s"${variadic.name.toString}: ${formatType(variadic.typ)}*"

  def formatParameterGroup(group: ParameterGroup): String = {
    val fixed = group.params.foldLeft(Vector.empty[String])((acc, p) => acc :+ formatParameter(p))
    val all = group.variadic.fold(fixed)(v => fixed :+ formatVariadicParameter(v))
    s"(${all.mkString(", ")})"
  }

  def formatTypeList(types: Vector[ProperType[TypeId]]): String =
    types.foldLeft(Vector.empty[String])((acc, t) => acc :+ formatType(t)).mkString(", ")

  def formatType(t: Type[_]): String =
    formatType(t, None, 0)

  def formatType(t: Type[_], typeNameIndex: TypeNameIndex): String =
    formatType(t, Some(typeNameIndex), 0)

  private def formatType(t: Type[_], typeNameIndex: Option[TypeNameIndex], parentPrecedence: Int): String = {
    val precedence = typePrecedence(t)
    val formatted = t match {
      case Type.Nominal(name: TypeId) => formatTypeId(name, typeNameIndex)
    case Type.Nominal(name) => name.toString
    case Type.Singleton(symbol) => symbol match {
      case TermSymbolId.Static(name) => s"${name.toString}.type"
      case TermSymbolId.Local(name, _, _) => s"$name.type"
      case other => s"$other.type"
    }
      case Type.Constructor(name: TypeId, _) => formatTypeId(name, typeNameIndex)
    case Type.Constructor(name, _) => name.toString
    case Type.Applied(constructor, arguments) =>
      val argsFormatted = arguments.toVector.foldLeft(Vector.empty[String])((acc, a) => acc :+ formatType(a.value, typeNameIndex, 0)).mkString(", ")
      s"${formatType(constructor, typeNameIndex, 0)}[$argsFormatted]"
    case Type.Function(parameters, result) =>
      val paramsFormatted = parameters.foldLeft(Vector.empty[String])((acc, p) => acc :+ formatType(p, typeNameIndex, 0)).mkString(", ")
      s"($paramsFormatted) => ${formatType(result, typeNameIndex, precedence)}"
    case Type.Tuple(elements) =>
      val elemsFormatted = elements.toVector.foldLeft(Vector.empty[String])((acc, e) => acc :+ formatType(e, typeNameIndex, 0)).mkString(", ")
      s"($elemsFormatted)"
    case Type.Union(types) =>
      types.toVector.foldLeft(Vector.empty[String])((acc, e) => acc :+ formatType(e, typeNameIndex, precedence)).mkString(" | ")
    case Type.Intersection(types) =>
      types.toVector.foldLeft(Vector.empty[String])((acc, e) => acc :+ formatType(e, typeNameIndex, precedence)).mkString(" & ")
    case Type.Unit => "Unit"
    case Type.Top => "Any"
    case Type.TopValue => "AnyVal"
    case Type.TopRef => "AnyRef"
    case Type.BottomRef => "Null"
    case Type.Bottom => "Nothing"
    case Type.Variable(_, paramIndex) => s"?$paramIndex"
  }

    if (precedence < parentPrecedence) s"($formatted)" else formatted
  }

  private def formatTypeList(types: Vector[ProperType[TypeId]], typeNameIndex: Option[TypeNameIndex]): String =
    types.foldLeft(Vector.empty[String])((acc, t) => acc :+ formatType(t, typeNameIndex, 0)).mkString(", ")

  private def formatTypeId(typeId: TypeId, typeNameIndex: Option[TypeNameIndex]): String = typeNameIndex match {
    case Some(index) =>
      index.allNames.lift(typeId.value) match {
        case Some(name) if name != null => name.toString
        case _ => typeId.toString
      }
    case None => typeId.toString
  }

  private def typePrecedence(t: Type[_]): Int = t match {
    case Type.Function(_, _) => 1
    case Type.Union(_) => 2
    case Type.Intersection(_) => 3
    case _ => 4
  }
}

/**
 * Traverses an attributed AST in the LinkedPhase to extract semantic and type errors
 * and project them into line-and-column indexed DiagnosticMessage objects for compiler reporting.
 */
final class SemanticDiagnostics private(lineMap: LineMap) {

  def collectFromPosExpression(posExpr: Pos[LinkedPhase.Expression[Pos]]): Vector[DiagnosticMessage] = {
    val interpDiag = posExpr.value match {
      case InterpolatedString(LinkedInterpolator.Error(err), _, _) =>
        Vector(toDiagnostic(posExpr, formatSemanticError(err)))
      case _ =>
        Vector.empty
    }
    interpDiag ++ collectFromExpression(posExpr.value)
  }

  def collectFromExpression(expr: LinkedPhase.Expression[Pos]): Vector[DiagnosticMessage] = {
    expr match {
      case Expression.Error(_) =>
        Vector.empty

      case Literal.IntLiteral(_) | Literal.LongLiteral(_) | Literal.FloatLiteral(_) |
           Literal.DoubleLiteral(_) | Literal.True() | Literal.False() | Literal.Null() |
           Literal.CharLiteral(_) | Literal.StringLiteral(_) | Literal.UnitLiteral() =>
        Vector.empty

      case Reference(id) =>
        collectFromIdent(id)

      case Select(qualifier, name) =>
        collectFromPosExpression(qualifier) ++ collectFromIdent(name)

      case Conditional(condition, thenBranch, elseBranch) =>
        collectFromPosExpression(condition) ++
          collectFromPosExpression(thenBranch) ++
          collectFromPosExpression(elseBranch)

      case Call.Standard(target, typeArgs, args) =>
        val targetDiag = collectFromPosExpression(target)
        val typeArgsDiag = typeArgs.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, ta) =>
          acc ++ collectFromTypeIdent(ta.value.typ)
        }
        val argsDiag = args.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, ag) =>
          acc ++ collectFromArgumentGroup(ag)
        }
        targetDiag ++ typeArgsDiag ++ argsDiag

      case Call.Infix(left, operator, typeArgs, right) =>
        val leftDiag = collectFromPosExpression(left)
        val opDiag = collectFromIdent(operator)
        val typeArgsDiag = typeArgs.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, ta) =>
          acc ++ collectFromTypeIdent(ta.value.typ)
        }
        val rightDiag = collectFromPosExpression(right)
        leftDiag ++ opDiag ++ typeArgsDiag ++ rightDiag

      case Lambda(parameters, body) =>
        val paramDiag = parameters.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, param) =>
          acc ++ collectFromIdent(param.value.name) ++
            param.value.typ.fold(Vector.empty[DiagnosticMessage])(collectFromTypeIdent)
        }
        paramDiag ++ collectFromPosExpression(body)

      case InterpolatedString(_, _, segments) =>
        segments.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, segment) =>
          acc ++ collectFromPosExpression(segment.expression)
        }

      case Typed(target, ascription) =>
        collectFromPosExpression(target) ++ collectFromTypeIdent(ascription)

      case Match(target, cases) =>
        val targetDiag = collectFromPosExpression(target)
        val casesDiag = cases.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, matchCase) =>
          acc ++ collectFromCase(matchCase)
        }
        targetDiag ++ casesDiag

      case Tuple(elements) =>
        elements.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, elem) =>
          acc ++ collectFromPosExpression(elem)
        }

      case Block(declarations, result) =>
        val declDiagnostics = declarations.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, decl) =>
          acc ++ collectFromDeclaration(decl)
        }
        declDiagnostics ++ collectFromPosExpression(result)
    }
  }

  private def collectFromDeclaration(decl: Pos[LinkedPhase.Declaration[Pos]]): Vector[DiagnosticMessage] = {
    decl.value match {
      case Declaration.Val(pattern, rhs) =>
        collectFromPattern(pattern) ++ collectFromPosExpression(rhs)

      case Declaration.LazyVal(pattern, rhs) =>
        collectFromPattern(pattern) ++ collectFromPosExpression(rhs)

      case Declaration.Def(name, parameters, returnType, rhs) =>
        val nameDiagnostics = collectFromIdent(name)
        val paramDiagnostics = parameters.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, group) =>
          acc ++ collectFromFormalParameterGroup(group)
        }
        val returnDiagnostics = returnType.fold(Vector.empty[DiagnosticMessage])(collectFromTypeIdent)
        val rhsDiagnostics = collectFromPosExpression(rhs)
        nameDiagnostics ++ paramDiagnostics ++ returnDiagnostics ++ rhsDiagnostics

      case Declaration.UnboundExpression(expr) =>
        collectFromPosExpression(expr)

      case Declaration.Error(_) =>
        Vector.empty
    }
  }

  private def collectFromPattern(pattern: Pos[LinkedPhase.Pattern[Pos]]): Vector[DiagnosticMessage] = {
    pattern.value match {
      case Pattern.Wildcard() =>
        Vector.empty

      case Pattern.Identifier(id) =>
        collectFromIdent(id)

      case Pattern.Literal(_) =>
        Vector.empty

      case Pattern.As(name, pat) =>
        collectFromIdent(name) ++ collectFromPattern(pat)

      case Pattern.Typed(pat, ascription) =>
        collectFromPattern(pat) ++ collectFromTypeIdent(ascription)

      case Pattern.Tuple(elements) =>
        elements.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, elem) =>
          acc ++ collectFromPattern(elem)
        }

      case Pattern.Product(typeId, args) =>
        val typeDiag = collectFromTypeIdent(typeId)
        val argsDiag = args.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, arg) =>
          acc ++ collectFromPattern(arg)
        }
        typeDiag ++ argsDiag

      case Pattern.Error(_) =>
        Vector.empty
    }
  }

  private def collectFromFormalParameterGroup(group: Pos[LinkedPhase.FormalParameterGroup[Pos]]): Vector[DiagnosticMessage] = {
    val paramDiagnostics = group.value.parameters.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, param) =>
      acc ++ collectFromFormalParameter(param)
    }
    val variadicDiagnostics = group.value.variadic.fold(Vector.empty[DiagnosticMessage])(collectFromFormalParameter)
    paramDiagnostics ++ variadicDiagnostics
  }

  private def collectFromFormalParameter(param: Pos[LinkedPhase.FormalParameter[Pos]]): Vector[DiagnosticMessage] = {
    val nameDiagnostics = collectFromIdent(param.value.name)
    val typeDiagnostics = collectFromTypeIdent(param.value.typ)
    val defaultDiagnostics = param.value.default.fold(Vector.empty[DiagnosticMessage])(collectFromPosExpression)
    nameDiagnostics ++ typeDiagnostics ++ defaultDiagnostics
  }

  private def collectFromArgumentGroup(group: Pos[LinkedPhase.ArgumentGroup[Pos]]): Vector[DiagnosticMessage] = {
    val argDiagnostics = group.value.arguments.foldLeft(Vector.empty[DiagnosticMessage]) { (acc, arg) =>
      acc ++ collectFromArgument(arg)
    }
    val splatDiagnostics = group.value.splat.fold(Vector.empty[DiagnosticMessage])(collectFromArgument)
    argDiagnostics ++ splatDiagnostics
  }

  private def collectFromArgument(arg: Pos[LinkedPhase.Argument[Pos]]): Vector[DiagnosticMessage] = {
    val nameDiagnostics = arg.value.name.fold(Vector.empty[DiagnosticMessage])(collectFromIdent)
    val exprDiagnostics = collectFromPosExpression(arg.value.value)
    nameDiagnostics ++ exprDiagnostics
  }

  private def collectFromCase(c: Pos[LinkedPhase.Case[Pos]]): Vector[DiagnosticMessage] = {
    val patternDiagnostics = collectFromPattern(c.value.pattern)
    val guardDiagnostics = c.value.guard.fold(Vector.empty[DiagnosticMessage])(collectFromPosExpression)
    val bodyDiagnostics = collectFromPosExpression(c.value.body)
    patternDiagnostics ++ guardDiagnostics ++ bodyDiagnostics
  }

  private def collectFromIdent(id: Pos[LinkedPhase.Ident]): Vector[DiagnosticMessage] = {
    id.value match {
      case LinkedInfo.Error(err) =>
        Vector(toDiagnostic(id, formatSemanticError(err)))
      case _ =>
        Vector.empty
    }
  }

  private def collectFromTypeIdent(typeIdent: Pos[LinkedPhase.TypeIdent[Pos]]): Vector[DiagnosticMessage] = {
    typeIdent.value match {
      case Left(err) =>
        Vector(toDiagnostic(typeIdent, formatTypeResolutionError(err)))
      case Right(_) =>
        Vector.empty
    }
  }

  private def toDiagnostic(pos: Pos[_], message: String): DiagnosticMessage = {
    val begin = lineMap.indexToPosition(pos.begin)
    val end = lineMap.indexToPosition(pos.end)
    DiagnosticMessage(message, begin, end)
  }

  private def formatSemanticError(error: SemanticError): String =
    SemanticDiagnostics.formatSemanticError(error)

  private def formatTypeList(types: Vector[ProperType[TypeId]]): String =
    SemanticDiagnostics.formatTypeList(types)

  private def formatType(t: Type[_]): String =
    SemanticDiagnostics.formatType(t)

  private def formatTypeResolutionError(error: TypeResolutionError): String =
    SemanticDiagnostics.formatTypeResolutionError(error)
}
