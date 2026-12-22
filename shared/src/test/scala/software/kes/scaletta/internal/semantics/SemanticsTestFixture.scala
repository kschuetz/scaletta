package software.kes.scaletta.internal.semantics

import org.scalatest.Assertions.fail
import org.scalatest.matchers.should.Matchers._
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.desugar.Desugarer
import software.kes.scaletta.internal.parser.Parser
import software.kes.scaletta.internal.reader.SourceReader
import software.kes.scaletta.internal.reporting.{LineMap, LineMapBuilder, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.scanner.{IdentifierPolicy, Scanner}
import software.kes.scaletta.internal.{ScalettaFacade, Universe}
import software.kes.scaletta.testsupport.{DiagnosticMatchers, DiagnosticTestOps}

object HofFixture {
  def create(): HofFixture = {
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

      setup.methodRegistry.addMultiParamGroupMethod(
        MethodName(ReceiverType.instance(vectorTc.applyAll(typeA)), Name("foldRight")),
        Vector(
          ParameterGroup(Vector(FormalParameter(Name("z"), typeB))),
          ParameterGroup(Vector(FormalParameter(Name("op"), Type.Function(Vector(typeA, typeB), typeB))))
        ),
        typeB,
        FunctionImpl.objectResult(_ => "res")
      )

      setup.methodRegistry.addMultiParamGroupMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("applyTwice")),
        Vector(
          ParameterGroup(Vector(FormalParameter(Name("x"), typeA))),
          ParameterGroup(Vector(FormalParameter(Name("f"), Type.Function(Vector(typeA), typeA))))
        ),
        typeA,
        FunctionImpl.objectResult(args => args.readObject(0))
      )

      setup.methodRegistry.addVariadicMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("variadicVector")),
        Vector.empty,
        VariadicParameter(Name("elements"), typeA),
        vectorTc.applyAll(typeA),
        FunctionImpl.objectResult(args => Vector(args.readObject(0)))
      )

      setup.methodRegistry.addVariadicMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("variadicList")),
        Vector.empty,
        VariadicParameter(Name("elements"), typeA),
        listTc.applyAll(typeA),
        FunctionImpl.objectResult(args => List(args.readObject(0)))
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
        MethodName(ReceiverType.Static(PackagePath.root), Name("sampleListString")),
        Vector.empty,
        listTc.applyAll(CoreTypes.StringT),
        FunctionImpl.objectResult(_ => List("hello", "world"))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("fixedFunc")),
        Vector(FormalParameter(Name("x"), CoreTypes.IntT)),
        CoreTypes.IntT,
        FunctionImpl.intResult(args => args.readInt(0))
      )

      setup.methodRegistry.addMultiParamGroupMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("whenTrue")),
        Vector(
          ParameterGroup(Vector(FormalParameter(Name("cond"), CoreTypes.BooleanT))),
          ParameterGroup(Vector(FormalParameter.byName(Name("action"), CoreTypes.UnitT)))
        ),
        CoreTypes.UnitT,
        FunctionImpl.unitResult(_ => ())
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("logIf")),
        Vector(
          FormalParameter(Name("level"), CoreTypes.IntT),
          FormalParameter.byName(Name("msg"), CoreTypes.StringT)
        ),
        CoreTypes.UnitT,
        FunctionImpl.unitResult(_ => ())
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.instance(optionTc.applyAll(typeA)), Name("orElse")),
        Vector(FormalParameter.byName(Name("default"), optionTc.applyAll(typeA))),
        optionTc.applyAll(typeA),
        FunctionImpl.objectResult(args => args.readObject(0).asInstanceOf[Option[Any]].orElse(args.readObject(1).asInstanceOf[Option[Any]]))
      )

      setup.methodRegistry.addMethod(
        MethodName(ReceiverType.instance(CoreTypes.BooleanT), Name("orElseBoolean")),
        Vector(FormalParameter.byName(Name("other"), CoreTypes.BooleanT)),
        CoreTypes.BooleanT,
        FunctionImpl.booleanResult(args => args.readBoolean(0) || args.readBoolean(1))
      )

      setup.methodRegistry.addVariadicMethod(
        MethodName(ReceiverType.Static(PackagePath.root), Name("byNameVariadic")),
        Vector.empty,
        VariadicParameter.byName(Name("elements"), CoreTypes.IntT),
        CoreTypes.IntT,
        FunctionImpl.intResult(_ => 41)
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

      val fixedAndVarOverloads = setup.methodRegistry.overloadRegistryFor(
        MethodName(ReceiverType.Static(PackagePath.root), Name("fixedAndVarOverload"))
      )
      fixedAndVarOverloads.addOverload(
        Vector(FormalParameter(Name("msg"), CoreTypes.StringT)),
        CoreTypes.StringT,
        FunctionImpl.objectResult(args => args.readObject(0))
      )
      fixedAndVarOverloads.addVariadicOverload(
        Vector.empty,
        VariadicParameter(Name("parts"), CoreTypes.StringT),
        CoreTypes.IntT,
        FunctionImpl.intResult(_ => 41)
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

  lazy val default: HofFixture = create()
}

final case class HofFixture(scaletta: ScalettaFacade,
                            optionT: Type.Constructor[TypeId],
                            vectorT: Type.Constructor[TypeId],
                            listT: Type.Constructor[TypeId],
                            seqT: Type.Constructor[TypeId],
                            setT: Type.Constructor[TypeId],
                            mapT: Type.Constructor[TypeId])

object SemanticsTestFixture {
  lazy val defaultScaletta: ScalettaFacade = Scaletta.create().asInstanceOf[ScalettaFacade]
  lazy val defaultHofFixture: HofFixture = HofFixture.default

  def parse(source: String): Pos[ParsedPhase.Expression[Pos]] = {
    val reader = SourceReader.create(source.iterator, LineMapBuilder.create(LineMap.create()))
    val scanner = Scanner.create(reader, IdentifierPolicy.Default)
    Parser.create().parse(scanner).value.getOrElse(fail(s"Failed to parse: $source"))
  }

  def parseAndDesugar(source: String): Pos[DesugaredPhase.Expression[Pos]] = {
    val parsed = parse(source)
    val desugared = Desugarer.create().desugar(parsed.value)
    Pos(desugared, parsed.begin, parsed.end)
  }

  def typeCheck(source: String, universe: Universe = defaultScaletta.universe): TypeCheckingResult = {
    val desugared = parseAndDesugar(source)
    val linker = Linker.create(universe, ImportScope.default)
    val linked = linker.link(desugared.value)
    val typeChecker = TypeChecker.create(universe)
    typeChecker.typeCheck(Pos(linked, desugared.begin, desugared.end))
  }

  def typeCheckDesugared(source: String, universe: Universe = defaultScaletta.universe): TypeCheckingResult = {
    val desugared = parseAndDesugar(source)
    val typeChecker = TypeChecker.create(universe)
    typeChecker.typeCheckDesugared(desugared)
  }

  def typeCheckHof(source: String, fixture: HofFixture = defaultHofFixture): TypeCheckingResult =
    typeCheckDesugared(source, fixture.scaletta.universe)

  def assertNoTypeVariables(expr: Attributed[TypedPhase.Expression[Attributed]]): Unit = {
    assertGroundTree(expr)
  }

  def assertGroundTree(expr: Attributed[TypedPhase.Expression[Attributed]]): Unit = {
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
              case TypedPhase.Declaration.UnboundExpression(expr) =>
                checkExpression(expr)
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
}

trait SemanticsTestFixture extends DiagnosticMatchers with DiagnosticTestOps {
  val defaultScaletta: ScalettaFacade = SemanticsTestFixture.defaultScaletta
  val hofFixture: HofFixture = SemanticsTestFixture.defaultHofFixture

  def parse(source: String): Pos[ParsedPhase.Expression[Pos]] =
    SemanticsTestFixture.parse(source)

  def parseAndDesugar(source: String): Pos[DesugaredPhase.Expression[Pos]] =
    SemanticsTestFixture.parseAndDesugar(source)

  def typeCheck(source: String): TypeCheckingResult =
    SemanticsTestFixture.typeCheck(source, defaultScaletta.universe)

  def typeCheck(source: String, universe: Universe): TypeCheckingResult =
    SemanticsTestFixture.typeCheck(source, universe)

  def typeCheckDesugared(source: String): TypeCheckingResult =
    SemanticsTestFixture.typeCheckDesugared(source, defaultScaletta.universe)

  def typeCheckDesugared(source: String, universe: Universe): TypeCheckingResult =
    SemanticsTestFixture.typeCheckDesugared(source, universe)

  def typeCheckHof(source: String): TypeCheckingResult =
    SemanticsTestFixture.typeCheckHof(source, hofFixture)

  def assertNoTypeVariables(expr: Attributed[TypedPhase.Expression[Attributed]]): Unit =
    SemanticsTestFixture.assertNoTypeVariables(expr)

  def assertGroundTree(expr: Attributed[TypedPhase.Expression[Attributed]]): Unit =
    SemanticsTestFixture.assertGroundTree(expr)
}
