package software.kes.scaletta.api

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.internal.scanner.ScannerConstants.DoubleQuotes3

final class ScalettaSpec extends AnyFunSpec with Matchers {

  describe("Scaletta.compile") {
    it("should successfully parse and link a simple expression") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("1 + 2")

      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should preserve parser warnings and hints on successful compilation") {
      val scaletta = Scaletta.builder.addModule(parserDiagnosticsModule).build
      val result = scaletta.compile("(41) plus 43")

      result.isSuccess shouldBe true
      result.errors shouldBe empty
      result.warnings shouldBe Vector(
        DiagnosticMessage("SuspiciousInfixExpression(plus)", Position.of(1, 6), Position.of(1, 9))
      )
      result.hints shouldBe Vector(
        DiagnosticMessage("UnnecessaryParentheses", Position.of(1, 1), Position.of(1, 4))
      )
    }

    it("should preserve parser warnings and hints alongside semantic errors") {
      val scaletta = Scaletta.builder.addModule(parserDiagnosticsModule).build
      val result = scaletta.compile("{ val broken = absent; (41) plus 43 }")

      result.isFailure shouldBe true
      result.errors.map(_.message) shouldBe Vector("Unknown identifier 'absent'")
      result.errors.map(error => (error.begin, error.end)) shouldBe Vector(
        (Position.of(1, 16), Position.of(1, 21))
      )
      result.warnings shouldBe Vector(
        DiagnosticMessage("SuspiciousInfixExpression(plus)", Position.of(1, 29), Position.of(1, 32))
      )
      result.hints shouldBe Vector(
        DiagnosticMessage("UnnecessaryParentheses", Position.of(1, 24), Position.of(1, 27))
      )
    }

    it("should retain earlier parser warnings and hints when parsing later fails") {
      val scaletta = Scaletta.builder.addModule(parserDiagnosticsModule).build
      val result = scaletta.compile("{ val broken = absent; (41) plus 43; val = 47 }")

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
      result.errors.exists(_.message.contains("Unknown identifier 'absent'")) shouldBe false
      result.warnings shouldBe Vector(
        DiagnosticMessage("SuspiciousInfixExpression(plus)", Position.of(1, 29), Position.of(1, 32))
      )
      result.hints shouldBe Vector(
        DiagnosticMessage("UnnecessaryParentheses", Position.of(1, 24), Position.of(1, 27))
      )
    }

    it("should successfully parse and link valid local bindings in blocks") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("{ val a = 41; val b = 43; a + b }")

      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should successfully compile a valid multiline block with later declarations") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile(
        """{
          |  val earlier = 41
          |  val later = earlier + 43
          |  later
          |}""".stripMargin
      )

      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should return errors for invalid syntax") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("1 +")

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
    }

    it("should return errors for scanner failures") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("\"hello")

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
    }

    it("should return errors for extra tokens") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("1 + 2 3")

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
    }

    it("should return errors for forward references in blocks") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("{ val x = y; val y = 41; x }")

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
      result.errors.exists(_.message.contains("Forward reference to 'y'")) shouldBe true
    }

    it("should return errors for unknown identifiers") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("{ val x = z; x }")

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
      result.errors.exists(_.message.contains("Unknown identifier 'z'")) shouldBe true
    }

    it("should report independent semantic errors once and continue through a multiline block") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile(
        """{
          |  val failed = absent
          |  val mismatch: Int = "wrong"
          |  val secondMissing = unknown
          |  val repeated = failed
          |  val later = 43
          |  later
          |}""".stripMargin
      )

      result.isFailure shouldBe true
      result.errors.map(_.message) shouldBe Vector(
        "Unknown identifier 'absent'",
        "Type mismatch: expected scaletta.Int, found scaletta.String",
        "Unknown identifier 'unknown'"
      )
      result.errors.map(error => (error.begin, error.end)) shouldBe Vector(
        (Position.of(2, 16), Position.of(2, 21)),
        (Position.of(3, 7), Position.of(3, 19)),
        (Position.of(4, 23), Position.of(4, 29))
      )
    }

    it("should return errors for duplicate definitions") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("{ val x = 41; val x = 43; x }")

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
      result.errors.exists(_.message.contains("Duplicate definition of 'x'")) shouldBe true
    }

    it("should return errors for unknown type ascriptions") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("41: NonExistentType")

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
      result.errors.exists(_.message.contains("Unknown type 'NonExistentType'")) shouldBe true
    }

    it("should include registered custom type names in compilation diagnostics") {
      val customTypeModule = ScalettaModule { setup =>
        setup.typeRegistry.addValueType(QualifiedName.parseFull("example.Custom"), RuntimeTypeInfo.any)
      }
      val scaletta = Scaletta.builder.addModule(customTypeModule).build
      val result = scaletta.compile("41: example.Custom")

      result.isFailure shouldBe true
      result.errors.map(_.message) shouldBe Vector("Type mismatch: expected example.Custom, found scaletta.Int")
      result.warnings shouldBe empty
      result.hints shouldBe empty
    }

    it("should successfully parse, desugar, link, and typecheck simple interpolated strings") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile(
        """{
          |  val name = "world"
          |  val greeting = s"hello $name"
          |  greeting
          |}""".stripMargin
      )

      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should successfully compile interpolated strings with complex block escapes") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile(
        """{
          |  val a = 41
          |  val b = 43
          |  val message = s"sum: ${a + b}"
          |  message
          |}""".stripMargin
      )

      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should successfully compile multi-line interpolated strings") {
      val scaletta = Scaletta.builder.build
      val source =
        s"""{
           |  val title = "Report"
           |  val content = s${DoubleQuotes3}Title: $$title$DoubleQuotes3
           |  content
           |}""".stripMargin
      val result = scaletta.compile(source)

      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should enforce forward reference errors inside interpolated string escapes") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile(
        """{
          |  val a = s"value: $b"
          |  val b = 41
          |  a
          |}""".stripMargin
      )

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
      result.errors.exists(_.message.contains("Forward reference to 'b'")) shouldBe true
    }

    it("should return errors for unknown identifiers in interpolated strings") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("""s"missing: $unknownIdentifier"""")

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
      result.errors.exists(_.message.contains("Unknown identifier 'unknownIdentifier'")) shouldBe true
    }

    it("should return errors for unknown identifiers inside block escapes in interpolated strings") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile("""s"missing: ${unknownExpr + 41}"""")

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
      result.errors.exists(_.message.contains("Unknown identifier 'unknownExpr'")) shouldBe true
    }

    it("should verify that interpolated strings typecheck as String") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile(
        """{
          |  val message: String = s"value is ${41 + 43}"
          |  message
          |}""".stripMargin
      )

      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should return type errors when an interpolated string is ascribed to a non-String type") {
      val scaletta = Scaletta.builder.build
      val result = scaletta.compile(
        """{
          |  val num: Int = s"not an int"
          |  num
          |}""".stripMargin
      )

      result.isFailure shouldBe true
      result.errors shouldNot be(empty)
    }

    describe("collection workflows and for-yield comprehensions") {
      val scaletta = Scaletta.builder.addModule(collectionsModule).build

      it("should successfully compile single generator Option comprehension") {
        val result = scaletta.compile("for { x <- Some(41) } yield x + 41")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile multi-generator Option comprehension") {
        val result = scaletta.compile("for { a <- Some(41); b <- Some(43) } yield a + b")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile multi-generator Vector comprehension with filter guards") {
        val result = scaletta.compile(
          """for {
            |  x <- Vector(41, 43, 47)
            |  if x > 41
            |  y <- Vector(53, 59)
            |  if y > x
            |} yield (x, y)""".stripMargin
        )
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile multi-stage Vector pipeline") {
        val result = scaletta.compile("Vector(41, 43, 47).filter(n => n > 41).map(n => n * 2)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should report compile errors when for-comprehension yield expression has type mismatch") {
        val result = scaletta.compile("for { x <- Some(41) } yield x + \"invalid\"")
        result.isFailure shouldBe true
        result.errors shouldNot be(empty)
      }
    }

    describe("explicit type arguments on function and method calls") {
      val scaletta = Scaletta.builder.addModule(collectionsModule).build

      it("should successfully compile parameterless calls with explicit type arguments (Vector.empty[Int] and Vector.empty[Int]())") {
        val result1 = scaletta.compile("Vector.empty[Int]()")
        result1.isSuccess shouldBe true
        result1.errors shouldBe empty

        val result2 = scaletta.compile("Vector.empty[Int]")
        result2.isSuccess shouldBe true
        result2.errors shouldBe empty
      }

      it("should successfully compile root polymorphic functions with explicit type arguments (emptyVector[String]())") {
        val result = scaletta.compile("emptyVector[String]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile calls with multiple type arguments (invariantFactory[String, Int]())") {
        val result = scaletta.compile("invariantFactory[String, Int]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile chained pipelines using explicitly type-applied calls") {
        val result = scaletta.compile("Vector(41, 43, 47).foldLeft[Int](0)((acc, el) => acc + el)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile multi-generator comprehensions with explicitly type-applied calls") {
        val result = scaletta.compile(
          """for {
            |  x <- Vector.empty[Int]()
            |  y <- Vector(41, 43)
            |} yield x + y""".stripMargin
        )
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile type ascriptions matching explicit type arguments") {
        val result1 = scaletta.compile("{ val v: Vector[Int] = Vector.empty[Int](); v }")
        result1.isSuccess shouldBe true
        result1.errors shouldBe empty

        val result2 = scaletta.compile("{ val v: Vector[Int] = Vector.empty[Int]; v }")
        result2.isSuccess shouldBe true
        result2.errors shouldBe empty
      }

      it("should return syntax errors on malformed type argument brackets") {
        val resultUnclosed = scaletta.compile("Vector.empty[Int()")
        resultUnclosed.isFailure shouldBe true
        resultUnclosed.errors shouldNot be(empty)

        val resultEmptyArgs = scaletta.compile("Vector.empty[]()")
        resultEmptyArgs.isFailure shouldBe true
        resultEmptyArgs.errors shouldNot be(empty)
      }

      it("should return compile errors for type argument arity mismatches") {
        val result = scaletta.compile("Vector.empty[Int, String]()")
        result.isFailure shouldBe true
        result.errors shouldNot be(empty)
        result.errors.exists(_.message.contains("Type argument arity mismatch")) shouldBe true
      }

      it("should return compile errors for unresolvable types in type arguments") {
        val result = scaletta.compile("Vector.empty[NonExistentType]()")
        result.isFailure shouldBe true
        result.errors shouldNot be(empty)
        result.errors.exists(_.message.contains("Unknown type 'NonExistentType'")) shouldBe true
      }
    }

    describe("Standard library Vector companion object") {
      val scaletta = Scaletta.create()

      it("should successfully compile Vector.apply with homogeneous arguments") {
        val result = scaletta.compile("Vector.apply(41, 43, 47)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Vector(...) syntax with homogeneous arguments") {
        val result = scaletta.compile("Vector(41, 43, 47)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Vector.apply with 0 arguments") {
        val result = scaletta.compile("Vector.apply()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Vector() with 0 arguments") {
        val result = scaletta.compile("Vector()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Vector.apply with heterogeneous arguments (LUB inference)") {
        val result = scaletta.compile("Vector.apply(41, 43.5)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile fully qualified scaletta.collection.Vector.apply") {
        val result = scaletta.compile("scaletta.collection.Vector.apply(41, 43, 47)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Vector.empty with type arguments") {
        val result = scaletta.compile("Vector.empty[Int]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Vector.empty without parens") {
        val result = scaletta.compile("Vector.empty[Int]")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile fully qualified scaletta.collection.Vector.empty") {
        val result = scaletta.compile("scaletta.collection.Vector.empty[Int]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }
    }

    describe("Standard library List companion object") {
      val scaletta = Scaletta.create()

      it("should successfully compile List.apply with homogeneous arguments") {
        val result = scaletta.compile("List.apply(41, 43, 47)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile List(...) syntax with homogeneous arguments") {
        val result = scaletta.compile("List(41, 43, 47)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile List.apply with 0 arguments") {
        val result = scaletta.compile("List.apply()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile List() with 0 arguments") {
        val result = scaletta.compile("List()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile List.apply with heterogeneous arguments (LUB inference)") {
        val result = scaletta.compile("List.apply(41, 43.5)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile fully qualified scaletta.collection.List.apply") {
        val result = scaletta.compile("scaletta.collection.List.apply(41, 43, 47)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile List.empty with type arguments") {
        val result = scaletta.compile("List.empty[Int]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile List.empty without parens") {
        val result = scaletta.compile("List.empty[Int]")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile fully qualified scaletta.collection.List.empty") {
        val result = scaletta.compile("scaletta.collection.List.empty[Int]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }
    }

    describe("Standard library Nil object operations") {
      val scaletta = Scaletta.create()

      it("should successfully compile 41 :: Nil") {
        val result = scaletta.compile("41 :: Nil")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile chained 41 :: 43 :: Nil") {
        val result = scaletta.compile("41 :: 43 :: Nil")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile List(41, 43) ::: Nil") {
        val result = scaletta.compile("List(41, 43) ::: Nil")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile explicit Nil.::(41)") {
        val result = scaletta.compile("Nil.::(41)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile explicit Nil.:::(List(41, 43))") {
        val result = scaletta.compile("Nil.:::(List(41, 43))")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }
    }

    describe("Standard library Set companion object") {
      val scaletta = Scaletta.create()

      it("should successfully compile Set.apply with homogeneous arguments") {
        val result = scaletta.compile("Set.apply(41, 43, 47)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Set(...) syntax with homogeneous arguments") {
        val result = scaletta.compile("Set(41, 43, 47)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Set.apply with 0 arguments") {
        val result = scaletta.compile("Set.apply()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Set() with 0 arguments") {
        val result = scaletta.compile("Set()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Set.apply with heterogeneous arguments (LUB inference)") {
        val result = scaletta.compile("Set.apply(41, 43.5)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile fully qualified scaletta.collection.Set.apply") {
        val result = scaletta.compile("scaletta.collection.Set.apply(41, 43, 47)")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Set.empty with type arguments") {
        val result = scaletta.compile("Set.empty[Int]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Set.empty without parens") {
        val result = scaletta.compile("Set.empty[Int]")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile fully qualified scaletta.collection.Set.empty") {
        val result = scaletta.compile("scaletta.collection.Set.empty[Int]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }
    }

    describe("Standard library Map companion object") {
      val scaletta = Scaletta.create()

      it("should successfully compile Map.apply with key-value pair arguments") {
        val result = scaletta.compile("Map.apply((41, \"a\"), (43, \"b\"), (47, \"c\"))")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Map(...) syntax with key-value pair arguments") {
        val result = scaletta.compile("Map((41, \"a\"), (43, \"b\"), (47, \"c\"))")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Map.apply with 0 arguments") {
        val result = scaletta.compile("Map.apply[Int, String]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Map() with 0 arguments") {
        val result = scaletta.compile("Map()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile fully qualified scaletta.collection.Map.apply") {
        val result = scaletta.compile("scaletta.collection.Map.apply((41, \"a\"), (43, \"b\"), (47, \"c\"))")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Map.empty with type arguments") {
        val result = scaletta.compile("Map.empty[Int, String]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile Map.empty without parens") {
        val result = scaletta.compile("Map.empty[Int, String]")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }

      it("should successfully compile fully qualified scaletta.collection.Map.empty") {
        val result = scaletta.compile("scaletta.collection.Map.empty[Int, String]()")
        result.isSuccess shouldBe true
        result.errors shouldBe empty
      }
    }
  }

  private lazy val parserDiagnosticsModule: ScalettaModule[Unit] = ScalettaModule { setup =>
    val intType = setup.standardTypes.IntT
    setup.methodRegistry.addMethod(
      MethodName(ReceiverType.instance(intType), Name("plus")),
      Vector(FormalParameter(Name("rhs"), intType)),
      intType,
      FunctionImpl.intResult(_ => 47)
    )
  }

  private lazy val collectionsModule: ScalettaModule[Unit] = ScalettaModule { setup =>
    val st = setup.standardTypes
    val typeA = Type.variable(0)
    val typeB = Type.variable(1)
    val typeK = Type.variable(0)
    val typeV = Type.variable(1)
    val optionTc = TypeApplier.fromNode(st.OptionT)
    val vectorTc = TypeApplier.fromNode(st.VectorT)
    val mapTc = TypeApplier.fromNode(st.MapT)

    setup.methodRegistry.addMethod(
      MethodName(ReceiverType.Static(PackagePath.root), Name("Some")),
      Vector(FormalParameter(Name("value"), typeA)),
      optionTc.applyAll(typeA),
      FunctionImpl.objectResult(args => Option(args.readObject(0)))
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

    setup.methodRegistry.addMultiParamGroupMethod(
      MethodName(ReceiverType.instance(vectorTc.applyAll(typeA)), Name("foldLeft")),
      Vector(
        ParameterGroup(Vector(FormalParameter(Name("z"), typeB))),
        ParameterGroup(Vector(FormalParameter(Name("op"), Type.Function(Vector(typeB, typeA), typeB))))
      ),
      typeB,
      FunctionImpl.objectResult(_ => "res")
    )
  }


}
