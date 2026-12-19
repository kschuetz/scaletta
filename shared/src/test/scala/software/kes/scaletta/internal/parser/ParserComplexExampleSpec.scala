package software.kes.scaletta.internal.parser

import org.scalactic.source.Position
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.internal.ast.AstBuilders._
import software.kes.scaletta.internal.ast.ParsedPhase.Literal
import software.kes.scaletta.internal.format.FormatSpecifier
import software.kes.scaletta.testsupport.{ParserTestOps, ParserTestSupport}

class ParserComplexExampleSpec extends AnyFunSuite with Matchers {
  private implicit val support: ParserTestSupport = new ParserTestSupport()
  private implicit val matchers: Matchers = this

  import ParserTestOps._

  // Nested Blocks and Value Bindings
  test(example) {
    """{
      |  val x = {
      |    val a = 1
      |    val b = 2
      |    a + b
      |  }
      |  x
      |}
    """.stripMargin shouldParseTo block(ref("x"),
      valId("x", block(
        infix(ref("a"), "+", ref("b")),
        valId("a", lit(1)),
        valId("b", lit(2))
      ))
    )
  }

  // Curried Function Definitions with Type Ascriptions
  test(example) {
    """{
      |  def multiply(x: Int)(y: Int): Int = x * y
      |  multiply(41)(43)
      |}""".stripMargin shouldParseTo
      block(
        call(ref("multiply")).group(lit(41)).group(lit(43)).build(),
        defDecl("multiply")
          .group(param("x", "Int"))
          .group(param("y", "Int"))
          .returnType("Int")
          .body(infix(ref("x"), "*", ref("y")))
      )
  }

  // Complex Function Calls with Named and Positional Arguments
  test(example) {
    """process(1, "data", mode = "fast", verbose = true)""" shouldParseTo
      callSimple(ref("process"),
        arg(lit(1)),
        arg(lit("data")),
        namedArg("mode", lit("fast")),
        namedArg("verbose", lit(true))
      )
  }

  // Higher-Order Function Type Ascriptions
  test(example) {
    """{
      |  val mapper: (Int, String) => Boolean = f
      |  mapper
      |}""".stripMargin shouldParseTo
      block(
        ref("mapper"),
        valDecl(pTypedId("mapper", tFunc(Vector(tName("Int"), tName("String")), tName("Boolean"))), ref("f"))
      )
  }

  // Deeply Nested Member Selection and Calls
  test(example) {
    """config.database.connection.query("SELECT *").execute()""" shouldParseTo
      callSimple(
        select(
          callSimple(
            select(select(select(ref("config"), "database"), "connection"), "query"),
            lit("SELECT *")
          ),
          "execute"
        )
      )
  }

  // Arithmetic Precedence with Grouping
  test(example) {
    """(a + b) * (c - d) / (e + 41)""" shouldParseTo
      infix(
        infix(
          infix(ref("a"), "+", ref("b")),
          "*",
          infix(ref("c"), "-", ref("d"))
        ),
        "/",
        infix(ref("e"), "+", lit(41))
      )
  }

  // Typed Patterns in Val Declarations
  test(example) {
    """{
      |  val x: Int = 41
      |  val y: String = "hello"
      |  x
      |}""".stripMargin shouldParseTo
      block(
        ref("x"),
        valTypedId("x", "Int", lit(41)),
        valTypedId("y", "String", lit("hello"))
      )
  }

  // Conditional Expressions within Blocks
  test(example) {
    """{
      |  val result = if (status == 1) "ok" else "error"
      |  result
      |}""".stripMargin shouldParseTo
      block(
        ref("result"),
        valId("result", cond(infix(ref("status"), "==", lit(1)), lit("ok"), lit("error")))
      )
  }

  // Nested Conditional Expressions
  test(example) {
    """if (a > 0) {
      |  if (b > 0) "both positive" else "a positive, b non-positive"
      |} else {
      |  if (b > 0) "a non-positive, b positive" else "both non-positive"
      |}""".stripMargin shouldParseTo
      cond(
        infix(ref("a"), ">", lit(0)),
        block(cond(infix(ref("b"), ">", lit(0)), lit("both positive"), lit("a positive, b non-positive"))),
        block(cond(infix(ref("b"), ">", lit(0)), lit("a non-positive, b positive"), lit("both non-positive")))
      )
  }

  // Complex Block with Mixed Declarations
  test(example) {
    """{
      |  lazy val cache = createCache()
      |  def lookup(key: String): Option = cache.get(key)
      |  val key = "user_1"
      |  lookup(key)
      |}""".stripMargin shouldParseTo
      block(
        callSimple(ref("lookup"), ref("key")),
        lazyValDecl(pId("cache"), callSimple(ref("createCache"))),
        defDecl("lookup").group(param("key", "String")).returnType("Option").body(callSimple(select(ref("cache"), "get"), ref("key"))),
        valId("key", lit("user_1"))
      )
  }

  // Type Applied (Generics)
  test(example) {
    """{
      |  val list: List[Int] = Nil
      |  list
      |}""".stripMargin shouldParseTo
      block(ref("list"), valDecl(pTypedId("list", tApplied("List", "Int")), ref("Nil")))
  }

  // Nested Function Calls and Blocks
  test(example) {
    """{
      |  def outer(x: Int): Int = {
      |    def inner(y: Int): Int = x + y
      |    inner(41)
      |  }
      |  outer(43)
      |}""".stripMargin shouldParseTo
      block(
        callSimple(ref("outer"), lit(43)),
        defDecl("outer").group(param("x", "Int")).returnType("Int").body(
          block(
            callSimple(ref("inner"), lit(41)),
            defDecl("inner").group(param("y", "Int")).returnType("Int").body(
              infix(ref("x"), "+", ref("y"))
            )
          )
        )
      )
  }

  // Match Expression in Block with Guards and Nested Patterns
  test(example) {
    """{
      |  val result = opt match {
      |    case Some(x) if x > 0 => x * 41
      |    case Some(_) => 43
      |    case None => 0
      |  }
      |  result
      |}""".stripMargin shouldParseTo
      block(
        ref("result"),
        valId(
          "result",
          matchExpr(
            ref("opt"),
            caseGuarded(pProduct("Some", pId("x")), infix(ref("x"), ">", lit(0)), infix(ref("x"), "*", lit(41))),
            caseExpr(pProduct("Some", pWild), lit(43)),
            caseExpr(pId("None"), lit(0))
          )
        )
      )
  }

  // Lambda with Pattern Matching and Guards
  test(example) {
    """{
      |  val classifier = (n: Int) => n match {
      |    case 0 => "zero"
      |    case x if x > 0 => "positive"
      |    case _ => "negative"
      |  }
      |  classifier(41)
      |}""".stripMargin shouldParseTo
      block(
        callSimple(ref("classifier"), lit(41)),
        valId(
          "classifier",
          lambda(
            matchExpr(
              ref("n"),
              caseExpr(pLit(Literal.int(0)), lit("zero")),
              caseGuarded(pId("x"), infix(ref("x"), ">", lit(0)), lit("positive")),
              caseExpr(pWild, lit("negative"))
            ),
            lambdaParam("n", tName("Int"))
          )
        )
      )
  }

  // Higher-Order Functions & Curried Lambdas
  test(example) {
    """{
      |  val makeAdder = (x: Int) => (y: Int) => x + y
      |  val add5 = makeAdder(5)
      |  add5(41)
      |}""".stripMargin shouldParseTo
      block(
        callSimple(ref("add5"), lit(41)),
        valId("makeAdder", lambda(lambda(infix(ref("x"), "+", ref("y")), lambdaParam("y", tName("Int"))), lambdaParam("x", tName("Int")))),
        valId("add5", callSimple(ref("makeAdder"), lit(5)))
      )
  }

  // Tuple Destructuring & Product Matching in Lambdas
  test(example) {
    """{
      |  val transform = (pair: Option) => pair match {
      |    case Some((a, b)) => a + b
      |    case None => 0
      |  }
      |  transform(opt)
      |}""".stripMargin shouldParseTo
      block(
        callSimple(ref("transform"), ref("opt")),
        valId(
          "transform",
          lambda(
            matchExpr(
              ref("pair"),
              caseExpr(pProduct("Some", pTuple(pId("a"), pId("b"))), infix(ref("a"), "+", ref("b"))),
              caseExpr(pId("None"), lit(0))
            ),
            lambdaParam("pair", tName("Option"))
          )
        )
      )
  }

  // Lambda as Function Argument with Infix Precedence
  test(example) {
    """process(items, (x: Int) => x * 2 + 1)""" shouldParseTo
      callSimple(
        ref("process"),
        arg(ref("items")),
        arg(lambda(infix(infix(ref("x"), "*", lit(2)), "+", lit(1)), lambdaParam("x", tName("Int"))))
      )
  }

  // Interpolated String with Block Expression and Function Call
  test(example) {
    """{
      |  val msg = s"User: ${user.name}, score: ${calculate(user.id) + 41}"
      |  msg
      |}""".stripMargin shouldParseTo
      block(
        ref("msg"),
        valId(
          "msg",
          sLit(
            "User: ",
            (select(ref("user"), "name"), ", score: "),
            (infix(callSimple(ref("calculate"), select(ref("user"), "id")), "+", lit(41)), "")
          )
        )
      )
  }

  // Nested Blocks and Local Value Declarations inside Interpolation Escape
  test(example) {
    """{
      |  val msg = s"result is ${ { val a = 41; val b = 43; a + b } }"
      |  msg
      |}""".stripMargin shouldParseTo
      block(
        ref("msg"),
        valId(
          "msg",
          sLit(
            "result is ",
            (
              block(
                infix(ref("a"), "+", ref("b")),
                valId("a", lit(41)),
                valId("b", lit(43))
              ),
              ""
            )
          )
        )
      )
  }

  // Conditional Expression inside Interpolation Escape
  test(example) {
    """s"status: ${if (flag) "active" else "inactive"}"""" shouldParseTo
      sLit(
        "status: ",
        (cond(ref("flag"), lit("active"), lit("inactive")), "")
      )
  }

  // Pattern Matching Expression inside Interpolation Escape
  test(example) {
    """s"item: ${x match { case 1 => "one"; case _ => "other" }}"""" shouldParseTo
      sLit(
        "item: ",
        (
          matchExpr(
            ref("x"),
            caseExpr(pLit(Literal.int(1)), lit("one")),
            caseExpr(pWild, lit("other"))
          ),
          ""
        )
      )
  }

  // Function Calls with Positional and Named Arguments inside Interpolation Escape
  test(example) {
    """s"output: ${service.compute(41, factor = 2, debug = true)}"""" shouldParseTo
      sLit(
        "output: ",
        (
          callSimple(
            select(ref("service"), "compute"),
            arg(lit(41)),
            namedArg("factor", lit(2)),
            namedArg("debug", lit(true))
          ),
          ""
        )
      )
  }

  // Curried Function Invocations inside Interpolation Escape
  test(example) {
    """s"val: ${multiply(41)(43)}"""" shouldParseTo
      sLit(
        "val: ",
        (
          call(ref("multiply")).group(lit(41)).group(lit(43)).build(),
          ""
        )
      )
  }

  // Chained Member Method Invocations on Interpolated String Literal
  test(example) {
    """s"hello $name".trim().toUpperCase()""" shouldParseTo
      callSimple(
        select(
          callSimple(
            select(sLit("hello ", (ref("name"), "")), "trim")
          ),
          "toUpperCase"
        )
      )
  }

  // Infix Concatenation Combining Multiple Interpolated Strings
  test(example) {
    """s"prefix $a" + s" middle $b " + s"suffix $c"""" shouldParseTo
      infix(
        infix(
          sLit("prefix ", (ref("a"), "")),
          "+",
          sLit(" middle ", (ref("b"), " "))
        ),
        "+",
        sLit("suffix ", (ref("c"), ""))
      )
  }

  // Infix Equality Comparison Between Interpolated Strings
  test(example) {
    """s"user: $name" == s"admin: $adminName"""" shouldParseTo
      infix(
        sLit("user: ", (ref("name"), "")),
        "==",
        sLit("admin: ", (ref("adminName"), ""))
      )
  }

  // Multi-Line Triple-Quoted Interpolated String with Identifier and Block Expressions
  test(example) {
    "s\"\"\"start $x\nmiddle ${ { val a = 41; a + 43 } }\nend\"\"\"" shouldParseTo
      sLit(
        "start ",
        (ref("x"), "\nmiddle "),
        (block(infix(ref("a"), "+", lit(43)), valId("a", lit(41))), "\nend")
      )
  }

  // Escaped Dollar Signs ($$) and Inner String Literals inside Interpolation Escape
  test(example) {
    """s"Price: $$${price}.00 (currency: ${"USD"})"""" shouldParseTo
      sLit(
        "Price: $",
        (ref("price"), ".00 (currency: "),
        (lit("USD"), ")")
      )
  }

  // Nested Interpolated String inside Interpolation Escape
  test(example) {
    """s"outer ${s"inner $x"} end"""" shouldParseTo
      sLit(
        "outer ",
        (sLit("inner ", (ref("x"), "")), " end")
      )
  }

  // Higher-Order Method Invocation with Lambda inside Interpolation Escape
  test(example) {
    """s"mapped: ${items.map((x: Int) => x + 1)}"""" shouldParseTo
      sLit(
        "mapped: ",
        (
          callSimple(
            select(ref("items"), "map"),
            lambda(infix(ref("x"), "+", lit(1)), lambdaParam("x", tName("Int")))
          ),
          ""
        )
      )
  }

  // Complex f Interpolators with Format Specifiers
  test(example) {
    """f"Report for $name%s: balance = $$${account.balance}%10.2f EUR, rate = ${rate * 100}%+5.1f%% (%n)"""" shouldParseTo
      fLit(
        "Report for ",
        fSeg(ref("name"), ": balance = $", FormatSpecifier.General(FormatSpecifier.GeneralConversion.StringConversion(false))),
        fSeg(
          select(ref("account"), "balance"),
          " EUR, rate = ",
          FormatSpecifier.FloatingPoint(
            FormatSpecifier.FloatConversion.DecimalFloat,
            FormatSpecifier.Alignment.Right(10),
            FormatSpecifier.SignFormat.Default,
            false,
            false,
            Some(2)
          )
        ),
        fSeg(
          infix(ref("rate"), "*", lit(100)),
          s"% (${System.lineSeparator()})",
          FormatSpecifier.FloatingPoint(
            FormatSpecifier.FloatConversion.DecimalFloat,
            FormatSpecifier.Alignment.Right(5),
            FormatSpecifier.SignFormat.AlwaysSign,
            false,
            false,
            Some(1)
          )
        )
      )
  }

  // Complex Interleaved Block with Val, Lazy Val, Curried Def, and Pattern Alias
  test(example) {
    """{
      |  val (a, b) = (41, "scaletta")
      |  lazy val c = a + 43
      |  def multiply(x: Int)(y: Int): Int = x * y
      |  val pair @ (first, second) = (c, true)
      |  multiply(first)(47)
      |}""".stripMargin shouldParseTo
      block(
        call(ref("multiply")).group(ref("first")).group(lit(47)).build(),
        valDecl(pTuple(pId("a"), pId("b")), tuple(lit(41), lit("scaletta"))),
        lazyValDecl(pId("c"), infix(ref("a"), "+", lit(43))),
        defDecl("multiply")
          .group(param("x", "Int"))
          .group(param("y", "Int"))
          .returnType("Int")
          .body(infix(ref("x"), "*", ref("y"))),
        valDecl(pAs("pair", pTuple(pId("first"), pId("second"))), tuple(ref("c"), lit(true)))
      )
  }

  // Deeply Nested Blocks with Local Functions, Value Shadowing, and Infix Arithmetic
  test(example) {
    """{
      |  val base = 53
      |  def compute(offset: Int): Int = {
      |    val base = offset + 59
      |    lazy val factor = 61
      |    def scale(n: Int): Int = n * factor
      |    scale(base)
      |  }
      |  val result = compute(base)
      |  result + 67
      |}""".stripMargin shouldParseTo
      block(
        infix(ref("result"), "+", lit(67)),
        valId("base", lit(53)),
        defDecl("compute")
          .group(param("offset", "Int"))
          .returnType("Int")
          .body(
            block(
              callSimple(ref("scale"), ref("base")),
              valId("base", infix(ref("offset"), "+", lit(59))),
              lazyValDecl(pId("factor"), lit(61)),
              defDecl("scale")
                .group(param("n", "Int"))
                .returnType("Int")
                .body(infix(ref("n"), "*", ref("factor")))
            )
          ),
        valId("result", callSimple(ref("compute"), ref("base")))
      )
  }

  // Function with Call-By-Name Parameters and Default Values
  test(example) {
    """{
      |  def when(cond: Boolean)(action: => Int = 71): Int = if (cond) action else 0
      |  when(true)(73)
      |}""".stripMargin shouldParseTo
      block(
        call(ref("when")).group(lit(true)).group(lit(73)).build(),
        defDecl("when")
          .group(param("cond", "Boolean"))
          .group(paramByName("action", "Int", lit(71)))
          .returnType("Int")
          .body(cond(ref("cond"), ref("action"), lit(0)))
      )
  }

  // Multi-Stage Collection Pipeline with Filter, Map, and Curried FoldLeft
  test(example) {
    """Vector(41, 43, 47).filter((n: Int) => n > 41).map((n: Int) => n * 2).foldLeft(0)((acc: Int, n: Int) => acc + n)""" shouldParseTo
      call(
        select(
          callSimple(
            select(
              callSimple(
                select(
                  callSimple(ref("Vector"), lit(41), lit(43), lit(47)),
                  "filter"
                ),
                lambda(infix(ref("n"), ">", lit(41)), lambdaParam("n", tName("Int")))
              ),
              "map"
            ),
            lambda(infix(ref("n"), "*", lit(2)), lambdaParam("n", tName("Int")))
          ),
          "foldLeft"
        )
      ).group(lit(0))
        .group(lambda(infix(ref("acc"), "+", ref("n")), lambdaParam("acc", tName("Int")), lambdaParam("n", tName("Int"))))
        .build()
  }

  // Multi-Generator For-Comprehension with Guards and Tuple Result
  test(example) {
    """for {
      |  x <- vec
      |  if x > 0
      |  y <- vec
      |  if y > x
      |} yield (x, y)""".stripMargin shouldParseTo
      forYield(
        generator(pId("x"), ref("vec")),
        guard(infix(ref("x"), ">", lit(0))),
        generator(pId("y"), ref("vec")),
        guard(infix(ref("y"), ">", ref("x")))
      )(tuple(ref("x"), ref("y")))
  }

  // For-Comprehension with Destructuring Generator and Intermediate Value Binding
  test(example) {
    """for {
      |  (a, b) <- pairs
      |  sum = a + b
      |  c <- list
      |} yield sum * c""".stripMargin shouldParseTo
      forYield(
        generator(pTuple(pId("a"), pId("b")), ref("pairs")),
        valueBinding(pId("sum"), infix(ref("a"), "+", ref("b"))),
        generator(pId("c"), ref("list"))
      )(infix(ref("sum"), "*", ref("c")))
  }

  // Variadic Function Definition and Call with Sequence Argument
  test(example) {
    """{
      |  def sum(head: Int, tail: Int*): Int = head
      |  val rest = Vector(43, 47, 53)
      |  sum(41, rest: _*)
      |}""".stripMargin shouldParseTo
      block(
        callWithSplat(ref("sum"), Vector(arg(lit(41))), splatArg(ref("rest"))),
        defDecl("sum")
          .groupVariadic(Vector(param("head", "Int")), param("tail", "Int"))
          .returnType("Int")
          .body(ref("head")),
        valId("rest", callSimple(ref("Vector"), lit(43), lit(47), lit(53)))
      )
  }

  // Nested Calls and Method Chains with Sequence Arguments
  test(example) {
    """combine(prefix, transform(data, options: _*): _*)""" shouldParseTo
      callWithSplat(
        ref("combine"),
        Vector(arg(ref("prefix"))),
        splatArg(callWithSplat(ref("transform"), Vector(arg(ref("data"))), splatArg(ref("options"))))
      )
  }

  // Variadic Function Call with Scala 3 Sequence Argument Syntax
  test(example) {
    """{
      |  def sum(head: Int, tail: Int*): Int = head
      |  val rest = Vector(43, 47, 53)
      |  sum(41, rest*)
      |}""".stripMargin shouldParseTo
      block(
        callWithSplat(ref("sum"), Vector(arg(lit(41))), splatArg(ref("rest"))),
        defDecl("sum")
          .groupVariadic(Vector(param("head", "Int")), param("tail", "Int"))
          .returnType("Int")
          .body(ref("head")),
        valId("rest", callSimple(ref("Vector"), lit(43), lit(47), lit(53)))
      )
  }

  // Nested Calls and Method Chains with Scala 3 Sequence Arguments
  test(example) {
    """combine(prefix, transform(data, options*)*)""" shouldParseTo
      callWithSplat(
        ref("combine"),
        Vector(arg(ref("prefix"))),
        splatArg(callWithSplat(ref("transform"), Vector(arg(ref("data"))), splatArg(ref("options"))))
      )
  }

  // Complex Collection Operations and Chained Higher-Order Invocations
  test(example) {
    """{
      |  val nums: Vector[Int] = Vector(1, 2, 3, 41, 43)
      |  val filtered = nums.filter(n => n > 2).map(n => n * 2)
      |  val sum = filtered.foldLeft(0)((acc, n) => acc + n)
      |  sum
      |}""".stripMargin shouldParseTo
      block(
        ref("sum"),
        valDecl(pTypedId("nums", tApplied("Vector", "Int")),
          callSimple(ref("Vector"), lit(1), lit(2), lit(3), lit(41), lit(43))),
        valId("filtered",
          callSimple(
            select(
              callSimple(
                select(ref("nums"), "filter"),
                lambda(infix(ref("n"), ">", lit(2)), lambdaParam("n"))
              ),
              "map"
            ),
            lambda(infix(ref("n"), "*", lit(2)), lambdaParam("n"))
          )
        ),
        valId("sum",
          call(select(ref("filtered"), "foldLeft"))
            .group(lit(0))
            .group(lambda(infix(ref("acc"), "+", ref("n")), lambdaParam("acc"), lambdaParam("n")))
            .build()
        )
      )
  }

  // Multi-Parameter Group ScanLeft and Zipped Transformations
  test(example) {
    """{
      |  val pairs = Vector(1, 41).zip(Vector("a", "b"))
      |  val scanned = pairs.scanLeft(0)((acc, pair) => acc + pair._1)
      |  scanned
      |}""".stripMargin shouldParseTo
      block(
        ref("scanned"),
        valId("pairs",
          callSimple(
            select(
              callSimple(ref("Vector"), lit(1), lit(41)),
              "zip"
            ),
            callSimple(ref("Vector"), lit("a"), lit("b"))
          )
        ),
        valId("scanned",
          call(select(ref("pairs"), "scanLeft"))
            .group(lit(0))
            .group(lambda(infix(ref("acc"), "+", select(ref("pair"), "_1")), lambdaParam("acc"), lambdaParam("pair")))
            .build()
        )
      )
  }

  // Chained Slicing, Partitioning, and Indexed Operations
  test(example) {
    """{
      |  val raw = Vector(1, 2, 41, 43, 47)
      |  val sliced = raw.slice(1, 4).takeWhile(n => n < 45)
      |  val withIdx = sliced.zipWithIndex()
      |  withIdx
      |}""".stripMargin shouldParseTo
      block(
        ref("withIdx"),
        valId("raw", callSimple(ref("Vector"), lit(1), lit(2), lit(41), lit(43), lit(47))),
        valId("sliced",
          callSimple(
            select(
              callSimple(
                select(ref("raw"), "slice"),
                lit(1),
                lit(4)
              ),
              "takeWhile"
            ),
            lambda(infix(ref("n"), "<", lit(45)), lambdaParam("n"))
          )
        ),
        valId("withIdx",
          callSimple(select(ref("sliced"), "zipWithIndex"))
        )
      )
  }

  // Multi-Generator Comprehension with Type-Applied Constructors and Pattern Bindings
  test(example) {
    """{
      |  val results = for {
      |    x <- Vector.empty[Int]()
      |    if x > 0
      |    squared = x * x
      |    y <- Vector("alpha", "beta")
      |  } yield (squared, y)
      |  results
      |}""".stripMargin shouldParseTo
      block(
        ref("results"),
        valId("results",
          forYield(
            generator(pId("x"), callWithTypes(select(ref("Vector"), "empty"), tName("Int")).group().build()),
            guard(infix(ref("x"), ">", lit(0))),
            valueBinding(pId("squared"), infix(ref("x"), "*", ref("x"))),
            generator(pId("y"), callSimple(ref("Vector"), lit("alpha"), lit("beta")))
          )(tuple(ref("squared"), ref("y")))
        )
      )
  }

  // Generic Curried Method Pipeline with Infix and Lambda Combinators
  test(example) {
    """{
      |  val mapped = map2(Some(41), Some("scaletta"))((a, b) => a + b.length)
      |  val formatted = mapped.map(n => s"result: $n")
      |  formatted.getOrElse("fallback")
      |}""".stripMargin shouldParseTo
      block(
        callSimple(select(ref("formatted"), "getOrElse"), lit("fallback")),
        valId("mapped",
          call(ref("map2"))
            .group(callSimple(ref("Some"), lit(41)), callSimple(ref("Some"), lit("scaletta")))
            .group(lambda(infix(ref("a"), "+", select(ref("b"), "length")), lambdaParam("a"), lambdaParam("b")))
            .build()
        ),
        valId("formatted",
          callSimple(
            select(ref("mapped"), "map"),
            lambda(sLit("result: ", ref("n") -> ""), lambdaParam("n"))
          )
        )
      )
  }

  // Polymorphic Collection Processing Pipeline with Destructured Tuples
  test(example) {
    """{
      |  val nested = Vector(Vector(1, 2), Vector(41, 43))
      |  val flattened = nested.flatMap(v => v.filter(n => n > 1))
      |  val total = flattened.foldLeft(0)((acc, n) => acc + n)
      |  total
      |}""".stripMargin shouldParseTo
      block(
        ref("total"),
        valId("nested", callSimple(ref("Vector"), callSimple(ref("Vector"), lit(1), lit(2)), callSimple(ref("Vector"), lit(41), lit(43)))),
        valId("flattened",
          callSimple(
            select(ref("nested"), "flatMap"),
            lambda(
              callSimple(
                select(ref("v"), "filter"),
                lambda(infix(ref("n"), ">", lit(1)), lambdaParam("n"))
              ),
              lambdaParam("v")
            )
          )
        ),
        valId("total",
          call(select(ref("flattened"), "foldLeft"))
            .group(lit(0))
            .group(lambda(infix(ref("acc"), "+", ref("n")), lambdaParam("acc"), lambdaParam("n")))
            .build()
        )
      )
  }

  // Chained Infix Sequence Prepending, Appending, and Arithmetic Precedence
  test(example) {
    """(a + 1) +: (b * 2) +: Vector(41, 43) :+ (c - 3)""" shouldParseTo
      infix(
        infix(
          infix(ref("a"), "+", lit(1)),
          "+:",
          infix(
            infix(ref("b"), "*", lit(2)),
            "+:",
            callSimple(ref("Vector"), lit(41), lit(43))
          )
        ),
        ":+",
        infix(ref("c"), "-", lit(3))
      )
  }

  // Chained List Cons and Prefix Concatenation
  test(example) {
    """11 :: (x + y) :: (z * 2) :: Nil""" shouldParseTo
      infix(
        lit(11),
        "::",
        infix(
          infix(ref("x"), "+", ref("y")),
          "::",
          infix(
            infix(ref("z"), "*", lit(2)),
            "::",
            ref("Nil")
          )
        )
      )
  }

  // Combined List Prefix Concatenation with Cons Operations
  test(example) {
    """List(11, 13) ::: List(17, 19) ::: (23 :: 29 :: Nil)""" shouldParseTo
      infix(
        callSimple(ref("List"), lit(11), lit(13)),
        ":::",
        infix(
          callSimple(ref("List"), lit(17), lit(19)),
          ":::",
          infix(lit(23), "::", infix(lit(29), "::", ref("Nil")))
        )
      )
  }

  // Mixed Sequence Concatenation and Prepending Operators
  test(example) {
    """(v1 :++ v2) ++ (v3 ++: v4)""" shouldParseTo
      infix(
        infix(ref("v1"), ":++", ref("v2")),
        "++",
        infix(ref("v3"), "++:", ref("v4"))
      )
  }

  // Multi-Step Block Pipeline with Sequence Padding and Patching
  test(example) {
    """{
      |  val base = Vector(41, 43)
      |  val extended = 37 +: base :+ 47
      |  val combined = extended ++ Vector(53, 59)
      |  val padded = combined.padTo(8, 0)
      |  val patched = padded.patch(1, Vector(11, 13), 2)
      |  patched
      |}""".stripMargin shouldParseTo
      block(
        ref("patched"),
        valId("base", callSimple(ref("Vector"), lit(41), lit(43))),
        valId("extended", infix(infix(lit(37), "+:", ref("base")), ":+", lit(47))),
        valId("combined", infix(ref("extended"), "++", callSimple(ref("Vector"), lit(53), lit(59)))),
        valId("padded", callSimple(select(ref("combined"), "padTo"), lit(8), lit(0))),
        valId("patched", callSimple(select(ref("padded"), "patch"), lit(1), callSimple(ref("Vector"), lit(11), lit(13)), lit(2)))
      )
  }

  // Console operations in blocks
  test(example) {
    """{
      |  println("init")
      |  val x = 41
      |  println(x)
      |  x + 43
      |}""".stripMargin shouldParseTo
      block(
        infix(ref("x"), "+", lit(43)),
        unboundExpr(callSimple(ref("println"), lit("init"))),
        valId("x", lit(41)),
        unboundExpr(callSimple(ref("println"), ref("x")))
      )
  }

  // Method chaining / foreach with unbound statements
  test(example) {
    """{
      |  items.foreach(x => println(x))
      |  items.size
      |}""".stripMargin shouldParseTo
      block(
        select(ref("items"), "size"),
        unboundExpr(callSimple(select(ref("items"), "foreach"), lambda(callSimple(ref("println"), ref("x")), lambdaParam("x"))))
      )
  }

  // Multi-line brace comprehension with mixed generators, guards, and value bindings
  test(example) {
    """for {
      |  x <- xs
      |  if x > 0
      |  y = x * 2
      |  z <- ys
      |  if z < y
      |  w = y + z
      |} yield w
    """.stripMargin shouldParseTo
      forYield(
        generator(pId("x"), ref("xs")),
        guard(infix(ref("x"), ">", lit(0))),
        valueBinding(pId("y"), infix(ref("x"), "*", lit(2))),
        generator(pId("z"), ref("ys")),
        guard(infix(ref("z"), "<", ref("y"))),
        valueBinding(pId("w"), infix(ref("y"), "+", ref("z")))
      )(ref("w"))
  }

  // Nested Comprehensions
  test(example) {
    """for (x <- xs) yield (for (y <- ys) yield x + y)""" shouldParseTo
      forYield(
        generator(pId("x"), ref("xs"))
      )(
        forYield(
          generator(pId("y"), ref("ys"))
        )(infix(ref("x"), "+", ref("y")))
      )
  }

  // Pattern Destructuring with Type Annotations
  test(example) {
    """for ((a: Int, b: String) <- pairs) yield a""" shouldParseTo
      forYield(
        generator(pTuple(pTyped(pId("a"), "Int"), pTyped(pId("b"), "String")), ref("pairs"))
      )(ref("a"))
  }

  // Refutable case Generator in Braced Comprehension
  // TODO: fix this
  ignore(example) {
    """for {
      |  case Some(x) <- items
      |  if x > 41
      |} yield x
    """.stripMargin shouldParseTo
      forYield(
        caseGenerator(pProduct("Some", pId("x")), ref("items")),
        guard(infix(ref("x"), ">", lit(41)))
      )(ref("x"))
  }

  private def example(implicit pos: Position): String =
    s"Example on line ${pos.lineNumber}"

}
