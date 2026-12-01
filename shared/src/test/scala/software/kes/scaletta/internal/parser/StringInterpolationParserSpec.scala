package software.kes.scaletta.internal.parser

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.prop.TableDrivenPropertyChecks
import software.kes.scaletta.common.Interpolator
import software.kes.scaletta.internal.ast.AstBuilders._
import software.kes.scaletta.internal.ast.ParsedPhase.InterpolatedString
import software.kes.scaletta.internal.format.FormatSpecifier._
import software.kes.scaletta.internal.format.FormatSpecifierError
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.scanner.Token
import software.kes.scaletta.testsupport.ParseErrorMatchers._
import software.kes.scaletta.testsupport.{ParserTestOps, ParserTestSupport}

final class StringInterpolationParserSpec extends AnyFunSpec with Matchers with TableDrivenPropertyChecks {
  private implicit val support: ParserTestSupport = new ParserTestSupport() with Matchers
  private implicit val matchers: Matchers = Matchers

  import ParserTestOps._

  describe("Parser - String Interpolation") {

    describe("Happy-Path Standard Syntax Permutations") {

      it("should parse an empty single-line interpolated string") {
        "s\"\"" shouldParseTo sLit("")
      }

      it("should parse an empty multi-line interpolated string") {
        "s\"\"\"\"\"\"" shouldParseTo sLit("")
      }

      it("should parse a pure literal single-line interpolated string") {
        "s\"hello world\"" shouldParseTo sLit("hello world")
      }

      it("should parse a pure literal multi-line interpolated string") {
        "s\"\"\"hello\nworld\"\"\"" shouldParseTo sLit("hello\nworld")
      }

      it("should parse simple identifier substitution ($name)") {
        "s\"hello $name\"" shouldParseTo sLit("hello ", (ref("name"), ""))
      }

      it("should parse simple identifier at start of string ($name is here)") {
        "s\"$name is here\"" shouldParseTo sLit("", (ref("name"), " is here"))
      }

      it("should parse block expression substitution (${a + b})") {
        "s\"sum: ${a + b}\"" shouldParseTo sLit("sum: ", (infix(ref("a"), "+", ref("b")), ""))
      }

      it("should parse adjacent identifier escapes ($a$b)") {
        "s\"$a$b\"" shouldParseTo sLit("", (ref("a"), ""), (ref("b"), ""))
      }

      it("should parse adjacent block escapes (${a}${b})") {
        "s\"${a}${b}\"" shouldParseTo sLit("", (ref("a"), ""), (ref("b"), ""))
      }

      it("should parse interleaved escapes with prefix, middle, and suffix literals") {
        "s\"prefix_${a}_middle_${b}_suffix\"" shouldParseTo sLit("prefix_", (ref("a"), "_middle_"), (ref("b"), "_suffix"))
      }

      it("should parse complex expressions inside escape blocks") {
        "s\"result: ${x + 41 * y} with prime: ${43}\"" shouldParseTo sLit(
          "result: ",
          (infix(ref("x"), "+", infix(lit(41), "*", ref("y"))), " with prime: "),
          (lit(43), "")
        )
      }

      it("should parse multi-line interpolated strings with embedded expressions") {
        "s\"\"\"start $x\nmiddle ${y + 47}\nend\"\"\"" shouldParseTo sLit(
          "start ",
          (ref("x"), "\nmiddle "),
          (infix(ref("y"), "+", lit(47)), "\nend")
        )
      }

      it("should parse raw interpolator") {
        "raw\"hello $x\"" shouldParseTo interpolatedString(Interpolator.Raw, "hello ", (ref("x"), ""))
      }

      it("should parse f interpolator") {
        "f\"value: $y\"" shouldParseTo interpolatedString(Interpolator.F, "value: ", (ref("y"), ""))
      }

      it("should parse custom interpolators") {
        "custom\"${z}\"" shouldParseTo interpolatedString(Interpolator.Custom("custom"), "", (ref("z"), ""))
        "query\"SELECT * FROM users WHERE id = $userId\"" shouldParseTo interpolatedString(
          Interpolator.Custom("query"),
          "SELECT * FROM users WHERE id = ",
          (ref("userId"), "")
        )
      }

      it("should parse nested block expressions inside escape blocks") {
        "s\"value: ${ { val a = 41; a + 43 } }\"" shouldParseTo sLit(
          "value: ",
          (block(infix(ref("a"), "+", lit(43)), valId("a", lit(41))), "")
        )
      }

      it("should parse conditional expressions inside escape blocks") {
        "s\"value: ${if (flag) 41 else 43}\"" shouldParseTo sLit(
          "value: ",
          (cond(ref("flag"), lit(41), lit(43)), "")
        )
      }
    }

    describe("Format Specifiers in f Interpolator") {

      it("should parse decimal integral format specifier (%d)") {
        "f\"$x%d\"" shouldParseTo fLit("", fSeg(ref("x"), DecimalIntegral(Alignment.Unspecified, SignFormat.Default, false)))
      }

      it("should parse format specifiers with width, flags, and trailing literal") {
        "f\"value: $x%+10d rest\"" shouldParseTo fLit(
          "value: ",
          fSeg(ref("x"), " rest", DecimalIntegral(Alignment.Right(10), SignFormat.AlwaysSign, false))
        )
      }

      it("should parse floating point format specifier with precision and width (%10.2f)") {
        "f\"balance: $$${balance}%-10.2f EUR\"" shouldParseTo fLit(
          "balance: $",
          fSeg(ref("balance"), " EUR", FloatingPoint(FloatConversion.DecimalFloat, Alignment.Left(10), SignFormat.Default, false, false, Some(2)))
        )
      }

      it("should parse string and general conversions (%s, %b, %h)") {
        "f\"user: $name%s, active: $active%B, code: $code%8h\"" shouldParseTo fLit(
          "user: ",
          fSeg(ref("name"), ", active: ", General(GeneralConversion.StringConversion(false))),
          fSeg(ref("active"), ", code: ", General(GeneralConversion.BooleanConversion(true))),
          fSeg(ref("code"), "", General(GeneralConversion.HashCodeConversion(false), Some(8)))
        )
      }

      it("should parse character conversions (%c, %C)") {
        "f\"char: $ch%-3c\"" shouldParseTo fLit(
          "char: ",
          fSeg(ref("ch"), "", Character(false, Some(3), Justification.Left))
        )
      }

      it("should parse date/time conversions (%tY, %TB)") {
        "f\"date: $dt%tY\"" shouldParseTo fLit(
          "date: ",
          fSeg(ref("dt"), "", DateTime(DateTimeSuffix.Year4Digit, false))
        )
      }

      it("should parse octal and hex conversions (%o, %#X)") {
        "f\"oct: $a%o, hex: $b%#X\"" shouldParseTo fLit(
          "oct: ",
          fSeg(ref("a"), ", hex: ", OctalIntegral(Alignment.Unspecified, false)),
          fSeg(ref("b"), "", HexIntegral(true, Alignment.Unspecified, true))
        )
      }

      it("should unescape %% and %n in f interpolator strings") {
        val expectedNewline = System.lineSeparator()
        "f\"rate: 100%% %n next: $x%d\"" shouldParseTo fLit(
          s"rate: 100% $expectedNewline next: ",
          fSeg(ref("x"), DecimalIntegral(Alignment.Unspecified, SignFormat.Default, false))
        )
      }

      it("should parse f interpolators with variable without format specifier") {
        "f\"$x and $y%d\"" shouldParseTo fLit(
          "",
          fSeg(ref("x"), " and "),
          fSeg(ref("y"), DecimalIntegral(Alignment.Unspecified, SignFormat.Default, false))
        )
      }
    }

    describe("Invariance for Non-f Interpolators") {

      it("should not parse format specifiers in s interpolators") {
        "s\"value: $x%d rest\"" shouldParseTo sLit("value: ", (ref("x"), "%d rest"))
      }

      it("should not unescape %% or %n in s interpolators") {
        "s\"percent: 100%% %n $x%s\"" shouldParseTo sLit("percent: 100%% %n ", (ref("x"), "%s"))
      }

      it("should not parse format specifiers in raw interpolators") {
        "raw\"$x%d %% %n\"" shouldParseTo interpolatedString(Interpolator.Raw, "", (ref("x"), "%d %% %n"))
      }

      it("should not parse format specifiers in custom interpolators") {
        "custom\"$x%d %% %n\"" shouldParseTo interpolatedString(Interpolator.Custom("custom"), "", (ref("x"), "%d %% %n"))
      }
    }

    describe("Error Recovery and Diagnostic Handling") {

      it("should handle empty escape block (${})") {
        "s\"hello ${} world\"" shouldRecoverWith (
          ParseError.MissingExpression("interpolated string escape").spanning(8, 10)
          ) producing sLit("hello ", (errMissing("interpolated string escape"), " world"))
      }

      it("should handle unclosed escape block (${x without closing brace)") {
        "s\"hello ${name world\"" shouldRecoverWith (
          ParseError.UnclosedDelimiter(Token.BeginInterpolatedEscape, Token.EndInterpolatedEscape).spanning(8, 21)
          ) producing sLit("hello ", (ref("name"), ""))
      }

      it("should handle malformed inner expression inside escape block (${a +})") {
        "s\"value: ${a +} suffix\"" shouldRecoverWith (
          ParseError.UnexpectedToken(Token.EndInterpolatedEscape).spanning(14, 14)
          ) producing sLit("value: ", (infix(ref("a"), "+", errUnexpected(Token.EndInterpolatedEscape)), " suffix"))
      }

      it("should handle multiple errors across different escape segments") {
        "s\"first ${} second ${} third\"" shouldRecoverWith(
          ParseError.MissingExpression("interpolated string escape").spanning(8, 10),
          ParseError.MissingExpression("interpolated string escape").spanning(19, 21)
        ) producing sLit(
          "first ",
          (errMissing("interpolated string escape"), " second "),
          (errMissing("interpolated string escape"), " third")
        )
      }

      it("should handle unclosed interpolated string literal") {
        "s\"unclosed string ${x}" shouldRecoverWith (
          ParseError.UnclosedDelimiter(Token.BeginInterpolatedString(Interpolator.fromName("s")), Token.EndInterpolatedString).spanning(0, 22)
          ) producing sLit("unclosed string ", (ref("x"), ""))
      }

      it("should handle unclosed multi-line interpolated string literal") {
        "s\"\"\"unclosed multiline ${y}" shouldRecoverWith (
          ParseError.UnclosedDelimiter(Token.BeginMultiLineInterpolatedString(Interpolator.fromName("s")), Token.EndInterpolatedString).spanning(0, 27)
          ) producing sLit("unclosed multiline ", (ref("y"), ""))
      }

      it("should handle custom interpolator unclosed string literal") {
        "custom\"unclosed ${x}" shouldRecoverWith (
          ParseError.UnclosedDelimiter(Token.BeginInterpolatedString(Interpolator.Custom("custom")), Token.EndInterpolatedString).spanning(0, 20)
          ) producing interpolatedString(Interpolator.Custom("custom"), "unclosed ", (ref("x"), ""))
      }

      it("should handle lone percent in f interpolator leading part") {
        "f\"hello %\"" shouldRecoverWith (
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.LonePercent).spanning(8, 8)
          ) producing fLitSimple("hello %")
      }

      it("should handle invalid escape in f interpolator leading part") {
        "f\"hello %q world\"" shouldRecoverWith (
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.InvalidEscape('q')).spanning(8, 9)
          ) producing fLitSimple("hello %q world")
      }

      it("should handle unknown conversion in f interpolator specifier") {
        "f\"value: $x%z\"" shouldRecoverWith (
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.UnknownConversion('z')).spanning(11, 12)
          ) producing fLitSimple("value: ", (ref("x"), "%z"))
      }

      it("should handle conflicting flags in f interpolator specifier") {
        "f\"value: $x%-05d\"" shouldRecoverWith (
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.ConflictingFlags('-', '0')).spanning(11, 15)
          ) producing fLitSimple("value: ", (ref("x"), "%-05d"))
      }

      it("should handle precision not permitted in f interpolator specifier") {
        "f\"value: $x%.2d\"" shouldRecoverWith (
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.PrecisionNotPermitted('d')).spanning(11, 14)
          ) producing fLitSimple("value: ", (ref("x"), "%.2d"))
      }

      it("should handle missing datetime suffix in f interpolator specifier") {
        "f\"value: $x%t\"" shouldRecoverWith (
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.MissingDateTimeSuffix).spanning(11, 12)
          ) producing fLitSimple("value: ", (ref("x"), "%t"))
      }

      it("should handle unknown datetime suffix in f interpolator specifier") {
        "f\"value: $x%t?\"" shouldRecoverWith (
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.UnknownDateTimeSuffix('?')).spanning(11, 13)
          ) producing fLitSimple("value: ", (ref("x"), "%t?"))
      }

      it("should handle missing conversion in f interpolator specifier") {
        "f\"value: $x%\"" shouldRecoverWith (
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.MissingConversion).spanning(11, 11)
          ) producing fLitSimple("value: ", (ref("x"), "%"))
      }

      it("should handle multiple invalid format specifiers across segments") {
        "f\"first $a%z second $b%.2d third $c%\"" shouldRecoverWith(
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.UnknownConversion('z')).spanning(10, 11),
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.PrecisionNotPermitted('d')).spanning(22, 25),
          ParseError.InvalidFormatSpecifier(FormatSpecifierError.MissingConversion).spanning(35, 35)
        ) producing fLitSimple("first ", (ref("a"), "%z second "), (ref("b"), "%.2d third "), (ref("c"), "%"))
      }
    }

    describe("Dedicated Position Attribution") {

      it("should produce None for absent leading and trailing string slices (s\"$x$y\")") {
        val result = support.parse("s\"$x$y\"")
        result.errors shouldBe empty
        result.value match {
          case Some(posExpr) =>
            posExpr.value match {
              case InterpolatedString(interpolator, leading, segments) =>
                interpolator shouldBe Interpolator.fromName("s")
                leading shouldBe None
                segments should have size 2
                segments(0).trailing shouldBe None
                segments(0).format shouldBe None
                segments(1).trailing shouldBe None
                segments(1).format shouldBe None
              case other => fail(s"Expected InterpolatedString, got $other")
            }
          case None => fail("Expected successful parse result")
        }
      }

      it("should produce exact positional spans for leading and trailing slices (s\"hello $x world\")") {
        val result = support.parse("s\"hello $x world\"")
        result.errors shouldBe empty
        result.value match {
          case Some(posExpr) =>
            posExpr.value match {
              case InterpolatedString(interpolator, leading, segments) =>
                interpolator shouldBe Interpolator.fromName("s")
                leading shouldBe Some(Pos("hello ", CharIndex(2), CharIndex(7)))
                segments should have size 1
                segments(0).trailing shouldBe Some(Pos(" world", CharIndex(10), CharIndex(15)))
                segments(0).format shouldBe None
              case other => fail(s"Expected InterpolatedString, got $other")
            }
          case None => fail("Expected successful parse result")
        }
      }

      it("should produce exact positional spans for format specifiers and trailing slices (f\"val: $x%+10d rest\")") {
        val result = support.parse("f\"val: $x%+10d rest\"")
        result.errors shouldBe empty
        result.value match {
          case Some(posExpr) =>
            posExpr.value match {
              case InterpolatedString(interpolator, leading, segments) =>
                interpolator shouldBe Interpolator.F
                leading shouldBe Some(Pos("val: ", CharIndex(2), CharIndex(6)))
                segments should have size 1
                segments(0).format shouldBe Some(Pos(DecimalIntegral(Alignment.Right(10), SignFormat.AlwaysSign, false), CharIndex(9), CharIndex(13)))
                segments(0).trailing shouldBe Some(Pos(" rest", CharIndex(14), CharIndex(18)))
              case other => fail(s"Expected InterpolatedString, got $other")
            }
          case None => fail("Expected successful parse result")
        }
      }

      it("should produce unescaped leading slice with exact bounds (f\"rate: 100%% next: $x%d\")") {
        val result = support.parse("f\"rate: 100%% next: $x%d\"")
        result.errors shouldBe empty
        result.value match {
          case Some(posExpr) =>
            posExpr.value match {
              case InterpolatedString(interpolator, leading, segments) =>
                interpolator shouldBe Interpolator.F
                leading shouldBe Some(Pos("rate: 100% next: ", CharIndex(2), CharIndex(19)))
                segments should have size 1
                segments(0).format shouldBe Some(Pos(DecimalIntegral(Alignment.Unspecified, SignFormat.Default, false), CharIndex(22), CharIndex(23)))
                segments(0).trailing shouldBe None
              case other => fail(s"Expected InterpolatedString, got $other")
            }
          case None => fail("Expected successful parse result")
        }
      }
    }
  }
}
