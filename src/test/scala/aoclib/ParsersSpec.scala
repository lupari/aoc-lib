package aoclib

import aoclib.Parsers.*
import org.scalatest.*

class ParsersSpec extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  // pop the operator on the stack before pushing a new one when it binds at least as tightly
  val usual: (Op, Op) => Boolean = (onStack, incoming) =>
    def rank(op: Op) = if op == '*' || op == '/' then 2 else 1
    rank(onStack) >= rank(incoming)
  val leftToRight: (Op, Op) => Boolean = (_, _) => true

  "AST" should "respect precedence" in {
    AST.eval(AST.parse("1 + 2 * 3")(usual)) should be(7L)
    AST.eval(AST.parse("(1 + 2) * 3")(usual)) should be(9L)
    AST.eval(AST.parse("8 - 3 - 2")(usual)) should be(3L)
    AST.eval(AST.parse("8 / 2 / 2")(usual)) should be(2L)
  }

  it should "evaluate strictly left to right when every operator is equal" in {
    AST.eval(AST.parse("1 + 2 * 3")(leftToRight)) should be(9L)
  }

  "Postfix" should "convert to reverse Polish notation and evaluate it" in {
    Postfix.parse("1 + 2 * 3")(usual).mkString should be("123*+")
    Postfix.eval(Postfix.parse("1 + 2 * 3")(usual)) should be(7L)
    Postfix.eval(Postfix.parse("(1 + 2) * 3")(usual)) should be(9L)
    Postfix.eval(Postfix.parse("8 / 2 - 1")(usual)) should be(3L)
  }
