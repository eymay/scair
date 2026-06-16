package scair

import fastparse.*
import org.scalatest.flatspec.*
import scair.dialects.builtin.*
import scair.parse.*

/** Affine expressions must parse with operator precedence (`*`/`mod`/`div`
  * bind tighter than `+`/`-`), matching MLIR. Regression for strided access
  * maps like `d2 * 2 + d4` emitted by `mlir-opt --linalg-generalize-named-ops`
  * for strided convolutions and pooling. */
class AffinePrecedenceTest extends AnyFlatSpec:

  private def parseMap(s: String): AffineMap =
    parse(s, affineMapP(using _)) match
      case Parsed.Success(m, _) => m
      case f: Parsed.Failure    => fail(s"parse failed for `$s`: ${f.msg}")

  private def mul(l: AffineExpr, r: AffineExpr) = AffineBinaryOpExpr(AffineBinaryOp.Multiply, l, r)
  private def addE(l: AffineExpr, r: AffineExpr) = AffineBinaryOpExpr(AffineBinaryOp.Add, l, r)
  private def modE(l: AffineExpr, r: AffineExpr) = AffineBinaryOpExpr(AffineBinaryOp.Mod, l, r)
  private def d(n: String) = AffineDimExpr(n)
  private def c(n: Int) = AffineConstantExpr(n)

  "affineMapP" should "parse a strided access `d2 * 2 + d4` as add(mul(d2,2), d4)" in {
    val m = parseMap("(d0, d1, d2, d3, d4, d5) -> (d0, d1, d2 * 2 + d4, d3 * 2 + d5)")
    assert(m.affineExprs.length == 4)
    assert(m.affineExprs(2) == addE(mul(d("d2"), c(2)), d("d4")))
  }

  it should "left-associate a chain of additions" in {
    val m = parseMap("(d0, d1, d2) -> (d0 + d1 + d2)")
    assert(m.affineExprs.head == addE(addE(d("d0"), d("d1")), d("d2")))
  }

  it should "bind mod tighter than add: `d0 + d1 mod 8`" in {
    val m = parseMap("(d0, d1) -> (d0 + d1 mod 8)")
    assert(m.affineExprs.head == addE(d("d0"), modE(d("d1"), c(8))))
  }

  it should "honor parentheses overriding precedence: `(d0 + d1) * 2`" in {
    val m = parseMap("(d0, d1) -> ((d0 + d1) * 2)")
    assert(m.affineExprs.head == mul(addE(d("d0"), d("d1")), c(2)))
  }
