package scair.dialects.builtin

// ██████╗░ ░█████╗░ ░██████╗ ██╗ ░█████╗░
// ██╔══██╗ ██╔══██╗ ██╔════╝ ██║ ██╔══██╗
// ██████╦╝ ███████║ ╚█████╗░ ██║ ██║░░╚═╝
// ██╔══██╗ ██╔══██║ ░╚═══██╗ ██║ ██║░░██╗
// ██████╦╝ ██║░░██║ ██████╔╝ ██║ ╚█████╔╝
// ╚═════╝░ ╚═╝░░╚═╝ ╚═════╝░ ╚═╝ ░╚════╝░

// ░█████╗░ ███████╗ ███████╗ ██╗ ███╗░░██╗ ███████╗
// ██╔══██╗ ██╔════╝ ██╔════╝ ██║ ████╗░██║ ██╔════╝
// ███████║ █████╗░░ █████╗░░ ██║ ██╔██╗██║ █████╗░░
// ██╔══██║ ██╔══╝░░ ██╔══╝░░ ██║ ██║╚████║ ██╔══╝░░
// ██║░░██║ ██║░░░░░ ██║░░░░░ ██║ ██║░╚███║ ███████╗
// ╚═╝░░╚═╝ ╚═╝░░░░░ ╚═╝░░░░░ ╚═╝ ╚═╝░░╚══╝ ╚══════╝

// ████████╗ ██╗░░░██╗ ██████╗░ ███████╗ ░██████╗
// ╚══██╔══╝ ╚██╗░██╔╝ ██╔══██╗ ██╔════╝ ██╔════╝
// ░░░██║░░░ ░╚████╔╝░ ██████╔╝ █████╗░░ ╚█████╗░
// ░░░██║░░░ ░░╚██╔╝░░ ██╔═══╝░ ██╔══╝░░ ░╚═══██╗
// ░░░██║░░░ ░░░██║░░░ ██║░░░░░ ███████╗ ██████╔╝
// ░░░╚═╝░░░ ░░░╚═╝░░░ ╚═╝░░░░░ ╚══════╝ ╚═════╝░

/*≡==---==≡≡≡==---=≡≡*\
||    AFFINE EXPR    ||
\*≡==----==≡==----==≡*/

enum AffineBinaryOp(val symbol: String):
  override def toString = symbol

  case Add extends AffineBinaryOp("+")
  case Minus extends AffineBinaryOp("-")
  case Multiply extends AffineBinaryOp("*")
  case CeilDiv extends AffineBinaryOp("ceildiv")
  case FloorDiv extends AffineBinaryOp("floordiv")
  case Mod extends AffineBinaryOp("mod")

abstract class AffineExpr() {}

case class AffineBinaryOpExpr(
    val op: AffineBinaryOp,
    val lhs: AffineExpr,
    val rhs: AffineExpr,
) extends AffineExpr:

  /** Operator precedence following MLIR's affine grammar:
    *   - Add, Minus bind looser
    *   - Multiply, Mod, FloorDiv, CeilDiv bind tighter
    *
    * Wrap a child in parens if its operator binds looser than ours.
    * Otherwise the printed form reparses with the wrong tree (e.g.
    * `(d0 + d1) mod 8` rendered as `d0 + d1 mod 8` would mean
    * `d0 + (d1 mod 8)` on re-parse).
    *
    * All operators here are LEFT-associative, so a RIGHT child at EQUAL
    * precedence also needs parens: `5 * (15*c mod 4)` must print the parens,
    * else `5 * 15 * c mod 4` reparses as `(5*15*c) mod 4`. The left child only
    * needs parens when strictly looser (left-assoc absorbs equal precedence).
    */
  private def precedence(op: AffineBinaryOp): Int = op match
    case AffineBinaryOp.Add | AffineBinaryOp.Minus       => 1
    case AffineBinaryOp.Multiply | AffineBinaryOp.Mod |
         AffineBinaryOp.FloorDiv | AffineBinaryOp.CeilDiv => 2

  private def needsParens(child: AffineExpr, isRight: Boolean): Boolean = child match
    case AffineBinaryOpExpr(childOp, _, _) =>
      if isRight then precedence(childOp) <= precedence(op)
      else precedence(childOp) < precedence(op)
    case _ => false

  private def wrap(child: AffineExpr, isRight: Boolean): String =
    if needsParens(child, isRight) then s"($child)" else child.toString

  override def toString =
    s"${wrap(lhs, isRight = false)} $op ${wrap(rhs, isRight = true)}"

case class AffineDimExpr(val position: String) extends AffineExpr:

  override def toString = position

case class AffineSymExpr(val position: String) extends AffineExpr:

  override def toString = position

case class AffineConstantExpr(val value: BigInt) extends AffineExpr:

  override def toString = s"$value"

/*≡==---==≡≡≡≡==---=≡≡*\
||     AFFINE MAP     ||
\*≡==----==≡≡==----==≡*/

case class AffineMap(
    val dimensions: Seq[String] = Seq.empty,
    val symbols: Seq[String] = Seq.empty,
    val affineExprs: Seq[AffineExpr] = Seq.empty,
):

  override def toString =
    s"(${dimensions.mkString(", ")})${symbols.mkString("[", ", ", "]")}" +
      s" -> (${affineExprs.mkString(", ")})"

/*≡==---==≡≡≡≡==---=≡≡*\
||     AFFINE SET     ||
\*≡==----==≡≡==----==≡*/

enum AffineConstraintKind(val symbol: String):
  override def toString = symbol

  case GreaterEqual extends AffineConstraintKind(">=")
  case LessEqual extends AffineConstraintKind("<=")
  case Equal extends AffineConstraintKind("==")

case class AffineConstraintExpr(
    val kind: AffineConstraintKind,
    val lhs: AffineExpr,
    val rhs: AffineExpr,
):
  override def toString = s"$lhs $kind $rhs"

case class AffineSet(
    val dimensions: Seq[String] = Seq.empty,
    val symbols: Seq[String] = Seq.empty,
    val affineConstraints: Seq[AffineConstraintExpr] = Seq.empty,
):

  override def toString =
    s"(${dimensions.mkString(", ")})${symbols.mkString("[", ", ", "]")}" +
      s": (${affineConstraints.mkString(", ")})"
