package scair.parse

import fastparse.*
import scair.*
import scair.dialects.builtin.*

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

// ██████╗░ ░█████╗░ ██████╗░ ░██████╗ ███████╗ ██████╗░
// ██╔══██╗ ██╔══██╗ ██╔══██╗ ██╔════╝ ██╔════╝ ██╔══██╗
// ██████╔╝ ███████║ ██████╔╝ ╚█████╗░ █████╗░░ ██████╔╝
// ██╔═══╝░ ██╔══██║ ██╔══██╗ ░╚═══██╗ ██╔══╝░░ ██╔══██╗
// ██║░░░░░ ██║░░██║ ██║░░██║ ██████╔╝ ███████╗ ██║░░██║
// ╚═╝░░░░░ ╚═╝░░╚═╝ ╚═╝░░╚═╝ ╚═════╝░ ╚══════╝ ╚═╝░░╚═╝

/*≡≡=---=≡≡≡=---=≡≡*\
||      UTILS      ||
\*≡==----=≡=----==≡*/

def checkDistinctP[$: P](name: String, list: Seq[String]): P[Seq[String]] =
  if list.distinct.size != list.size then
    Fail(
      s"Number of $name in Affine Map/Set must be unique! ;)"
    )
  else Pass(list)

def validateAffineExprP[$: P](
    name: String,
    dimsym: String,
    list: Seq[String],
): P[String] =
  if !list.contains(dimsym) then
    println(list.contains(dimsym))
    println(list)
    println(dimsym)
    Fail(
      s"$name \"$dimsym\" used in the expression but not defined! | $dimsym | $list"
    )
  else Pass(dimsym)

val add = AffineBinaryOp.Add
val minus = AffineBinaryOp.Minus
val multiply = AffineBinaryOp.Multiply
val ceildiv = AffineBinaryOp.CeilDiv
val floordiv = AffineBinaryOp.FloorDiv
val mod = AffineBinaryOp.Mod

val greaterequal = AffineConstraintKind.GreaterEqual
val lessequal = AffineConstraintKind.LessEqual
val equal = AffineConstraintKind.Equal

/*≡≡=---==≡≡≡==---=≡≡*\
||    DIMS & SYMS    ||
\*≡==----==≡==----==≡*/

// dim-use-list            ::= `(` ssa-use-list? `)`
// symbol-use-list         ::= `[` ssa-use-list? `]`
// dim-and-symbol-use-list ::= dim-use-list symbol-use-list?

// Affine-map dims/syms are written `d0, d1, …` / `s0, s1, …` in standard MLIR,
// but scair stores dim/sym names as arbitrary strings, and tools (polyfhe's
// uniform-access pass) emit readable names like `slot`, `t0`, `k`, `w`. Accept
// any bare identifier as a dim/sym token; expression-position uses are still
// validated against the declared list (`validateAffineExprP`), so an operator
// keyword (`mod`/`floordiv`/`ceildiv`) — which is never declared — cannot be
// mistaken for a dim. The `affine*ExprP` operator alternations match those
// keywords as literals before falling through to a bare-id dim/sym, so e.g.
// `slot floordiv 8` parses as (dim `slot`) floordiv (const 8), not dim `slot`
// followed by a stray id.
def dimUseP[$: P]: P[String] = bareIdP.!

def symUseP[$: P]: P[String] = bareIdP.!

def dimUseListP[$: P]: P[Seq[String]] =
  P("(" ~ dimUseP.rep(0, sep = ",") ~ ")")
    .flatMap(checkDistinctP("dimensions", _))

def symUseListP[$: P]: P[Seq[String]] =
  P("[" ~ symUseP.rep(0, sep = ",") ~ "]").flatMap(checkDistinctP("symbols", _))

def dimSymUseListP[$: P]: P[(Seq[String], Seq[String])] =
  P(dimUseListP ~ symUseListP.rep(min = 0, max = 1).map(_.flatten))

/*≡==---==≡≡≡==---=≡≡*\
||    AFFINE EXPR    ||
\*≡==----==≡==----==≡*/

//  affine-expr ::= affine-singles `+` affine-expr
//                | affine-singles `-` affine-expr
//                | `-`? integer-literal `*` affine-expr
//                | affine-singles `ceildiv` integer-literal
//                | affine-singles `floordiv` integer-literal
//                | affine-singles `mod` integer-literal

//  multi-dim-affine-expr ::= `(` `)`
//                          | `(` affine-expr (`,` affine-expr)* `)`

//  affine-singles        ::= `(` affine-expr `)`
//                         | `-`affine-singles
//                         | bare-id
//                         | integer-literal

def affineSinglesP[$: P](dims: Seq[String], symbs: Seq[String]): P[AffineExpr] =
  P(
    "(" ~ affineExprP(dims, symbs) ~ ")" | "-" ~ affineSinglesP(dims, symbs) |
      affineDimExprP(dims, symbs) | affineSymExprP(dims, symbs) |
      affineConstantP(dims, symbs)
  )

def affineDimExprP[$: P](
    dims: Seq[String],
    symbs: Seq[String],
): P[AffineDimExpr] =
  P(dimUseP).flatMap(validateAffineExprP("dimension", _, dims))
    .map(AffineDimExpr(_))

def affineSymExprP[$: P](
    dims: Seq[String],
    symbs: Seq[String],
): P[AffineSymExpr] =
  P(symUseP).flatMap(validateAffineExprP("symbol", _, symbs))
    .map(AffineSymExpr(_))

def affineConstantP[$: P](
    dims: Seq[String],
    symbs: Seq[String],
): P[AffineExpr] =
  P(integerLiteralP).map(AffineConstantExpr(_))

// Affine expressions are parsed with operator PRECEDENCE (MLIR semantics):
//   sum    ::= product ( ('+' | '-') product )*        -- lowest precedence
//   product::= single  ( ('*'|'ceildiv'|'floordiv'|'mod') single )*
//   single ::= '(' sum ')' | '-' single | dim | sym | const
// The previous flat alternation had no precedence, so `d2 * 2 + d4` parsed
// `d2 * 2` greedily and left `+ d4` dangling. A left-associative fold over
// each tier fixes that and matches mlir-opt's `--linalg-generalize-named-ops`
// output (strided convs / pooling: `d2 * 2 + d4`).

def affineExprP[$: P](dims: Seq[String], symbs: Seq[String]): P[AffineExpr] =
  affineSumP(dims, symbs)

/** Lowest tier: `+` / `-`, left-associative. */
def affineSumP[$: P](dims: Seq[String], symbs: Seq[String]): P[AffineExpr] =
  P(affineProductP(dims, symbs) ~ (("+" | "-").! ~ affineProductP(dims, symbs)).rep)
    .map { case (first, rest) =>
      rest.foldLeft(first) { case (lhs, (op, rhs)) =>
        AffineBinaryOpExpr(if op == "+" then add else minus, lhs, rhs)
      }
    }

/** Higher tier: `*`, `ceildiv`, `floordiv`, `mod`, left-associative. */
def affineProductP[$: P](dims: Seq[String], symbs: Seq[String]): P[AffineExpr] =
  P(affineSinglesP(dims, symbs) ~ (("*" | "ceildiv" | "floordiv" | "mod").! ~ affineSinglesP(dims, symbs)).rep)
    .map { case (first, rest) =>
      rest.foldLeft(first) { case (lhs, (op, rhs)) =>
        val kind = op match
          case "*"        => multiply
          case "ceildiv"  => ceildiv
          case "floordiv" => floordiv
          case _          => mod
        AffineBinaryOpExpr(kind, lhs, rhs)
      }
    }

def multiDimAffineExprP[$: P](
    dims: Seq[String],
    symbs: Seq[String],
): P[Seq[AffineExpr]] =
  P("(" ~ affineExprP(dims, symbs).rep(0, sep = ",") ~ ")")

/*≡==---==≡≡≡≡==---=≡≡*\
||     AFFINE MAP     ||
\*≡==----==≡≡==----==≡*/

//  affine-map-inline  ::= dim-and-symbol-value-lists `->` multi-dim-affine-expr
//  affine-map-id      ::= `#` suffix-id
//  affine-map-def     ::= affine-map-id `=` affine-map-inline
//  module-header-def  ::= affine-map-def
//  affine-map         ::= affine-map-id | affine-map-inline

def affineMapP[$: P]: P[AffineMap] =
  P(dimSymUseListP.flatMap { (x: (Seq[String], Seq[String])) =>
    P("->" ~ multiDimAffineExprP(x._1, x._2)).map(AffineMap(x._1, x._2, _))
  })

// TODO : implement logic for these two
// def affineMapIDP[$: P]: P[Any] = P( "#" ~ SuffixId )
// def affineMapDefP[$: P]: P[Any] = P( AffineMapID ~ "=" ~ AffineMapInline)
// def affineMapP[$: P]: P[Any] = P( AffineMapInline )

/*≡==---==≡≡≡≡==---=≡≡*\
||     AFFINE SET     ||
\*≡==----==≡≡==----==≡*/

//  integer-set-id      ::= `#` suffix-id
//  integer-set-inline  ::= dim-and-symbol-value-lists `:` '(' affine-constraint-conjunction? ')'
//  integer-set-decl    ::= integer-set-id `=` integer-set-inline
//  integer-set         ::= integer-set-id | integer-set-inline
//  affine-constraint   ::= affine-expr `>=` `affine-expr`
//                        | affine-expr `<=` `affine-expr`
//                        | affine-expr `==` `affine-expr`
//  affine-constraint-conjunction
//    ::= affine-constraint (`,` affine-constraint)*

def affineSetP[$: P]: P[AffineSet] =
  P(dimSymUseListP.flatMap { (x: (Seq[String], Seq[String])) =>
    P(":" ~ "(" ~ affineConstraintP(x._1, x._2).rep(0, sep = ",") ~ ")")
      .map(AffineSet(x._1, x._2, _))
  })

def affineConstraintP[$: P](
    dims: Seq[String],
    symbs: Seq[String],
): P[AffineConstraintExpr] =
  P(greaterEqualP(dims, symbs) | lessEqualP(dims, symbs) | equalP(dims, symbs))

def greaterEqualP[$: P](
    dims: Seq[String],
    symbs: Seq[String],
): P[AffineConstraintExpr] =
  P(affineExprP(dims, symbs) ~ ">=" ~ affineExprP(dims, symbs))
    .map(
      AffineConstraintExpr(greaterequal, _, _)
    )

def lessEqualP[$: P](
    dims: Seq[String],
    symbs: Seq[String],
): P[AffineConstraintExpr] =
  P(affineExprP(dims, symbs) ~ "<=" ~ affineExprP(dims, symbs))
    .map(
      AffineConstraintExpr(lessequal, _, _)
    )

def equalP[$: P](
    dims: Seq[String],
    symbs: Seq[String],
): P[AffineConstraintExpr] =
  P(affineExprP(dims, symbs) ~ "==" ~ affineExprP(dims, symbs))
    .map(
      AffineConstraintExpr(equal, _, _)
    )
