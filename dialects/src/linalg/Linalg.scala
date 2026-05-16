package scair.dialects.linalg

import fastparse.*

import scair.Printer
import scair.clair.*
import scair.dialects.builtin.*
import scair.ir.*
import scair.parse.*
import scair.parse.Parser

//
// ██╗░░░░░ ██╗ ███╗░░██╗ ░█████╗░ ██╗░░░░░ ░██████╗░
// ██║░░░░░ ██║ ████╗░██║ ██╔══██╗ ██║░░░░░ ██╔════╝░
// ██║░░░░░ ██║ ██╔██╗██║ ███████║ ██║░░░░░ ██║░░██╗░
// ██║░░░░░ ██║ ██║╚████║ ██╔══██║ ██║░░░░░ ██║░░╚██╗
// ███████╗ ██║ ██║░╚███║ ██║░░██║ ███████╗ ╚██████╔╝
// ╚══════╝ ╚═╝ ╚═╝░░╚══╝ ╚═╝░░╚═╝ ╚══════╝ ░╚═════╝░
//

/*≡==---==≡≡≡≡≡==---=≡≡*\
||    ITERATOR TYPE    ||
\*≡==----==≡≡≡==----==≡*/

/** `#linalg.iterator_type<parallel|reduction>`. Used inside the
  * `iterator_types` array on `linalg.generic`.
  */
sealed trait LinalgIteratorType extends ParametrizedAttribute {
  override def name: String = "linalg.iterator_type"
  override def prefix: String = "#"

  def kindName: String

  override def parameters: Seq[Attribute | Seq[Attribute]] =
    Seq(StringData(kindName))

  // Default `printParameters` would wrap parameters in quotes (StringData).
  // We want unquoted enum text.
  override def printParameters(p: Printer): Unit =
    p.print("<", kindName, ">")
}

object LinalgIteratorType {
  case object Parallel extends LinalgIteratorType { val kindName = "parallel" }
  case object Reduction extends LinalgIteratorType { val kindName = "reduction" }
}

given AttributeCompanion[LinalgIteratorType]:
  override def name: String = "linalg.iterator_type"

  override def parse[$: P](using Parser): P[LinalgIteratorType] =
    P("<" ~ ("parallel" | "reduction").! ~ ">").map {
      case "parallel"  => LinalgIteratorType.Parallel
      case "reduction" => LinalgIteratorType.Reduction
    }

/*≡==---===≡≡≡≡≡≡≡≡===---=≡≡*\
||      GENERIC OP        ||
\*≡==----===≡≡≡≡≡===----==≡*/

/** `linalg.generic` with two variadic operand groups (inputs and outputs)
  * plus the indexing-map / iterator-type arrays carried as properties.
  *
  * Scair's mirror derivation puts every Attribute-typed field into the
  * op's *properties* dict, which is what shows up inside the `<{...}>`
  * angle-brace prefix when the op is printed in generic form. That
  * matches upstream MLIR's print shape for `linalg.generic` when only
  * `operandSegmentSizes` is in the props bag — `indexing_maps` and
  * `iterator_types` would normally be trailing attrs, but generic-form
  * print of registered MLIR ops also accepts them as properties.
  */
case class Generic(
    inputs: Seq[Operand[Attribute]] = Seq.empty,
    outputs: Seq[Operand[Attribute]] = Seq.empty,
    indexing_maps: ArrayAttribute[AffineMapAttr],
    iterator_types: ArrayAttribute[LinalgIteratorType],
    body: Region,
    res: Seq[Result[Attribute]] = Seq.empty,
) extends DerivedOperation["linalg.generic"]
    derives OpDefs

/*≡==---=≡≡≡≡=---=≡≡*\
||     INDEX OP      ||
\*≡==----=≡≡=----==≡*/

/** `linalg.index` — yields the current value of a `linalg.generic`
  * iterator inside the body block.
  */
case class Index(
    dim: IntegerAttr,
    result: Result[IndexType],
) extends DerivedOperation["linalg.index"]
    with NoMemoryEffect
    derives OpDefs

/*≡==--=≡≡≡≡=--=≡≡*\
||     YIELD       ||
\*≡==---=≡≡=---==≡*/

/** Terminator for a `linalg.generic` body block. */
case class Yield(
    values: Seq[Operand[Attribute]] = Seq.empty,
) extends DerivedOperation["linalg.yield"]
    with IsTerminator
    with NoMemoryEffect
    derives OpDefs

val LinalgDialect =
  summonDialect[Tuple1[LinalgIteratorType], (Generic, Index, Yield)]
