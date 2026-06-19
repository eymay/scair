package scair.dialects.tensor

import scair.clair.*
import scair.dialects.builtin.*
import scair.ir.*

//
// ████████╗ ███████╗ ███╗░░██╗ ░██████╗░ ░█████╗░ ██████╗░
// ╚══██╔══╝ ██╔════╝ ████╗░██║ ██╔════╝░ ██╔══██╗ ██╔══██╗
// ░░░██║░░░ █████╗░░ ██╔██╗██║ ╚█████╗░░ ██║░░██║ ██████╔╝
// ░░░██║░░░ ██╔══╝░░ ██║╚████║ ░╚═══██╗░ ██║░░██║ ██╔══██╗
// ░░░██║░░░ ███████╗ ██║░╚███║ ██████╔╝░ ╚█████╔╝ ██║░░██║
// ░░░╚═╝░░░ ╚══════╝ ╚═╝░░╚══╝ ╚═════╝░░ ░╚════╝░ ╚═╝░░╚═╝
//

/*≡==---==≡≡≡≡=---=≡≡*\
||      EMPTY OP     ||
\*≡==----==≡≡=----==≡*/

/** `tensor.empty()` — an uninitialized tensor. Used as the destination
  * operand for `linalg.generic` reductions. Only the static shape
  * variant is modeled here; dynamic-shape `tensor.empty(%d0, %d1, ...)`
  * is not yet supported.
  */
case class Empty(
    result: Result[RankedTensorType]
) extends DerivedOperation["tensor.empty"]
    with NoMemoryEffect
    derives OpDefs

/*≡==---==≡≡≡≡≡≡≡==---=≡≡*\
||   COLLAPSE_SHAPE OP    ||
\*≡==----==≡≡≡≡≡==----==≡*/

/** `tensor.collapse_shape %src [[0, 1], ...]` — merge contiguous groups of
  * dimensions into single dimensions. The `reassociation` attribute is an
  * array of arrays of i64: each inner array lists the source dims collapsed
  * into one result dim. Static-shape only.
  */
case class CollapseShape(
    src: Operand[RankedTensorType],
    result: Result[RankedTensorType],
    reassociation: ArrayAttribute[ArrayAttribute[IntegerAttr]],
) extends DerivedOperation["tensor.collapse_shape"]
    with NoMemoryEffect
    derives OpDefs

/*≡==---==≡≡≡≡≡==---=≡≡*\
||   EXPAND_SHAPE OP    ||
\*≡==----==≡≡≡==----==≡*/

/** `tensor.expand_shape %src [[0, 1], ...] output_shape [...]` — the inverse
  * of [[CollapseShape]]: split single dimensions into contiguous groups.
  * `reassociation` maps each source dim to the result dims it expands into.
  * The static `output_shape` is carried so the result type is recoverable.
  */
case class ExpandShape(
    src: Operand[RankedTensorType],
    result: Result[RankedTensorType],
    reassociation: ArrayAttribute[ArrayAttribute[IntegerAttr]],
    static_output_shape: DenseArrayAttr,
) extends DerivedOperation["tensor.expand_shape"]
    with NoMemoryEffect
    derives OpDefs

/*≡==---==≡≡≡≡==---=≡≡*\
||     EXTRACT OP     ||
\*≡==----==≡≡==----==≡*/

/** `tensor.extract %t[%i, %j] : tensor<...>` — read the scalar element at the
  * given indices. Value semantics (no memory effect). Mirrors upstream MLIR
  * `tensor.extract`; used when materializing a `linalg.generic` into explicit
  * loops (the per-iteration scalar load).
  */
case class Extract(
    tensor: Operand[RankedTensorType],
    indices: Seq[Operand[IndexType]] = Seq.empty,
    result: Result[Attribute],
) extends DerivedOperation["tensor.extract"]
    with NoMemoryEffect
    derives OpDefs

/*≡==---==≡≡≡≡==---=≡≡*\
||      INSERT OP     ||
\*≡==----==≡≡==----==≡*/

/** `tensor.insert %scalar into %dest[%i, %j] : tensor<...>` — produce a new
  * tensor equal to `dest` with `scalar` written at the given indices (value
  * semantics, so it returns a tensor). Mirrors upstream MLIR `tensor.insert`;
  * the per-iteration scalar store when materializing a `linalg.generic`.
  */
case class Insert(
    scalar: Operand[Attribute],
    dest: Operand[RankedTensorType],
    indices: Seq[Operand[IndexType]] = Seq.empty,
    result: Result[RankedTensorType],
) extends DerivedOperation["tensor.insert"]
    with NoMemoryEffect
    derives OpDefs

val TensorDialect =
  summonDialect[EmptyTuple, (Empty, CollapseShape, ExpandShape, Extract, Insert)]
