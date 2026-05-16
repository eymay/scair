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

val TensorDialect =
  summonDialect[EmptyTuple, Tuple1[Empty]]
