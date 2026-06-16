package scair
import fastparse.*
import org.scalatest.flatspec.*
import scair.parse.*
class BareIdAffineTest extends AnyFlatSpec:
  def ok(s: String): Boolean = parse(s, affineMapP(using _)).isInstanceOf[Parsed.Success[?]]
  "bareid affine" should "parse readable dim names + floordiv/mod" in {
    val cases = Seq(
      ("(t0, t1, slot)[] -> (2 * (slot floordiv 8) + t0, 2 * (slot mod 8) + t1)", true),
      ("(slot)[] -> (slot mod 8)", true),
      ("(d0, d1)[] -> (d0 + d1)", true),            // classic d-names still work
      ("(k, w)[] -> ((k * 7 + w) mod 8)", true),    // our matvec form
      ("(i)[s0] -> (i + s0)", true),                // symbol use
    )
    for (s, want) <- cases do
      val got = ok(s); println(f"$got%-6s (want $want%-6s) $s")
      assert(got == want, s)
  }
