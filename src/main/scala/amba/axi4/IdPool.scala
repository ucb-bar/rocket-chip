// See LICENSE.SiFive for license details.

package freechips.rocketchip.amba.axi4

import chisel3._
import chisel3.util.{OHToUInt, PriorityEncoderOH, UIntToOH, log2Ceil}

import org.chipsalliance.cde.config.Parameters
import org.chipsalliance.diplomacy.lazymodule.{LazyModule, LazyModuleImp}

import freechips.rocketchip.diplomacy.IdRange

/** MemIdPool (struct design, memory_system, DSE v2 iter 24; re-proposed iter 27): a drop-in replacement for
  * AXI4IdIndexer(idBits). Instead of folding an inbound ID to its low idBits (which maps every L2 bank's MSHR i to
  * read ID (2i+1)%16 behind the TLCacheCork), every outstanding read gets an ID that no other outstanding read holds,
  * and every outstanding write one that no other outstanding write holds (two independent pools of 2^idBits).
  * The inbound ID is kept in a per-ID table and restored on R / B.
  * Needs maxFlight == 1 on every inbound ID (TLToAXI4 gives that to each source of a non-FIFO client), so no
  * order between inbound IDs has to be kept. An ID is freed by its last R beat / its B and can be handed out
  * again from the next cycle, when the AXI4UserYanker's one-entry queue for it has drained. */
class AXI4IdPool(idBits: Int)(implicit p: Parameters) extends LazyModule
{
  require (idBits >= 1, s"AXI4IdPool: idBits must be >= 1, not $idBits")
  private val n = 1 << idBits

  val node = AXI4AdapterNode(
    masterFn = { mp =>
      require (mp.masters.forall(_.maxFlight == Some(1)),
        s"AXI4IdPool needs maxFlight == 1 on every inbound ID: ${mp.masters.map(m => m.name -> m.maxFlight)}")
      mp.copy(masters = Seq.tabulate(n) { i => AXI4MasterParameters(
        name      = s"AXI4IdPool[$i]",
        id        = IdRange(i, i+1),
        aligned   = mp.masters.forall(_.aligned),
        maxFlight = Some(1)) })
    },
    slaveFn = { sp => sp })

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    (node.in zip node.out) foreach { case ((in, edgeIn), (out, edgeOut)) =>
      // Everything but the IDs and the request handshakes passes through, as in AXI4IdIndexer
      Connectable.waiveUnmatched(out.ar, in.ar) match { case (lhs, rhs) => lhs.squeezeAll :<>= rhs.squeezeAll }
      Connectable.waiveUnmatched(out.aw, in.aw) match { case (lhs, rhs) => lhs.squeezeAll :<>= rhs.squeezeAll }
      Connectable.waiveUnmatched(out.w,  in.w)  match { case (lhs, rhs) => lhs.squeezeAll :<>= rhs.squeezeAll }
      Connectable.waiveUnmatched(in.b,  out.b)  match { case (lhs, rhs) => lhs.squeezeAll :<>= rhs.squeezeAll }
      Connectable.waiveUnmatched(in.r,  out.r)  match { case (lhs, rhs) => lhs.squeezeAll :<>= rhs.squeezeAll }

      // reads
      val rFree = RegInit(((BigInt(1) << n) - 1).U(n.W))            // 1 = free
      val rOrig = Reg(Vec(n, UInt(in.ar.bits.id.getWidth.W)))
      val rAny  = rFree.orR
      val rPick = PriorityEncoderOH(rFree)                          // from the register only
      out.ar.valid   := in.ar.valid && rAny
      in .ar.ready   := out.ar.ready && rAny
      out.ar.bits.id := OHToUInt(rPick)
      when (out.ar.fire) { rOrig(OHToUInt(rPick)) := in.ar.bits.id }
      in.r.bits.id := rOrig(out.r.bits.id)
      val rDone = Mux(out.r.fire && out.r.bits.last, UIntToOH(out.r.bits.id, n), 0.U(n.W))
      rFree := (rFree & ~Mux(out.ar.fire, rPick, 0.U(n.W))) | rDone
      assert (!out.r.valid || !rFree(out.r.bits.id), "AXI4IdPool: R on a read ID that is not allocated")

      // writes (one B per AW)
      val wFree = RegInit(((BigInt(1) << n) - 1).U(n.W))
      val wOrig = Reg(Vec(n, UInt(in.aw.bits.id.getWidth.W)))
      val wAny  = wFree.orR
      val wPick = PriorityEncoderOH(wFree)
      out.aw.valid   := in.aw.valid && wAny
      in .aw.ready   := out.aw.ready && wAny
      out.aw.bits.id := OHToUInt(wPick)
      when (out.aw.fire) { wOrig(OHToUInt(wPick)) := in.aw.bits.id }
      in.b.bits.id := wOrig(out.b.bits.id)
      val wDone = Mux(out.b.fire, UIntToOH(out.b.bits.id, n), 0.U(n.W))
      wFree := (wFree & ~Mux(out.aw.fire, wPick, 0.U(n.W))) | wDone
      assert (!out.b.valid || !wFree(out.b.bits.id), "AXI4IdPool: B on a write ID that is not allocated")

      // W-AFTER-AW (harp debug, iter_34 "Simulator deadlock"): AW is held back while the pool is empty, so W must be
      // too. Otherwise the W beats of writes whose AW is still waiting reach the slave first. FireSim's FASED ingress
      // can't drain W without its AW (its wQueue holds 2 writes), so it stalls, the outstanding writes' B never
      // returns, no write ID is freed, and the held AW never issues: deadlock. Pass W only for a write whose AW has
      // issued: wPend = AWs issued whose W burst hasn't finished (<= n, since an ID is freed by its B, after its W).
      val wPend = RegInit(0.U(log2Ceil(n + 1).W))
      val wGo   = wPend =/= 0.U                                     // from the register only
      out.w.valid := in.w.valid && wGo
      in .w.ready := out.w.ready && wGo
      wPend := wPend + out.aw.fire.asUInt - (out.w.fire && out.w.bits.last).asUInt
      assert (!(out.w.fire && out.w.bits.last) || wPend =/= 0.U, "AXI4IdPool: W burst without an issued AW")
    }
  }
}

object AXI4IdPool
{
  def apply(idBits: Int)(implicit p: Parameters): AXI4Node =
  {
    val axi4pool = LazyModule(new AXI4IdPool(idBits))
    axi4pool.node
  }
}
