package xiangshan.cache.mmu

import chisel3._
import chisel3.util._

/** Read-only ECPT lookup. Software owns insertion and incremental migration.
  * One candidate per way, selected from old/new tables using the old-table pointer.
  * Reads may complete in any order; no result is returned until all candidates resolve.
  */
class EcptWalker extends Module {
  val io = IO(new Bundle {
    val req = Flipped(Decoupled(new Bundle {
      val vpn = UInt(52.W)
      val ways = Vec(4, new EcptWayDescriptor)
    }))
    val flush = Input(Bool())
    val mem = new Bundle {
      val req = Decoupled(new Bundle { val address = UInt(64.W); val id = UInt(2.W) })
      val resp = Flipped(Valid(new Bundle { val data = UInt(512.W); val id = UInt(2.W); val error = Bool() }))
      val mask = Input(UInt(4.W))
      val denied = Input(Bool())
    }
    val resp = Decoupled(new Bundle {
      val pte = UInt(64.W)
      val level = UInt(2.W)
      val pf = Bool()
      val af = Bool()
    })
  })
  val idle :: lookup :: finish :: drain :: Nil = Enum(4)
  val state = RegInit(idle)
  val vpn = Reg(UInt(52.W))
  val ways = Reg(Vec(4, new EcptWayDescriptor))
  val issued = RegInit(0.U(4.W))
  val completed = RegInit(0.U(4.W))
  val hit = RegInit(0.U(4.W))
  val failed = RegInit(0.U(4.W))
  val ptes = Reg(Vec(4, UInt(64.W)))
  val candidates = Seq.fill(4)(Module(new EcptCandidate))
  for (i <- 0 until 4) {
    candidates(i).io.tag := (if (i < 2) vpn >> 3 else vpn >> 12)
    candidates(i).io.descriptor := ways(i)
  }
  val valid = VecInit(candidates.map(_.io.valid)).asUInt
  val active = VecInit(ways.map(_.active)).asUInt
  val pending = issued & ~completed
  val eligible = valid & ~issued & ~io.mem.mask
  val selected = PriorityEncoder(eligible)
  val selectedAddress = VecInit(candidates.map(_.io.address))(selected)
  io.req.ready := state === idle && !io.flush
  io.mem.req.valid := state === lookup && eligible.orR && !io.mem.denied && !io.flush
  io.mem.req.bits.id := selected
  io.mem.req.bits.address := selectedAddress

  val bucket = Module(new EcptBucketLookup)
  val twoMb = io.mem.resp.bits.id(1)
  bucket.io.bucket := io.mem.resp.bits.data
  bucket.io.tag := Mux(twoMb, vpn >> 12, vpn >> 3)
  bucket.io.offset := Mux(twoMb, vpn(11, 9), vpn(2, 0))
  val packedPte = Cat(0.U(1.W), bucket.io.pbmt, 0.U(7.W), 0.U(8.W), bucket.io.ppn, 0.U(2.W), bucket.io.flags)
  io.resp.valid := state === finish && !io.flush
  io.resp.bits.pte := Mux1H(hit, ptes)
  io.resp.bits.level := Mux(hit(3, 2).orR, 1.U, 0.U)
  io.resp.bits.pf := PopCount(hit) =/= 1.U
  io.resp.bits.af := failed.orR

  when (io.req.fire) {
    vpn := io.req.bits.vpn
    ways := io.req.bits.ways
    issued := 0.U
    completed := 0.U
    hit := 0.U
    failed := 0.U
    state := lookup
  }
  val invalid = ~valid & ~completed
  val denied = Mux(state === lookup && eligible.orR && io.mem.denied, UIntToOH(selected, 4), 0.U(4.W))
  val received = Mux(io.mem.resp.valid && (state === lookup || state === drain), UIntToOH(io.mem.resp.bits.id, 4), 0.U(4.W))
  when (state === lookup) {
    issued := issued | invalid | denied | Mux(io.mem.req.fire, UIntToOH(selected, 4), 0.U)
    completed := completed | invalid | denied | received
    failed := failed | (invalid & active) | denied |
      Mux(received.orR && (io.mem.resp.bits.error || (bucket.io.hit && bucket.io.malformed)), received, 0.U)
    when (received.orR) {
      assert((pending & received).orR, "ECPT response without an outstanding candidate")
      ptes(io.mem.resp.bits.id) := packedPte
      when (bucket.io.hit) { hit := hit | received }
    }
    when (completed.andR) { state := finish }
  }
  when (state === drain) {
    completed := completed | received
    when ((pending & ~received) === 0.U) { state := idle }
  }
  when (io.resp.fire) { state := idle }
  // A fence cannot recycle an ID until every old read has returned.
  when (io.flush) {
    state := Mux((pending & ~received).orR, drain, idle)
    completed := completed | received
  }
}
