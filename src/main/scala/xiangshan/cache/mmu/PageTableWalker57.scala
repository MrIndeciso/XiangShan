/***************************************************************************************
* Copyright (c) 2021-2025 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
* Copyright (c) 2024-2025 Institute of Information Engineering, Chinese Academy of Sciences
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xiangshan.cache.mmu

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import xiangshan._
import xiangshan.cache.{HasDCacheParameters, MemoryOpConstants}
import utils._
import utility._
import freechips.rocketchip.diplomacy.{LazyModule, LazyModuleImp}
import freechips.rocketchip.tilelink._
import freechips.rocketchip.util.PseudoLRU
import xiangshan.backend.fu.{PMPReqBundle, PMPRespBundle}

/** Extended host translation. Guest walks remain on the existing Sv39/Sv48 walkers. */
class PTW57IO()(implicit p: Parameters) extends MMUIOBaseBundle with HasPtwConst {
  val req = Flipped(Decoupled(new Bundle {
    val req_info = new L2TlbInnerBundle
    val l2Hit = Bool()
    val l3Hit = Bool()
    val ppn = UInt(gvpnLen.W)
  }))
  val resp = Decoupled(new Bundle {
    val source = UInt(bSourceWidth.W)
    val s2xlate = UInt(2.W)
    val resp = new PtwMergeResp
    val h_resp = new HptwResp
    val hostLeaf = Option.when(EnableRevimap)(Valid(new HostLeafRefill))
  })
  val llptw = Decoupled(new LLPTWInBundle)
  val hptw = new Bundle {
    val req = Decoupled(new Bundle {
      val source = UInt(bSourceWidth.W)
      val id = UInt(log2Up(l2tlbParams.llptwsize).W)
      val gvpn = UInt(ptePPNLen.W)
    })
    val resp = Flipped(Valid(new Bundle { val h_resp = new HptwResp }))
  }
  val mem = new Bundle {
    val req = Decoupled(new L2TlbMemReqBundle)
    val resp = Flipped(Valid(UInt(XLEN.W)))
    val block = Input(UInt(512.W))
    val respId = Input(UInt(log2Up(MemReqWidth).W))
    val error = Input(Bool())
    val masks = Input(UInt(HostWalkSources.W))
    val mask = Input(Bool())
  }
  val pmp = new Bundle {
    val req = Valid(new PMPReqBundle(if (EnableEcpt) 6 else 3))
    val resp = Flipped(new PMPRespBundle)
  }
  val refill = Output(new Bundle {
    val nativePwc = Bool()
    val req_info = new L2TlbInnerBundle
    val level = UInt(log2Up(Level + 1).W)
  })
  val bitmap = Option.when(HasBitmapCheck)(new Bundle {
    val req = Decoupled(new bitmapReqBundle)
    val resp = Flipped(Decoupled(new bitmapRespBundle))
  })
}

class PTW57()(implicit p: Parameters) extends XSModule with HasPtwConst with HasPerfEvents {
  val io = IO(new PTW57IO)
  require(EnableSv57)
  require(Set(16, 21).contains(RevimapPageBits))
  require(!HasBitmapCheck, "Research host translation does not implement bitmap checks")
  val idle :: issue :: waitMem :: finish :: drain :: ecpt :: Nil = Enum(6)
  val state = RegInit(idle)
  val vpn = Reg(UInt(vpnLen.W))
  val source = Reg(UInt(bSourceWidth.W))
  val asid = Reg(UInt(asidLen.W))
  val root = Reg(UInt(ptePPNLen.W))
  val base = Reg(UInt(ptePPNLen.W))
  val level = Reg(UInt(log2Up(Level + 1).W))
  val custom = RegInit(false.B)
  val nonNative = RegInit(false.B)
  val pte = Reg(new PteBundle)
  val pf = RegInit(false.B)
  val af = RegInit(false.B)
  val walkGlobal = RegInit(false.B)
  val contextChanged = io.csr.satp.changed || io.csr.vsatp.changed || io.csr.hgatp.changed
  val flush = io.sfence.valid || contextChanged
  // Match the native PWC: a VA-specific fence invalidates leaf translations,
  // not cached nonleaf pointers. All fences still cancel an in-flight walk.
  // In SfenceBundle, rs1/rs2 mean that the corresponding operand is x0.
  val fenceNonleaf = io.sfence.valid && !io.sfence.bits.hv && !io.sfence.bits.hg &&
    !io.csr.priv.virt && io.sfence.bits.rs1
  val inputVpn = io.req.bits.req_info.vpn
  val mode = io.csr.satp.mode
  val revimap = EnableRevimap.B && (mode === 12.U || mode === 13.U)
  val region48 = HostTranslation.canonical(inputVpn, 48)
  val region57 = HostTranslation.canonical(inputVpn, RevimapMiddleBits)
  val useCustom = revimap && !region48 && region57
  val useEcpt = EnableEcpt.B && mode === 13.U && !region57
  val inputRoot = if (EnableRevimap) Mux(useCustom, io.csr.revimapRoot57.get, io.csr.satp.ppn) else io.csr.satp.ppn

  // Each nonleaf depth has a 32-entry, four-way PWC. Entries hold the
  // next table pointer and accumulated G bit; the deepest matching prefix wins.
  val cacheHit = WireInit(false.B)
  val cachePpn = WireInit(0.U(ptePPNLen.W))
  val cacheGlobal = WireInit(false.B)
  val cacheLevel = WireInit(RevimapLevels.U(level.getWidth.W))
  val refillCache = WireInit(false.B)
  if (EnableRevimap) {
    for (depth <- 1 until RevimapLevels) {
      val prefixLow = RevimapPageBits - 12 + RevimapIndexBits * (RevimapLevels - depth)
      val prefixHigh = RevimapMiddleBits - 13
      val valid = RegInit(VecInit(Seq.fill(8)(0.U(4.W))))
      val tags = Reg(Vec(8, Vec(4, UInt((prefixHigh - prefixLow + 1).W))))
      val roots = Reg(Vec(8, Vec(4, UInt(44.W))))
      val asids = Reg(Vec(8, Vec(4, UInt(asidLen.W))))
      val ppns = Reg(Vec(8, Vec(4, UInt(44.W))))
      val globals = Reg(Vec(8, Vec(4, Bool())))
      val plru = Seq.fill(8)(new PseudoLRU(4))
      val tag = inputVpn(prefixHigh, prefixLow)
      val set = tag(2, 0)
      val hits = VecInit((0 until 4).map(w => valid(set)(w) && tags(set)(w) === tag &&
        roots(set)(w) === inputRoot && asids(set)(w) === io.csr.satp.asid)).asUInt
      when (hits.orR) {
        cacheHit := true.B
        cachePpn := Mux1H(hits, ppns(set))
        cacheGlobal := Mux1H(hits, globals(set))
        cacheLevel := (RevimapLevels - depth).U
      }
      val fillSet = vpn(prefixLow + 2, prefixLow)
      for (s <- 0 until 8) {
        when (io.req.fire && useCustom && hits.orR && set === s.U) { plru(s).access(OHToUInt(hits)) }
        when (refillCache && !flush && level === (RevimapLevels - depth + 1).U && fillSet === s.U) {
          val way = Mux(valid(s).andR, plru(s).way, PriorityEncoder(~valid(s)))
          valid(s) := valid(s) | UIntToOH(way, 4)
          tags(s)(way) := vpn(prefixHigh, prefixLow)
          roots(s)(way) := root
          asids(s)(way) := asid
          ppns(s)(way) := io.mem.resp.bits.asTypeOf(new PteBundle).getPPN()
          globals(s)(way) := walkGlobal || io.mem.resp.bits.asTypeOf(new PteBundle).perm.g
          plru(s).access(way)
        }
        when (fenceNonleaf) {
          val invalidate = VecInit((0 until 4).map(w => io.sfence.bits.rs2 ||
            (asids(s)(w) === io.sfence.bits.id && !globals(s)(w)))).asUInt
          valid(s) := valid(s) & ~invalidate
        }
        when (contextChanged) { valid(s) := 0.U }
      }
    }
  }
  io.req.ready := state === idle && !flush
  when (io.req.fire) {
    assert(io.req.bits.req_info.s2xlate === noS2xlate, "Extended translation is host-only")
    vpn := inputVpn
    source := io.req.bits.req_info.source
    asid := io.csr.satp.asid
    root := inputRoot
    val nativeHit = !useCustom && !useEcpt && (io.req.bits.l2Hit || io.req.bits.l3Hit)
    base := Mux(nativeHit, io.req.bits.ppn, Mux(useCustom && cacheHit, cachePpn, inputRoot))
    walkGlobal := useCustom && cacheHit && cacheGlobal
    level := Mux(useCustom, cacheLevel,
      Mux(nativeHit, Mux(io.req.bits.l2Hit, 1.U, 2.U),
        Mux(revimap && region48, 3.U, Mux(mode === 11.U, 5.U, 4.U))))
    custom := useCustom
    nonNative := useCustom || useEcpt
    pf := false.B
    af := false.B
    pte := 0.U.asTypeOf(pte)
    val badRoot = (RevimapPageBits == 16).B && useCustom && inputRoot(RevimapIndexBits - 10, 0).orR
    val outOfRange = revimap && mode === 12.U && !region57
    pf := badRoot || outOfRange
    state := Mux(badRoot || outOfRange, finish, Mux(useEcpt, ecpt, issue))
  }
  val radixIndex = MuxLookup(level, 0.U(9.W))((0 to 5).map { l =>
    val low = 9 * l
    val index = if (low >= vpnLen) 0.U(9.W) else vpn((low + 8) min (vpnLen - 1), low).pad(9)
    l.U -> index
  })
  val customIndex = MuxLookup(level, 0.U(RevimapIndexBits.W))((1 to RevimapLevels).map { l =>
    val low = RevimapPageBits - 12 + RevimapIndexBits * (l - 1)
    l.U -> vpn(low + RevimapIndexBits - 1, low)
  })
  val index = Mux(custom, customIndex, radixIndex)
  val fullAddress = (base.pad(64) << 12) + (index.pad(64) << 3)
  val overflow = fullAddress(fullAddress.getWidth - 1, PAddrBits).orR
  io.mem.req.valid := state === issue && !io.mem.mask && !flush &&
    !io.pmp.resp.ld && !io.pmp.resp.mmio && !overflow
  io.mem.req.bits.addr := fullAddress
  io.mem.req.bits.id := Ptw57ReqId.U
  io.mem.req.bits.hptw_bypassed := false.B
  io.pmp.req.valid := state === issue && !flush
  io.pmp.req.bits.addr := fullAddress
  io.pmp.req.bits.size := 3.U
  io.pmp.req.bits.cmd := TlbCmd.read
  when (state === issue) {
    when (overflow || io.pmp.resp.ld || io.pmp.resp.mmio) { af := true.B; state := finish }
      .elsewhen (io.mem.req.fire) { state := waitMem }
  }
  val returned = io.mem.resp.bits.asTypeOf(new PteBundle)
  val leafLevel = Mux(custom, (if (RevimapPageBits == 16) 0 else 1).U, level)
  val badFormat = returned.isPf(leafLevel, io.csr.mPBMTE) ||
    (custom && (Mux(level > 1.U, returned.isLeaf(), !returned.isLeaf()) ||
      returned.n =/= 0.U || Mux(returned.isLeaf(),
        returned.getPPN()(RevimapPageBits - 13, 0).orR,
        (RevimapPageBits == 16).B && returned.getPPN()(RevimapIndexBits - 10, 0).orR))) ||
    (!custom && level === 0.U && !returned.isLeaf()) ||
    (!custom && level === 5.U && returned.isLeaf())
  when (state === waitMem && io.mem.resp.valid) {
    pte := returned
    pte.perm.g := returned.perm.g || walkGlobal
    walkGlobal := walkGlobal || returned.perm.g
    pf := badFormat
    af := returned.isAf() || io.mem.error
    when (badFormat || returned.isAf() || returned.isLeaf() || io.mem.error) { state := finish }
      .otherwise {
        base := returned.getPPN()
        level := level - 1.U
        state := issue
        refillCache := custom && level > 1.U
      }
  }
  io.resp.valid := state === finish && !flush
  io.resp.bits.source := source
  io.resp.bits.s2xlate := noS2xlate
  // A custom 64KiB leaf stores an aligned physical base. Normalize only the
  // internal refill into the existing NAPOT representation (no N bit on disk).
  val responsePte = WireDefault(pte)
  if (RevimapPageBits == 16) {
    when (custom) {
      responsePte.n := 1.U
      responsePte.ppn := Cat(pte.ppn(pte.ppn.getWidth - 1, 4), 8.U(4.W))
    }
  }
  io.resp.bits.resp.apply(pf, af, Mux(custom, (if (RevimapPageBits == 16) 0 else 1).U, level), responsePte, vpn, asid,
    io.csr.hgatp.vmid, vpn(sectortlbwidth - 1, 0), not_super = false, not_merge = true, cf = false.B)
  io.resp.bits.resp.not_super := !custom && level === 0.U
  io.resp.bits.h_resp := 0.U.asTypeOf(io.resp.bits.h_resp)
  io.resp.bits.hostLeaf.foreach { leaf =>
    leaf.valid := nonNative && !pf && !af
    leaf.bits.vpn := vpn
    leaf.bits.asid := asid
    leaf.bits.pte := responsePte.asUInt
    leaf.bits.level := Mux(custom, (if (RevimapPageBits == 16) 0 else 1).U, level)
  }
  when (io.resp.fire) { state := idle }
  // The native PWC understands standard radix levels 0..3. Custom Revimap
  // tables and ECPT buckets must never be interpreted as native cache lines.
  io.refill.nativePwc := state === issue && !custom && level <= 3.U
  io.refill.req_info.vpn := vpn
  io.refill.req_info.source := source
  io.refill.req_info.s2xlate := noS2xlate
  io.refill.level := level
  io.llptw.valid := false.B
  io.llptw.bits := 0.U.asTypeOf(io.llptw.bits)
  io.hptw.req.valid := false.B
  io.hptw.req.bits := 0.U.asTypeOf(io.hptw.req.bits)

  if (EnableEcpt) {
    val hashed = Module(new EcptWalker)
    hashed.io.req.valid := io.req.fire && useEcpt
    hashed.io.req.bits.vpn := inputVpn
    hashed.io.req.bits.ways := io.csr.ecpt.get
    hashed.io.flush := flush
    hashed.io.mem.mask := io.mem.masks
    hashed.io.mem.denied := io.pmp.resp.ld || io.pmp.resp.mmio || hashed.io.mem.req.bits.address(63, PAddrBits).orR
    hashed.io.mem.req.ready := io.mem.req.ready && state === ecpt
    hashed.io.mem.resp.valid := io.mem.resp.valid && state === ecpt
    hashed.io.mem.resp.bits.id := io.mem.respId - Ptw57ReqId.U
    hashed.io.mem.resp.bits.data := io.mem.block
    hashed.io.mem.resp.bits.error := io.mem.error
    hashed.io.resp.ready := state === ecpt
    when (state === ecpt) {
      io.mem.req.valid := hashed.io.mem.req.valid
      io.mem.req.bits.addr := hashed.io.mem.req.bits.address
      // Preserve the carry when mapping local IDs 0..3 onto shared IDs 7..10.
      io.mem.req.bits.id := Ptw57ReqId.U +& hashed.io.mem.req.bits.id
      io.pmp.req.valid := true.B
      io.pmp.req.bits.addr := hashed.io.mem.req.bits.address
      io.pmp.req.bits.size := 6.U
      when (hashed.io.resp.fire) {
        pte := hashed.io.resp.bits.pte.asTypeOf(new PteBundle)
        level := hashed.io.resp.bits.level
        pf := hashed.io.resp.bits.pf || hashed.io.resp.bits.pte.asTypeOf(new PteBundle).isPf(hashed.io.resp.bits.level, io.csr.mPBMTE) ||
          !hashed.io.resp.bits.pte.asTypeOf(new PteBundle).isLeaf()
        af := hashed.io.resp.bits.af
        state := finish
      }
    }
    // The engine continues draining after fences; forward its responses even while idle.
    hashed.io.mem.resp.valid := io.mem.resp.valid && (state === ecpt || state === idle || state === drain)
    io.req.ready := state === idle && hashed.io.req.ready && !flush
  }
  when (state === drain && io.mem.resp.valid) { state := idle }
  when (flush) {
    // A coincident response has already retired the outstanding read. Repeated
    // fences while draining must not recycle its ID before that response arrives.
    state := Mux((state === waitMem || state === drain) && !io.mem.resp.valid, drain, idle)
  }
  XSPerfAccumulate("extended_host_walk", io.req.fire)
  val perfEvents = Seq("extended_host_walk" -> io.req.fire, "extended_host_busy" -> (state =/= idle))
  generatePerfEvent()
}
