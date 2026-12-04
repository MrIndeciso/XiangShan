package xiangshan.cache.mmu

import chisel3._
import chisel3.reflect.DataMirror
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.chipsalliance.cde.config.Parameters
import top._
import system.SoCParamsKey
import utility.{LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan._

class HostGeometryHarness extends Module {
  val io = IO(new Bundle {
    val vpn = Input(UInt(52.W))
    val tag = Input(UInt(49.W))
    val ppn = Input(UInt(44.W))
    val level = Input(UInt(3.W))
    val canonical48 = Output(Bool())
    val canonical57 = Output(Bool())
    val hit = Output(Bool())
    val result = Output(UInt(44.W))
  })
  io.canonical48 := HostTranslation.canonical(io.vpn, 48)
  io.canonical57 := HostTranslation.canonical(io.vpn, 57)
  io.hit := HostTranslation.pageTagMatch(io.tag, io.vpn, io.level, sector = 3)
  io.result := HostTranslation.pagePpn(io.ppn, io.vpn, io.level)
}

/** Exercise the actual sector-TLB refill, tag comparison and PPN reconstruction. */
class Revimap64kTlbHarness(implicit p: Parameters) extends XSModule {
  val io = IO(new Bundle {
    val baseVpn = Input(UInt(52.W))
    val vpn = Input(UInt(52.W))
    val asid = Input(UInt(16.W))
    val hit = Output(Bool())
    val ppn = Output(UInt(36.W))
  })
  val refill = WireInit(0.U.asTypeOf(new PtwRespS2))
  refill.s1.entry.tag := io.baseVpn >> 3
  refill.s1.entry.ppn := (0x80208 >> 3).U
  refill.s1.entry.n.get := 1.U
  refill.s1.entry.asid := 7.U
  val entry = Wire(new TlbSectorEntry(true, true))
  entry.apply(refill)
  io.hit := entry.hit(io.vpn, io.asid, vmid = 0.U, hasS2xlate = false.B)
  io.ppn := entry.genPPN()(io.vpn)
}

class HostLeafCacheHarness(implicit p: Parameters) extends XSModule {
  val io = IO(new PtwCacheIO)
  val cache = Module(new PtwCache)
  io <> cache.io
  val broadcast = utility.sram.SramHelper.genBroadCastBundleTop()
  broadcast := 0.U.asTypeOf(broadcast)
  utility.ClockGate.genTeSrc.cgen := false.B
}

class HostTranslationTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val annotations = Seq(VerilatorBackendAnnotation)
  private val mask64 = (BigInt(1) << 64) - 1
  private def crc(tag: BigInt, seed: BigInt): BigInt = {
    var x = seed
    for (b <- (0 until 49).reverse) {
      val feedback = ((x >> 31) ^ (tag >> b)) & 1
      x = ((x << 1) & 0xffffffffL) ^ (if (feedback == 1) BigInt("04c11db7", 16) else BigInt(0))
    }
    x
  }
  private def zeroInputs(d: Data): Unit = d match {
    case r: Record => r.elements.values.foreach(zeroInputs)
    case v: Vec[_] => v.foreach(zeroInputs)
    case b: Bool if DataMirror.directionOf(b) == ActualDirection.Input => b.poke(false.B)
    case u: UInt if DataMirror.directionOf(u) == ActualDirection.Input => u.poke(0.U)
    case _ =>
  }
  private def config(base: Parameters): Parameters = base.alterPartial {
    case XSCoreParamsKey => base(XSTileKey).head
    case LogUtilsOptionsKey => LogUtilsOptions(false, false, true)
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
  }

  it should "cache validated host leaves with exact coverage permissions namespaces and fences" in {
    test(new HostLeafCacheHarness()(config(new Revimap64Ecpt64kFpgaConfig))).withAnnotations(annotations) { m =>
      zeroInputs(m.io)
      m.io.resp.ready.poke(true.B)
      def context(mode: Int = 13, asid: Int = 7): Unit = {
        m.io.csr_dup.foreach { c => c.satp.mode.poke(mode.U); c.satp.asid.poke(asid.U) }
      }
      context()
      m.clock.step(5)
      val middle = (BigInt(1) << 36) + 0x12340
      val outer = (BigInt(1) << 50) + 0x12340
      val ppn = BigInt(0x80200)
      def fill(vpn: BigInt, n: Boolean, level: Int, global: Boolean = false): Unit = {
        val leaf = m.io.hostLeaf.get
        leaf.bits.vpn.poke(vpn.U); leaf.bits.asid.poke(7.U)
        leaf.bits.level.poke(level.U)
        val flags = if (global) 0xeb else 0xcb // executable, read-only, A/D set
        leaf.bits.pte.poke(((if (n) BigInt(1) << 63 else BigInt(0)) |
          ((ppn + (if (n) 8 else 0)) << 10) | flags).U)
        leaf.valid.poke(true.B); leaf.ready.expect(true.B)
        m.clock.step(); leaf.valid.poke(false.B); m.clock.step()
      }
      def lookup(vpn: BigInt, hit: Boolean, n: Boolean = false, level: Int = 0, single: Boolean = false): Unit = {
        m.io.req.bits.req_info.vpn.poke(vpn.U)
        m.io.req.valid.poke(true.B)
        var t = 0
        while (!m.io.req.ready.peek().litToBoolean && t < 20) { m.clock.step(); t += 1 }
        assert(t < 20)
        m.clock.step(); m.io.req.valid.poke(false.B)
        t = 0
        while (!m.io.resp.valid.peek().litToBoolean && t < 20) { m.clock.step(); t += 1 }
        assert(t < 20)
        m.io.resp.bits.hit.expect(hit.B)
        if (hit) {
          val entry = m.io.resp.bits.stage1.entry((vpn & 7).toInt)
          entry.n.get.expect((if (n) 1 else 0).U)
          entry.level.get.expect(level.U)
          entry.ppn.expect(((ppn + (if (n) 8 else 0)) >> 3).U)
          entry.perm.get.r.expect(true.B); entry.perm.get.w.expect(false.B)
          entry.perm.get.x.expect(true.B); entry.perm.get.a.expect(true.B)
          m.io.resp.bits.stage1.not_merge.expect(single.B)
          m.io.resp.bits.stage1.not_super.expect(single.B)
        }
        m.clock.step(2)
      }
      def fence(vpn: BigInt, allAsids: Boolean, asid: Int = 7): Unit = {
        m.io.sfence_dup.foreach { f =>
          f.valid.poke(true.B); f.bits.rs1.poke(false.B); f.bits.rs2.poke(allAsids.B)
          f.bits.addr.poke((vpn << 12).U); f.bits.id.poke(asid.U)
        }
        m.clock.step(); m.io.sfence_dup.foreach(_.valid.poke(false.B)); m.clock.step(3)
      }
      fill(middle, true, 0)
      for (i <- 0 until 16) lookup(middle + i, true, n = true)
      lookup(middle - 1, false); lookup(middle + 16, false)
      context(asid = 8); lookup(middle, false); context()
      context(mode = 11); lookup(middle, false); context()
      fence(middle + 7, allAsids = false, asid = 8); lookup(middle, true, n = true)
      fence(middle + 7, allAsids = false); lookup(middle, false)
      fill(middle, true, 0, global = true)
      fence(middle, allAsids = false); lookup(middle, true, n = true)
      fence(middle + 15, allAsids = true); lookup(middle, false)
      fill(outer, false, 0)
      lookup(outer, true, single = true); lookup(outer + 1, false)
      val superVpn = outer & ~BigInt(511)
      fence(outer, allAsids = true)
      fill(superVpn, false, 1)
      lookup(superVpn + 511, true, level = 1); lookup(superVpn + 512, false)
      // Native SP refill wins a simultaneous write-port collision.
      m.io.refill.bits.levelOH.sp.poke(true.B)
      m.io.refill.bits.level_dup(0).poke(1.U)
      m.io.refill.bits.sel_pte_dup(0).poke(((ppn << 10) | 0xcb).U)
      m.io.refill.bits.req_info_dup(0).vpn.poke(middle.U)
      m.io.hostLeaf.get.valid.poke(true.B)
      m.io.hostLeaf.get.ready.expect(false.B)
      m.clock.step()
      m.io.refill.bits.levelOH.sp.poke(false.B)
      m.io.hostLeaf.get.valid.poke(false.B)
      lookup(middle, false) // same VPN native entry cannot satisfy custom lookup
      context(mode = 11); lookup(middle, true, level = 1); context()
      m.io.csr_dup.foreach(_.satp.changed.poke(true.B))
      m.io.hostLeaf.get.ready.expect(false.B)
      m.clock.step(); m.io.csr_dup.foreach(_.satp.changed.poke(false.B)); m.clock.step(3)
      lookup(superVpn, false)
      locally {
      m.reset.poke(true.B); m.clock.step(2); m.reset.poke(false.B)
      zeroInputs(m.io)
      m.io.resp.ready.poke(true.B)
      m.io.csr_dup.foreach { c => c.satp.mode.poke(13.U); c.satp.asid.poke(7.U) }
      m.clock.step(5)
      val base = (BigInt(1) << 50) + 0x12340
      val ppn = BigInt(0x80200)
      val leaf = m.io.hostLeaf.get
      def setLeaf(i: Int): Unit = {
        leaf.bits.vpn.poke((base + i).U)
        leaf.bits.asid.poke(7.U); leaf.bits.level.poke(0.U)
        leaf.bits.pte.poke((((ppn + i) << 10) | 0xcf).U)
      }
      // Fill all 16 PLRU ways without lookups. The next fill replaces the
      // oldest entry. Query it on that same edge, with a different new PPN.
      for (i <- 0 until 16) {
        setLeaf(i); leaf.valid.poke(true.B); leaf.ready.expect(true.B)
        m.clock.step(); leaf.valid.poke(false.B); m.clock.step()
      }
      setLeaf(16); leaf.valid.poke(true.B)
      m.io.req.bits.req_info.vpn.poke(base.U); m.io.req.valid.poke(true.B)
      m.io.req.ready.expect(true.B); leaf.ready.expect(true.B)
      m.clock.step(); m.io.req.valid.poke(false.B); leaf.valid.poke(false.B)
      var wait = 0
      while (!m.io.resp.valid.peek().litToBoolean && wait < 10) { m.clock.step(); wait += 1 }
      assert(wait < 10)
      m.io.resp.bits.hit.expect(true.B)
      m.io.resp.bits.stage1.entry(0).ppn.expect((ppn >> 3).U)
      m.io.resp.bits.stage1.entry(0).ppn_low.expect((ppn & 7).U)
      m.clock.step()
      // Hold three lookups in the cache pipeline while refills replace every
      // backing way. The queued responses must retain their original data.
      m.reset.poke(true.B); m.clock.step(2); m.reset.poke(false.B)
      zeroInputs(m.io)
      m.io.csr_dup.foreach { c => c.satp.mode.poke(13.U); c.satp.asid.poke(7.U) }
      m.clock.step(5)
      for (i <- 0 until 16) {
        setLeaf(i); leaf.valid.poke(true.B); leaf.ready.expect(true.B)
        m.clock.step(); leaf.valid.poke(false.B); m.clock.step()
      }
      for (i <- 0 until 3) {
        m.io.req.bits.req_info.vpn.poke((base + i).U)
        m.io.req.valid.poke(true.B); m.io.req.ready.expect(true.B)
        m.clock.step()
      }
      m.io.req.valid.poke(false.B)
      for (i <- 16 until 48) {
        setLeaf(i); leaf.valid.poke(true.B); leaf.ready.expect(true.B)
        m.clock.step()
      }
      leaf.valid.poke(false.B); m.io.resp.ready.poke(true.B)
      for (i <- 0 until 3) {
        var delay = 0
        while (!m.io.resp.valid.peek().litToBoolean && delay < 10) { m.clock.step(); delay += 1 }
        assert(delay < 10)
        m.io.resp.bits.req_info.vpn.expect((base + i).U)
        m.io.resp.bits.hit.expect(true.B)
        m.io.resp.bits.stage1.entry(0).ppn.expect(((ppn + i) >> 3).U)
        m.io.resp.bits.stage1.entry(0).ppn_low.expect(((ppn + i) & 7).U)
        m.clock.step()
      }
      }
    }
  }

  behavior of "host translation geometry"
  it should "keep execution, cache, physical-address, and guest settings identical across all experiments" in {
    val baseline = new Radix48FpgaConfig
    val baselineCore = baseline(XSTileKey).head
    val variants = Seq(new Radix57FpgaConfig, new Revimap57FpgaConfig, new Radix64FpgaConfig, new Revimap64EcptFpgaConfig, new Revimap55_64kFpgaConfig, new Revimap64Ecpt64kFpgaConfig)
    for (variant <- variants) {
      variant(XSTileKey).size shouldBe 1
      val core = variant(XSTileKey).head
      core.copy(HostVAddrBits = 48, EnableSv57 = false, EnableRevimap = false, EnableEcpt = false, RevimapPageBits = 21) shouldBe baselineCore
      variant(SoCParamsKey).PAddrBits shouldBe baseline(SoCParamsKey).PAddrBits
      core.GPAddrBitsSv48x4 shouldBe 50
      xiangshan.backend.datapath.DataConfig.VAddrBits(config(variant)) shouldBe core.HostVAddrBits
    }
  }

  it should "classify both signed canonical ranges and preserve every supported leaf offset" in {
    test(new HostGeometryHarness).withAnnotations(annotations) { m =>
      val cases = Seq(BigInt(0), (BigInt(1) << 47) - 1, BigInt(1) << 47,
        -(BigInt(1) << 47), -(BigInt(1) << 47) - 1, (BigInt(1) << 56) - 1,
        BigInt(1) << 56, -(BigInt(1) << 56), -(BigInt(1) << 56) - 1, mask64)
      for (address <- cases) {
        val unsigned = address & mask64
        val signed = if (unsigned.testBit(63)) unsigned - (BigInt(1) << 64) else unsigned
        m.io.vpn.poke((unsigned >> 12).U)
        m.io.tag.poke((unsigned >> 15).U)
        m.io.ppn.poke(0.U)
        m.io.level.poke(0.U)
        m.io.canonical48.expect((signed >= -(BigInt(1) << 47) && signed < (BigInt(1) << 47)).B)
        m.io.canonical57.expect((signed >= -(BigInt(1) << 56) && signed < (BigInt(1) << 56)).B)
      }
      val random = new scala.util.Random(57264)
      for (_ <- 0 until 200; level <- 0 to 4) {
        val vpn = BigInt(52, random)
        val bits = 9 * level
        val mask = (BigInt(1) << bits) - 1
        val ppn = BigInt(44, random) & ~mask
        m.io.vpn.poke(vpn.U)
        m.io.tag.poke((vpn >> 3).U)
        m.io.ppn.poke(ppn.U)
        m.io.level.poke(level.U)
        m.io.hit.expect(true.B)
        m.io.result.expect((ppn | (vpn & mask)).U)
        m.io.tag.poke(((vpn ^ (BigInt(1) << (bits max 3))) >> 3).U)
        m.io.hit.expect(false.B)
      }
    }
  }

  it should "refill one 64KiB TLB entry covering exactly sixteen subpages with correct physical offsets" in {
    test(new Revimap64kTlbHarness()(config(new Revimap64Ecpt64kFpgaConfig))).withAnnotations(annotations) { m =>
      val base = (BigInt(1) << 36) + 0x12340
      m.io.baseVpn.poke(base.U)
      m.io.asid.poke(7.U)
      for (offset <- -1 to 16) {
        m.io.vpn.poke((base + offset).U)
        m.io.hit.expect((offset >= 0 && offset < 16).B)
        if (offset >= 0 && offset < 16) m.io.ppn.expect((0x80200 + offset).U)
      }
      m.io.vpn.poke(base.U)
      m.io.asid.poke(8.U)
      m.io.hit.expect(false.B)
    }
  }

  it should "walk three-level 64KiB tables, reuse both PWC depths, and normalize full-page offsets" in {
    test(new PTW57()(config(new Revimap64Ecpt64kFpgaConfig))).withAnnotations(annotations) { m =>
      zeroInputs(m.io)
      m.io.csr.satp.mode.poke(13.U)
      m.io.csr.satp.asid.poke(7.U)
      m.io.csr.revimapRoot57.get.poke(0x80000.U)
      m.io.mem.req.ready.poke(true.B)
      val a = (BigInt(1) << 48) + 0x12340000
      def request(va: BigInt): Unit = {
        m.io.req.bits.req_info.vpn.poke(((va & mask64) >> 12).U)
        m.io.req.valid.poke(true.B)
        m.io.req.ready.expect(true.B)
        m.clock.step()
        m.io.req.valid.poke(false.B)
      }
      def answer(base: BigInt, shift: Int, va: BigInt, pte: BigInt): Unit = {
        m.io.mem.req.valid.expect(true.B)
        m.io.mem.req.bits.addr.expect((base + (((va & mask64) >> shift) & 8191) * 8).U)
        m.clock.step()
        m.io.mem.resp.bits.poke(pte.U)
        m.io.mem.resp.valid.poke(true.B)
        m.clock.step()
        m.io.mem.resp.valid.poke(false.B)
      }
      def finish(fault: Boolean = false): Unit = {
        m.io.resp.valid.expect(true.B)
        m.io.resp.bits.resp.entry(0).pf.expect(fault.B)
        m.io.resp.bits.resp.entry(0).af.expect(false.B)
        if (!fault) {
          m.io.resp.bits.resp.entry(0).level.get.expect(0.U)
          m.io.resp.bits.resp.entry(0).n.get.expect(1.U)
          m.io.resp.bits.resp.entry(0).perm.get.g.expect(true.B)
          m.io.resp.bits.resp.not_super.expect(false.B)
        }
        m.io.resp.ready.poke(true.B)
        m.clock.step()
        m.io.resp.ready.poke(false.B)
      }
      def fence(): Unit = {
        m.io.sfence.bits.rs1.poke(true.B)
        m.io.sfence.bits.rs2.poke(true.B)
        m.io.sfence.valid.poke(true.B); m.clock.step(); m.io.sfence.valid.poke(false.B)
      }
      request(a)
      answer(0x80000000L, 42, a, (BigInt(0x90000) << 10) | 0x21)
      answer(0x90000000L, 29, a, (BigInt(0x91000) << 10) | 1)
      answer(0x91000000L, 16, a, (BigInt(0xa0000) << 10) | 0xcf)
      finish()
      // Deep prefix hit skips both nonleaf reads, including across subpages.
      for (i <- 0 until 16) {
        val va = a + (i << 12)
        request(va)
        answer(0x91000000L, 16, va, (BigInt(0xa0000) << 10) | 0xcf)
        finish()
      }
      // New middle index retains just the first PWC depth.
      val b = a + (BigInt(1) << 29)
      request(b)
      answer(0x90000000L, 29, b, (BigInt(0x92000) << 10) | 1)
      answer(0x92000000L, 16, b, (BigInt(0xa0000) << 10) | 0xcf)
      finish()
      // Misaligned leaf and next-table pointers fault, never entering the PWC.
      request(a)
      answer(0x91000000L, 16, a, (BigInt(0xa0001) << 10) | 0xcf)
      finish(true)
      fence()
      request(a)
      answer(0x80000000L, 42, a, (BigInt(0x90001) << 10) | 1)
      finish(true)
      // Fence and ASID changes force a fresh walk.
      m.io.csr.satp.asid.poke(8.U)
      request(a)
      answer(0x80000000L, 42, a, 0)
      finish(true)
      // Five distinct prefixes mapping to one set replace the oldest entry
      // in both four-way caches; revisiting it must start at the root.
      fence()
      for (i <- 0 until 5) {
        val va = a + (BigInt(i) << 45)
        request(va)
        answer(0x80000000L, 42, va, (BigInt(0x90000) << 10) | 0x21)
        answer(0x90000000L, 29, va, (BigInt(0x91000) << 10) | 1)
        answer(0x91000000L, 16, va, (BigInt(0xa0000) << 10) | 0xcf)
        finish()
      }
      request(a)
      answer(0x80000000L, 42, a, 0)
      finish(true)
      // Root alignment is checked before issuing any memory request.
      m.io.csr.revimapRoot57.get.poke(0x80001.U)
      request(a)
      m.io.mem.req.valid.expect(false.B)
      finish(true)
      m.io.csr.revimapRoot57.get.poke(0x80000.U)
      // Both edges outside signed 55 bits fault in two-region mode without reads.
      m.io.csr.satp.mode.poke(12.U)
      for (va <- Seq(BigInt(1) << 54, -(BigInt(1) << 54) - 1)) {
        request(va)
        m.io.mem.req.valid.expect(false.B)
        finish(true)
      }
    }
  }

  behavior of "ECPT candidates"
  it should "match the independent CRC model and select exactly one old or new bucket per way" in {
    test(new EcptCandidate).withAnnotations(annotations) { m =>
      zeroInputs(m.io)
      val random = new scala.util.Random(20250930)
      m.io.descriptor.active.poke(true.B)
      m.io.descriptor.resizing.poke(true.B)
      m.io.descriptor.oldPpn.poke(0x80000.U)
      m.io.descriptor.newPpn.poke(0x90000.U)
      m.io.descriptor.oldMask.poke(511.U)
      m.io.descriptor.newMask.poke(1023.U)
      for (_ <- 0 until 200) {
        val tag = BigInt(49, random)
        val oldSeed = BigInt(32, random)
        val newSeed = BigInt(32, random)
        val oldIndex = crc(tag, oldSeed) & 511
        m.io.tag.poke(tag.U)
        m.io.descriptor.oldSeed.poke(oldSeed.U)
        m.io.descriptor.newSeed.poke(newSeed.U)
        for (pointer <- Seq(BigInt(0), oldIndex, oldIndex + 1, BigInt(512))) {
          m.io.descriptor.pointer.poke(pointer.U)
          val useNew = oldIndex < pointer
          val index = if (useNew) crc(tag, newSeed) & 1023 else oldIndex
          val base = if (useNew) BigInt(0x90000000L) else BigInt(0x80000000L)
          m.io.address.expect((base + index * 64).U)
          m.io.migrated.expect(useNew.B)
          m.io.valid.expect(true.B)
        }
      }
      m.io.descriptor.oldMask.poke(510.U)
      m.io.valid.expect(false.B)
    }
  }

  behavior of "packed ECPT buckets"
  it should "decode all eight slots and reject a colliding tag without truncating high virtual bits" in {
    test(new EcptBucketLookup).withAnnotations(annotations) { m =>
      val tag = (BigInt(1) << 48) + 12345
      var bucket = tag | (BigInt(1) << 49)
      for (slot <- 0 until 8) {
        val ppn = (BigInt(1) << 35) + slot
        val entry = BigInt(1) | (ppn << 1) | (BigInt(0xcf) << 37) | (BigInt(2) << 45)
        bucket |= entry << (64 + slot * 56)
      }
      m.io.bucket.poke(bucket.U)
      m.io.tag.poke(tag.U)
      for (slot <- 0 until 8) {
        m.io.offset.poke(slot.U)
        m.io.hit.expect(true.B)
        m.io.ppn.expect(((BigInt(1) << 35) + slot).U)
        m.io.flags.expect(0xcf.U)
        m.io.pbmt.expect(2.U)
        m.io.malformed.expect(false.B)
      }
      m.io.tag.poke((tag ^ (BigInt(1) << 48)).U)
      m.io.hit.expect(false.B)
    }
  }

  behavior of "extended host walkers"
  it should "use the current request cache tag, retain 2MiB offsets, and invalidate on fences" in {
    test(new PTW57()(config(new Revimap57FpgaConfig))).withAnnotations(annotations) { m =>
      zeroInputs(m.io)
      m.io.csr.satp.mode.poke(12.U)
      m.io.csr.satp.asid.poke(7.U)
      m.io.csr.revimapRoot57.get.poke(0x80000.U)
      m.io.mem.req.ready.poke(true.B)
      m.io.resp.ready.poke(false.B)
      def request(address: BigInt): Unit = {
        m.io.req.bits.req_info.vpn.poke((address >> 12).U)
        m.io.req.valid.poke(true.B)
        m.io.req.ready.expect(true.B)
        m.clock.step()
        m.io.req.valid.poke(false.B)
      }
      def answer(value: BigInt): Unit = {
        m.io.mem.req.valid.expect(true.B)
        m.clock.step()
        m.io.mem.resp.bits.poke(value.U)
        m.io.mem.resp.valid.poke(true.B)
        m.clock.step()
        m.io.mem.resp.valid.poke(false.B)
      }
      def finish(): Unit = {
        m.io.resp.valid.expect(true.B)
        m.clock.step(2)
        m.io.resp.valid.expect(true.B)
        m.io.resp.bits.resp.entry(0).level.get.expect(1.U)
        m.io.resp.bits.resp.entry(0).pf.expect(false.B)
        m.io.resp.bits.resp.entry(0).af.expect(false.B)
        m.io.resp.ready.poke(true.B)
        m.clock.step()
        m.io.resp.ready.poke(false.B)
      }
      val a = (BigInt(1) << 48) + 0x123000
      val b = (BigInt(1) << 49) + 0x1ff000
      for (address <- Seq(a, b)) {
        request(address)
        m.io.mem.req.bits.addr.expect(((BigInt(0x80000) << 12) + ((address >> 39) & 0x3ffff) * 8).U)
        answer((BigInt(0x90000) << 10) | 1)
        m.io.mem.req.bits.addr.expect(((BigInt(0x90000) << 12) + ((address >> 21) & 0x3ffff) * 8).U)
        answer((BigInt(0xa0000) << 10) | 0xcf)
        finish()
      }
      request(a)
      m.io.mem.req.bits.addr.expect(((BigInt(0x90000) << 12) + ((a >> 21) & 0x3ffff) * 8).U)
      answer((BigInt(0xa0000) << 10) | 0xcf)
      finish()
      m.io.sfence.bits.rs1.poke(true.B)
      m.io.sfence.bits.rs2.poke(true.B)
      m.io.sfence.valid.poke(true.B)
      m.clock.step()
      m.io.sfence.valid.poke(false.B)
      request(a)
      m.io.mem.req.bits.addr.expect(((BigInt(0x80000) << 12) + ((a >> 39) & 0x3ffff) * 8).U)
      // Cancel an issued read; its ID cannot be reused until it returns.
      m.clock.step()
      m.io.sfence.valid.poke(true.B)
      m.clock.step()
      m.io.sfence.valid.poke(false.B)
      m.io.req.ready.expect(false.B)
      m.io.mem.resp.valid.poke(true.B)
      m.io.mem.resp.bits.poke((BigInt(0x90000) << 10 | 1).U)
      m.clock.step()
      m.io.mem.resp.valid.poke(false.B)
      m.io.req.ready.expect(true.B)
      m.io.resp.valid.expect(false.B)
    }
  }

  for (smallPages <- Seq(false, true); threeRegions <- Seq(false, true)) {
    it should s"match native nonleaf fence scope for ${if (smallPages) "64KiB" else "2MiB"} and ${if (threeRegions) 3 else 2} regions" in {
      val baseConfig = (smallPages, threeRegions) match {
        case (false, false) => new Revimap57FpgaConfig
        case (false, true) => new Revimap64EcptFpgaConfig
        case (true, false) => new Revimap55_64kFpgaConfig
        case (true, true) => new Revimap64Ecpt64kFpgaConfig
      }
      test(new PTW57()(config(baseConfig))).withAnnotations(annotations) { m =>
        zeroInputs(m.io)
        m.io.csr.satp.mode.poke((if (threeRegions) 13 else 12).U)
        m.io.csr.satp.asid.poke(7.U)
        m.io.csr.revimapRoot57.get.poke(0x80000.U)
        m.io.mem.req.ready.poke(true.B)
        val va = (BigInt(1) << 48) + 0x12340000
        val shifts = if (smallPages) Seq(42, 29, 16) else Seq(39, 21)
        val bases = if (smallPages) Seq(BigInt(0x80000000L), BigInt(0x90000000L), BigInt(0x91000000L))
                    else Seq(BigInt(0x80000000L), BigInt(0x90000000L))
        val indexMask = (BigInt(1) << (if (smallPages) 13 else 18)) - 1
        def request(): Unit = {
          m.io.req.bits.req_info.vpn.poke((va >> 12).U)
          m.io.req.valid.poke(true.B); m.io.req.ready.expect(true.B)
          m.clock.step(); m.io.req.valid.poke(false.B)
        }
        def answer(index: Int, global: Boolean = false, leafPpn: BigInt = 0xa0000): Unit = {
          m.io.mem.req.valid.expect(true.B)
          m.io.mem.req.bits.addr.expect((bases(index) + ((va >> shifts(index)) & indexMask) * 8).U)
          m.clock.step()
          val leaf = index == shifts.size - 1
          val ppn = if (leaf) leafPpn else bases(index + 1) >> 12
          val flags = if (leaf) 0xcf else if (global && index == 0) 0x21 else 1
          m.io.mem.resp.bits.poke(((ppn << 10) | flags).U)
          m.io.mem.resp.valid.poke(true.B); m.clock.step(); m.io.mem.resp.valid.poke(false.B)
        }
        def walk(cached: Boolean, global: Boolean = false, leafPpn: BigInt = 0xa0000): Unit = {
          request()
          for (i <- (if (cached) shifts.size - 1 else 0) until shifts.size) answer(i, global, leafPpn)
          m.io.resp.valid.expect(true.B)
          m.io.resp.bits.resp.entry(0).pf.expect(false.B)
          m.io.resp.bits.resp.entry(0).af.expect(false.B)
          m.io.resp.bits.resp.entry(0).perm.get.g.expect(global.B)
          val normalizedPpn = if (smallPages) leafPpn | 8 else leafPpn
          m.io.resp.bits.resp.entry(0).ppn.expect((normalizedPpn >> 3).U)
          m.io.resp.ready.poke(true.B); m.clock.step(); m.io.resp.ready.poke(false.B)
        }
        def fence(allVa: Boolean, allAsids: Boolean, asid: Int = 7, hv: Boolean = false, hg: Boolean = false): Unit = {
          m.io.sfence.bits.rs1.poke(allVa.B); m.io.sfence.bits.rs2.poke(allAsids.B)
          m.io.sfence.bits.addr.poke(va.U); m.io.sfence.bits.id.poke(asid.U)
          m.io.sfence.bits.hv.poke(hv.B); m.io.sfence.bits.hg.poke(hg.B)
          m.io.sfence.valid.poke(true.B); m.clock.step(); m.io.sfence.valid.poke(false.B)
          m.io.sfence.bits.hv.poke(false.B); m.io.sfence.bits.hg.poke(false.B)
        }
        walk(cached = false)
        // A targeted leaf update must retain both pointer depths and reread
        // the changed leaf, rather than returning the previous mapping.
        for (allAsids <- Seq(false, true)) {
          fence(allVa = false, allAsids = allAsids)
          walk(cached = true, leafPpn = 0xb0000)
        }
        fence(allVa = true, allAsids = false, asid = 8)
        walk(cached = true)
        fence(allVa = true, allAsids = false)
        walk(cached = false)
        fence(allVa = true, allAsids = true, hv = true)
        walk(cached = true)
        fence(allVa = true, allAsids = true, hg = true)
        walk(cached = true)
        m.io.csr.priv.virt.poke(true.B)
        fence(allVa = true, allAsids = true)
        m.io.csr.priv.virt.poke(false.B)
        walk(cached = true)
        fence(allVa = true, allAsids = true)
        walk(cached = false, global = true)
        // An ancestor's G bit protects every deeper cached pointer from an
        // ASID-specific fence; an all-ASID fence still invalidates it.
        fence(allVa = true, allAsids = false)
        walk(cached = true, global = true)
        fence(allVa = true, allAsids = true)
        walk(cached = false, global = true)
        for (changed <- Seq(m.io.csr.satp.changed, m.io.csr.vsatp.changed, m.io.csr.hgatp.changed)) {
          changed.poke(true.B); m.clock.step(); changed.poke(false.B)
          walk(cached = false, global = true)
        }
        // A response coincident with a targeted fence must not install a
        // pointer from the cancelled walk, even though existing PWC entries
        // are retained by this kind of fence.
        for (coincident <- Seq(true, false)) {
          fence(allVa = true, allAsids = true)
          request(); m.io.mem.req.valid.expect(true.B); m.clock.step()
          m.io.mem.resp.bits.poke(((bases(1) >> 12 << 10) | 1).U)
          m.io.mem.resp.valid.poke(coincident.B)
          fence(allVa = false, allAsids = true)
          m.io.mem.resp.valid.poke(false.B)
          if (!coincident) {
            m.io.req.ready.expect(false.B)
            m.io.mem.resp.valid.poke(true.B); m.clock.step(); m.io.mem.resp.valid.poke(false.B)
          }
          m.io.resp.valid.expect(false.B)
          walk(cached = false)
        }
      }
    }
  }

  it should "block PMP-denied reads and reject a misaligned custom 2MiB leaf" in {
    test(new PTW57()(config(new Revimap57FpgaConfig))).withAnnotations(annotations) { m =>
      zeroInputs(m.io)
      m.io.csr.satp.mode.poke(12.U)
      m.io.csr.revimapRoot57.get.poke(0x80000.U)
      m.io.req.bits.req_info.vpn.poke((BigInt(1) << 36).U)
      m.io.req.valid.poke(true.B)
      m.clock.step()
      m.io.req.valid.poke(false.B)
      m.io.pmp.resp.ld.poke(true.B)
      m.io.mem.req.valid.expect(false.B)
      m.clock.step()
      m.io.resp.valid.expect(true.B)
      m.io.resp.bits.resp.entry(0).af.expect(true.B)
      m.io.resp.ready.poke(true.B)
      m.clock.step()
      m.io.pmp.resp.ld.poke(false.B)
      m.io.resp.ready.poke(false.B)
      m.io.mem.req.ready.poke(true.B)
      m.io.req.valid.poke(true.B)
      m.clock.step()
      m.io.req.valid.poke(false.B)
      m.clock.step()
      m.io.mem.resp.valid.poke(true.B)
      m.io.mem.resp.bits.poke(((BigInt(0x90000) << 10) | 1).U)
      m.clock.step()
      m.io.mem.resp.valid.poke(false.B)
      m.clock.step()
      m.io.mem.resp.valid.poke(true.B)
      m.io.mem.resp.bits.poke(((BigInt(0xa0001) << 10) | 0xcf).U)
      m.clock.step()
      m.io.mem.resp.valid.poke(false.B)
      m.io.resp.valid.expect(true.B)
      m.io.resp.bits.resp.entry(0).pf.expect(true.B)
      m.io.resp.bits.resp.entry(0).af.expect(false.B)
    }
  }

  for (wide <- Seq(false, true)) {
    it should s"resume radix${if (wide) 64 else 57} walks at native cached levels and qualify PWC refills" in {
      val baseConfig = if (wide) new Radix64FpgaConfig else new Radix57FpgaConfig
      test(new PTW57()(config(baseConfig))).withAnnotations(annotations) { m =>
        zeroInputs(m.io)
        m.io.csr.satp.mode.poke((if (wide) 11 else 10).U)
        m.io.csr.satp.ppn.poke(0x80000.U)
        m.io.mem.req.ready.poke(true.B)
        m.io.resp.ready.poke(true.B)
        val vpn = ((BigInt(1) << (if (wide) 60 else 50)) | BigInt("123456000", 16)) >> 12
        for ((l2, l3) <- Seq((false, false), (false, true), (true, false), (true, true))) {
          m.io.req.bits.req_info.vpn.poke(vpn.U)
          m.io.req.bits.l2Hit.poke(l2.B)
          m.io.req.bits.l3Hit.poke(l3.B)
          m.io.req.bits.ppn.poke(0x90000.U)
          m.io.req.valid.poke(true.B)
          m.io.req.ready.expect(true.B)
          m.clock.step()
          m.io.req.valid.poke(false.B)
          val first = if (l2) 1 else if (l3) 2 else if (wide) 5 else 4
          var base = BigInt(if (l2 || l3) 0x90000 else 0x80000)
          for (level <- first to 0 by -1) {
            val mask = if (level == 5) 127 else 511
            val index = (vpn >> (9 * level)) & mask
            m.io.mem.req.valid.expect(true.B)
            m.io.mem.req.bits.addr.expect(((base << 12) + index * 8).U)
            m.io.refill.level.expect(level.U)
            m.io.refill.nativePwc.expect((level <= 3).B)
            m.clock.step()
            val next = if (level == 0) BigInt(0xa0000) else base + 1
            m.io.mem.resp.valid.poke(true.B)
            m.io.mem.resp.bits.poke(((next << 10) | (if (level == 0) 0xcf else 1)).U)
            m.clock.step()
            m.io.mem.resp.valid.poke(false.B)
            base = next
          }
          m.io.resp.valid.expect(true.B)
          m.io.resp.bits.resp.entry(0).pf.expect(false.B)
          m.io.resp.bits.resp.entry(0).af.expect(false.B)
          m.clock.step()
        }
      }
    }
  }

  for (threeRegions <- Seq(false, true)) {
    it should s"preserve outstanding read accounting across fences in ${if (threeRegions) "ECPT" else "radix"} configurations" in {
      val baseConfig = if (threeRegions) new Revimap64EcptFpgaConfig else new Radix57FpgaConfig
      test(new PTW57()(config(baseConfig))).withAnnotations(annotations) { m =>
        zeroInputs(m.io)
        m.io.csr.satp.mode.poke((if (threeRegions) 13 else 10).U)
        m.io.csr.satp.ppn.poke(0x80000.U)
        m.io.mem.req.ready.poke(true.B)
        for (coincident <- Seq(true, false)) {
          m.io.req.valid.poke(true.B)
          m.io.req.ready.expect(true.B)
          m.clock.step()
          m.io.req.valid.poke(false.B)
          m.io.mem.req.valid.expect(true.B)
          m.clock.step()
          m.io.sfence.valid.poke(true.B)
          m.io.mem.resp.valid.poke(coincident.B)
          m.io.mem.resp.bits.poke(((BigInt(0x90000) << 10) | 1).U)
          m.clock.step()
          m.io.sfence.valid.poke(false.B)
          m.io.mem.resp.valid.poke(false.B)
          if (!coincident) {
            m.io.req.ready.expect(false.B)
            // A second fence must not release the old memory request ID.
            m.io.sfence.valid.poke(true.B)
            m.clock.step()
            m.io.sfence.valid.poke(false.B)
            m.io.req.ready.expect(false.B)
            m.io.mem.resp.valid.poke(true.B)
            m.clock.step()
            m.io.mem.resp.valid.poke(false.B)
          }
          m.io.req.ready.expect(true.B)
          m.io.resp.valid.expect(false.B)
          m.io.mem.req.valid.expect(false.B)
        }
      }
    }
  }

  for (pageBits <- Seq(21, 16); threeRegions <- Seq(false, true)) {
    it should s"route ${if (threeRegions) "three" else "two"} regions with pageBits=$pageBits through PTW57 across signed address boundaries" in {
      val baseConfig = if (pageBits == 16) {
        if (threeRegions) new Revimap64Ecpt64kFpgaConfig else new Revimap55_64kFpgaConfig
      } else if (threeRegions) new Revimap64EcptFpgaConfig else new Revimap57FpgaConfig
      val middleSign = if (pageBits == 16) 54 else 56
      test(new PTW57()(config(baseConfig))).withAnnotations(annotations) { m =>
        zeroInputs(m.io)
        m.io.csr.satp.mode.poke((if (threeRegions) 13 else 12).U)
        m.io.mem.req.ready.poke(true.B)
        // Explicit expected routes: the oracle does not call the hardware canonical helper.
        val twoRegionCases = Seq(
          (BigInt(0), "radix"),
          (BigInt(1) << 47, "custom"),
          (-(BigInt(1) << 47), "radix"),
          (-(BigInt(1) << 47) - 4096, "custom"),
          ((BigInt(1) << 47) - 4096, "radix"),
          ((BigInt(1) << middleSign) - 4096, "custom"),
          (BigInt(-4096), "radix"),
          (-(BigInt(1) << middleSign), "custom"))
        val ecptAddresses = Seq(BigInt(1) << middleSign, -(BigInt(1) << middleSign) - 4096,
          BigInt(1) << 62, BigInt(1) << 63)
        val cases = if (threeRegions) twoRegionCases.grouped(2).zip(ecptAddresses).flatMap {
          case (pair, address) => pair :+ (address, "ecpt")
        }.toSeq else twoRegionCases

        for (((signedAddress, route), serial) <- cases.zipWithIndex) {
          withClue(s"mode=${if (threeRegions) 13 else 12}, address=$signedAddress, route=$route: ") {
            val address = signedAddress & mask64
            val fullVpn = address >> 12
            val inputVpn = fullVpn & ((BigInt(1) << m.io.req.bits.req_info.vpn.getWidth) - 1)
            val radixRoot = BigInt(0x80000) + serial * 0x100
            val customRoot = BigInt(0x180000) + serial * 0x100
            val leafPpn = BigInt(0xa0000) + serial * 0x200
            m.io.csr.satp.ppn.poke(radixRoot.U)
            m.io.csr.revimapRoot57.get.poke(customRoot.U)
            // Distinct roots/ASIDs keep custom walks cold without inserting fences between regions.
            m.io.csr.satp.asid.poke((serial + 1).U)
            m.io.csr.ecpt.foreach(_.zipWithIndex.foreach { case (d, way) =>
              d.active.poke(true.B)
              d.resizing.poke(false.B)
              d.oldPpn.poke((0x280000 + way * 0x100).U)
              d.oldMask.poke(511.U)
              d.oldSeed.poke((way + 1).U)
            })
            m.io.req.bits.req_info.vpn.poke(inputVpn.U)
            m.io.req.bits.req_info.source.poke((serial % 4).U)
            m.io.req.ready.expect(true.B)
            m.io.req.valid.poke(true.B)
            m.clock.step()
            m.io.req.valid.poke(false.B)
            m.io.req.ready.expect(false.B)

            // Hold the first selected memory request under backpressure.
            m.io.mem.req.ready.poke(false.B)
            m.io.mem.req.valid.expect(true.B)
            val firstAddress = m.io.mem.req.bits.addr.peek().litValue
            val firstId = m.io.mem.req.bits.id.peek().litValue
            m.clock.step(2)
            m.io.mem.req.valid.expect(true.B)
            m.io.mem.req.bits.addr.expect(firstAddress.U)
            m.io.mem.req.bits.id.expect(firstId.U)
            m.io.mem.req.ready.poke(true.B)

            val twoMb = (route == "custom" && pageBits == 21) || (route == "ecpt" && (serial / 3) % 2 == 1)
            if (route == "ecpt") {
              for (way <- 0 until 4) {
                val tag = fullVpn >> (if (way < 2) 3 else 12)
                val expected = (BigInt(0x280000 + way * 0x100) << 12) +
                  (crc(tag, BigInt(way + 1)) & 511) * 64
                m.io.mem.req.valid.expect(true.B)
                m.io.mem.req.bits.addr.expect(expected.U)
                m.io.mem.req.bits.id.expect((7 + way).U)
                m.io.pmp.req.bits.size.expect(6.U)
                m.io.resp.valid.expect(false.B)
                m.clock.step()
              }
              m.io.mem.req.valid.expect(false.B)
              val winner = if (twoMb) 3 else 1
              val tag = fullVpn >> (if (twoMb) 12 else 3)
              val slot = ((fullVpn >> (if (twoMb) 9 else 0)) & 7).toInt
              val packed = BigInt(1) | (leafPpn << 1) | (BigInt(0xcf) << 37)
              val bucket = tag | (BigInt(1) << 49) | (packed << (64 + 56 * slot))
              for (way <- Seq(3, 1, 0, 2)) {
                m.io.resp.valid.expect(false.B)
                m.io.mem.resp.valid.poke(true.B)
                m.io.mem.respId.poke((7 + way).U)
                m.io.mem.block.poke((if (way == winner) bucket else BigInt(0)).U)
                m.clock.step()
              }
              m.io.mem.resp.valid.poke(false.B)
            } else {
              val indices = if (route == "custom" && pageBits == 16) Seq(42, 29, 16).map(s => (address >> s) & 8191)
                else if (route == "custom") Seq((address >> 39) & 0x3ffff, (address >> 21) & 0x3ffff)
                else (3 to 0 by -1).map(l => (fullVpn >> (9 * l)) & 511)
              val root = if (route == "custom") customRoot else radixRoot
              for ((index, step) <- indices.zipWithIndex) {
                m.io.mem.req.valid.expect(true.B)
                m.io.mem.req.bits.addr.expect((((root + step * 0x100) << 12) + index * 8).U)
                m.io.mem.req.bits.id.expect(7.U)
                m.io.pmp.req.bits.size.expect(3.U)
                m.clock.step()
                m.io.mem.req.valid.expect(false.B)
                m.io.resp.valid.expect(false.B)
                m.clock.step(2)
                val last = step == indices.size - 1
                val ppn = if (last) leafPpn else root + (step + 1) * 0x100
                m.io.mem.resp.bits.poke(((ppn << 10) | (if (last) BigInt(0xcf) else BigInt(1))).U)
                m.io.mem.resp.valid.poke(true.B)
                m.clock.step()
                m.io.mem.resp.valid.poke(false.B)
              }
            }
            var cycles = 0
            while (!m.io.resp.valid.peek().litToBoolean && cycles < 10) {
              m.io.mem.req.valid.expect(false.B)
              m.clock.step()
              cycles += 1
            }
            m.io.resp.valid.expect(true.B)
            m.io.resp.bits.source.expect((serial % 4).U)
            val entry = m.io.resp.bits.resp.entry(0)
            entry.tag.expect((inputVpn >> 3).U)
            entry.asid.expect((serial + 1).U)
            entry.level.get.expect((if (twoMb) 1 else 0).U)
            entry.ppn.expect(((leafPpn >> 3) | (if (route == "custom" && pageBits == 16) BigInt(1) else BigInt(0))).U)
            entry.n.get.expect((if (route == "custom" && pageBits == 16) 1 else 0).U)
            entry.ppn_low.expect((leafPpn & 7).U)
            entry.pf.expect(false.B)
            entry.af.expect(false.B)
            m.clock.step(2)
            m.io.resp.valid.expect(true.B)
            m.io.mem.req.valid.expect(false.B)
            m.io.resp.ready.poke(true.B)
            m.clock.step()
            m.io.resp.ready.poke(false.B)
            m.io.req.ready.expect(true.B)
          }
        }
      }
    }
  }

  for (experiment <- Seq("radix57", "radix64", "revimap57", "revimap64")) {
    it should s"perform an actual $experiment walk with correct PTE addresses" in {
      val baseConfig = experiment match {
        case "radix57" => new Radix57FpgaConfig
        case "radix64" => new Radix64FpgaConfig
        case "revimap57" => new Revimap57FpgaConfig
        case _ => new Revimap64EcptFpgaConfig
      }
      test(new PTW57()(config(baseConfig))).withAnnotations(annotations) { m =>
        zeroInputs(m.io)
        m.io.resp.ready.poke(true.B)
        m.io.mem.req.ready.poke(true.B)
        val custom = experiment.startsWith("revimap")
        val mode = if (custom) 12 else if (experiment == "radix64") 11 else 10
        val va = if (custom) (BigInt(1) << 48) + 0x12345678 else if (mode == 11) (BigInt(1) << 62) + 0x12345678 else (BigInt(1) << 48) + 0x12345678
        val vpn = va >> 12
        m.io.csr.satp.mode.poke(mode.U)
        m.io.csr.satp.ppn.poke(0x80000.U)
        m.io.csr.revimapRoot57.foreach(_.poke(0x80000.U))
        m.io.req.bits.req_info.vpn.poke(vpn.U)
        m.io.req.bits.req_info.source.poke(1.U)
        m.io.req.valid.poke(true.B)
        m.io.req.ready.expect(true.B)
        m.clock.step()
        m.io.req.valid.poke(false.B)
        val indices = if (custom) Seq((va >> 39) & 0x3ffff, (va >> 21) & 0x3ffff) else
          (if (mode == 11) 5 to 0 by -1 else 4 to 0 by -1).map(l => (vpn >> (9 * l)) & 511)
        for ((index, step) <- indices.zipWithIndex) {
          val rootPpn = BigInt(0x80000) + step * 0x100
          val expectedAddress = (rootPpn << 12) + index * 8
          m.io.mem.req.valid.expect(true.B)
          m.io.mem.req.bits.addr.expect(expectedAddress.U)
          m.io.mem.req.bits.id.expect(7.U)
          m.clock.step()
          m.io.mem.req.valid.expect(false.B)
          m.clock.step(2)
          val leaf = step == indices.size - 1
          val ppn = if (leaf) BigInt(0xa0000) else rootPpn + 0x100
          m.io.mem.resp.bits.poke(((ppn << 10) | (if (leaf) BigInt(0xcf) else BigInt(1))).U)
          m.io.mem.resp.valid.poke(true.B)
          m.clock.step()
          m.io.mem.resp.valid.poke(false.B)
        }
        m.io.resp.valid.expect(true.B)
        m.io.resp.bits.resp.entry(0).pf.expect(false.B)
        m.io.resp.bits.resp.entry(0).af.expect(false.B)
        m.io.resp.bits.resp.entry(0).level.get.expect((if (custom) 1 else 0).U)
        m.io.resp.bits.source.expect(1.U)
        m.clock.step()
        m.io.req.ready.expect(true.B)
      }
    }
  }
}
