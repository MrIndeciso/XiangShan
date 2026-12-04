package xiangshan.cache.mmu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EcptWalkerTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def initialize(m: EcptWalker): Unit = {
    m.io.req.valid.poke(false.B)
    m.io.flush.poke(false.B)
    m.io.mem.req.ready.poke(true.B)
    m.io.mem.mask.poke(0.U)
    m.io.mem.denied.poke(false.B)
    m.io.mem.resp.valid.poke(false.B)
    m.io.mem.resp.bits.id.poke(0.U)
    m.io.mem.resp.bits.data.poke(0.U)
    m.io.mem.resp.bits.error.poke(false.B)
    m.io.resp.ready.poke(false.B)
    for (i <- 0 until 4) {
      val d = m.io.req.bits.ways(i)
      d.oldPpn.poke((0x80000 + 0x10 * i).U)
      d.newPpn.poke((0x90000 + 0x10 * i).U)
      d.oldMask.poke(511.U)
      d.newMask.poke(1023.U)
      d.oldSeed.poke((i + 1).U)
      d.newSeed.poke((100 + i).U)
      d.pointer.poke(256.U)
      d.active.poke(true.B)
      d.resizing.poke(true.B)
    }
  }
  private def launch(m: EcptWalker, vpn: BigInt): Unit = {
    m.io.req.bits.vpn.poke(vpn.U)
    m.io.req.valid.poke(true.B)
    m.io.req.ready.expect(true.B)
    m.clock.step()
    m.io.req.valid.poke(false.B)
  }
  private def issueAll(m: EcptWalker): Unit = {
    m.io.mem.req.ready.poke(false.B)
    val first = m.io.mem.req.bits.address.peek().litValue
    m.clock.step(3)
    m.io.mem.req.bits.address.expect(first.U)
    m.io.mem.req.ready.poke(true.B)
    for (i <- 0 until 4) {
      m.io.mem.req.valid.expect(true.B)
      m.io.mem.req.bits.id.expect(i.U)
      m.clock.step()
    }
    m.io.mem.req.valid.expect(false.B)
    m.io.resp.valid.expect(false.B)
  }
  private def bucket(vpn: BigInt, twoMb: Boolean, ppn: BigInt): BigInt = {
    val tag = vpn >> (if (twoMb) 12 else 3)
    val offset = ((vpn >> (if (twoMb) 9 else 0)) & 7).toInt
    val slot = BigInt(1) | (ppn << 1) | (BigInt(0xcf) << 37)
    tag | (BigInt(1) << 49) | (slot << (64 + 56 * offset))
  }

  behavior of "ECPT walker"
  for (twoMb <- Seq(false, true)) {
    it should s"resolve all four out-of-order probes and return a ${if (twoMb) "2MiB" else "4KiB"} leaf" in {
      test(new EcptWalker).withAnnotations(Seq(VerilatorBackendAnnotation)) { m =>
        initialize(m)
        val vpn = (BigInt(1) << 51) + 0x12345
        val ppn = BigInt(0xa0000)
        launch(m, vpn)
        issueAll(m)
        val winner = if (twoMb) 3 else 1
        for (id <- Seq(3, 1, 0, 2)) {
          m.io.mem.resp.valid.poke(true.B)
          m.io.mem.resp.bits.id.poke(id.U)
          m.io.mem.resp.bits.data.poke((if (id == winner) bucket(vpn, twoMb, ppn) else BigInt(0)).U)
          m.io.resp.valid.expect(false.B)
          m.clock.step()
        }
        m.io.mem.resp.valid.poke(false.B)
        m.clock.step()
        m.io.resp.valid.expect(true.B)
        m.io.resp.bits.pf.expect(false.B)
        m.io.resp.bits.af.expect(false.B)
        m.io.resp.bits.level.expect((if (twoMb) 1 else 0).U)
        m.io.resp.bits.pte.expect(((ppn << 10) | 0xcf).U)
        m.clock.step(3)
        m.io.resp.valid.expect(true.B)
        m.io.resp.ready.poke(true.B)
        m.clock.step()
        m.io.req.ready.expect(true.B)
      }
    }
  }

  it should "drain every outstanding read after a fence before reusing IDs" in {
    test(new EcptWalker).withAnnotations(Seq(VerilatorBackendAnnotation)) { m =>
      initialize(m)
      val vpn = (BigInt(1) << 50) + 123
      launch(m, vpn)
      issueAll(m)
      m.io.flush.poke(true.B)
      m.clock.step()
      m.io.flush.poke(false.B)
      for (id <- Seq(2, 0, 3, 1)) {
        m.io.req.ready.expect(false.B)
        m.io.resp.valid.expect(false.B)
        m.io.mem.req.valid.expect(false.B)
        m.io.mem.resp.valid.poke(true.B)
        m.io.mem.resp.bits.id.poke(id.U)
        m.io.mem.resp.bits.data.poke(bucket(vpn, false, 0xa0000).U)
        m.clock.step()
      }
      m.io.mem.resp.valid.poke(false.B)
      m.io.req.ready.expect(true.B)
      m.io.resp.valid.expect(false.B)
      launch(m, vpn + 1)
      m.io.mem.req.valid.expect(true.B)
      m.io.mem.req.bits.id.expect(0.U)
    }
  }

  it should "fault on duplicate matches and block PMP-denied reads" in {
    test(new EcptWalker).withAnnotations(Seq(VerilatorBackendAnnotation)) { m =>
      initialize(m)
      val vpn = (BigInt(1) << 49) + 321
      launch(m, vpn)
      issueAll(m)
      for (id <- 0 until 4) {
        m.io.mem.resp.valid.poke(true.B)
        m.io.mem.resp.bits.id.poke(id.U)
        m.io.mem.resp.bits.data.poke((if (id < 2) bucket(vpn, false, 0xa0000) else BigInt(0)).U)
        m.clock.step()
      }
      m.io.mem.resp.valid.poke(false.B)
      m.clock.step()
      m.io.resp.valid.expect(true.B)
      m.io.resp.bits.pf.expect(true.B)
      m.io.resp.ready.poke(true.B)
      m.clock.step()
      launch(m, vpn)
      m.io.mem.denied.poke(true.B)
      for (_ <- 0 until 4) {
        m.io.mem.req.valid.expect(false.B)
        m.clock.step()
      }
      m.clock.step()
      m.io.resp.valid.expect(true.B)
      m.io.resp.bits.af.expect(true.B)
    }
  }
}
