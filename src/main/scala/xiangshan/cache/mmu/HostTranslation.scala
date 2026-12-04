package xiangshan.cache.mmu

import chisel3._
import chisel3.util._

/** Hardware and software contract for the research host translation modes. */
object HostTranslation {
  val Radix64 = 11
  val Revimap57 = 12
  val Revimap64 = 13
  val Root57Csr = 0x5e0
  val EcptCsrBase = 0x5e1
  val EcptPolynomial = BigInt("04c11db7", 16)

  def canonical(vpn: UInt, bits: Int): Bool = {
    val sign = bits - 13
    if (vpn.getWidth <= sign + 1) true.B
    else vpn(vpn.getWidth - 1, sign + 1) === Fill(vpn.getWidth - sign - 1, vpn(sign))
  }

  def isRevimap(mode: UInt): Bool = mode === Revimap57.U || mode === Revimap64.U

  def legacyRevimap(vpn: UInt, mode: UInt): Bool = isRevimap(mode) && canonical(vpn, 48)

  // MSB first, no reflected input/output and no final xor; seed is the initial remainder.
  def hash(tag: UInt, seed: UInt): UInt = {
    var crc: UInt = seed
    for (bit <- (0 until tag.getWidth).reverse) {
      val feedback = crc(31) ^ tag(bit)
      crc = Cat(crc(30, 0), 0.U(1.W)) ^ Mux(feedback, EcptPolynomial.U(32.W), 0.U(32.W))
    }
    crc
  }

  def pageTagMatch(tag: UInt, vpn: UInt, level: UInt, sector: Int = 0, napot: Bool = false.B): Bool = {
    val fullTag = if (sector == 0) tag else Cat(tag, 0.U(sector.W))
    val count = Mux(level === 0.U, Mux(napot, 4.U, sector.U), level * 9.U)
    (fullTag >> count) === (vpn >> count)
  }

  def pagePpn(ppn: UInt, vpn: UInt, level: UInt, napot: Bool = false.B): UInt = {
    val count = Mux(level === 0.U, Mux(napot, 4.U, 0.U), level * 9.U)
    val mask = ((1.U((ppn.getWidth + 1).W) << count) - 1.U)(ppn.getWidth - 1, 0)
    (ppn & ~mask) | (vpn.pad(ppn.getWidth)(ppn.getWidth - 1, 0) & mask)
  }
}

/** Four descriptors: 4KiB ways 0/1, then 2MiB ways 0/1. */
class EcptWayDescriptor extends Bundle {
  val oldPpn = UInt(44.W)
  val newPpn = UInt(44.W)
  val oldMask = UInt(32.W)
  val newMask = UInt(32.W)
  val oldSeed = UInt(32.W)
  val newSeed = UInt(32.W)
  val pointer = UInt(33.W)
  val active = Bool()
  val resizing = Bool()
}

class EcptCandidate extends Module {
  val io = IO(new Bundle {
    val tag = Input(UInt(49.W))
    val descriptor = Input(new EcptWayDescriptor)
    val address = Output(UInt(64.W))
    val migrated = Output(Bool())
    val valid = Output(Bool())
  })
  val d = io.descriptor
  val oldIndex = HostTranslation.hash(io.tag, d.oldSeed) & d.oldMask
  val newIndex = HostTranslation.hash(io.tag, d.newSeed) & d.newMask
  val useNew = d.resizing && oldIndex < d.pointer
  val ppn = Mux(useNew, d.newPpn, d.oldPpn)
  val index = Mux(useNew, newIndex, oldIndex)
  io.address := (ppn << 12) + (index << 6)
  io.migrated := useNew
  def isMask(mask: UInt): Bool = mask >= 511.U && (mask & (mask + 1.U)) === 0.U
  io.valid := d.active && isMask(d.oldMask) &&
    (!d.resizing || (isMask(d.newMask) && d.pointer <= (d.oldMask.pad(33) + 1.U)))
}

/** Packed 64-byte bucket: tag[48:0] in header, eight 56-bit PTE slots.
  * slot = { reserved[8:0], PBMT[1:0], RISC-V flags[7:0], physical PPN[35:0], present }.
  */
class EcptBucketLookup extends Module {
  val io = IO(new Bundle {
    val bucket = Input(UInt(512.W))
    val tag = Input(UInt(49.W))
    val offset = Input(UInt(3.W))
    val ppn = Output(UInt(36.W))
    val flags = Output(UInt(8.W))
    val pbmt = Output(UInt(2.W))
    val hit = Output(Bool())
    val malformed = Output(Bool())
  })
  val header = io.bucket(63, 0)
  val slots = VecInit((0 until 8).map(i => io.bucket(64 + 56 * i + 55, 64 + 56 * i)))
  val slot = slots(io.offset)
  io.hit := header(49) && header(48, 0) === io.tag && slot(0)
  io.ppn := slot(36, 1)
  io.flags := slot(44, 37)
  io.pbmt := slot(46, 45)
  io.malformed := header(63, 50).orR || slot(55, 47).orR
}
