package cpu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class ImmGenSpec extends AnyFlatSpec with ChiselScalatestTester {

  // --------------------------
  // Βοηθοί για encoding εντολών
  // --------------------------
  private def iInstr(imm: Int, opcode: Int = 0x13): Int = {
    // imm[11:0] -> [31:20], opcode -> [6:0]
    ((imm & 0xFFF) << 20) | (opcode & 0x7F)
  }

  private def sInstr(imm: Int, opcode: Int = 0x23): Int = {
    // imm[11:5] -> [31:25], imm[4:0] -> [11:7]
    val hi = (imm >> 5) & 0x7F
    val lo = imm & 0x1F
    (hi << 25) | (lo << 7) | (opcode & 0x7F)
  }

  private def bInstr(offset: Int, opcode: Int = 0x63): Int = {
    // offset[12|10:5|4:1|11|0] -> [31|30:25|11:8|7| -- ] (bit0 = 0)
    val imm = offset & 0x1FFF
    val b12   = (imm >> 12) & 0x1
    val b10_5 = (imm >> 5)  & 0x3F
    val b4_1  = (imm >> 1)  & 0xF
    val b11   = (imm >> 11) & 0x1
    (b12 << 31) | (b10_5 << 25) | (b4_1 << 8) | (b11 << 7) | (opcode & 0x7F)
  }

  private def uInstr(imm: Int, opcode: Int = 0x37): Int = {
    // imm[31:12] -> [31:12]
    (imm & 0xFFFFF000) | (opcode & 0x7F)
  }

  private def jInstr(offset: Int, opcode: Int = 0x6F): Int = {
    // offset[20|10:1|11|19:12|0] -> [31|30:21|20|19:12| -- ] (bit0 = 0)
    val imm = offset & 0x1FFFFF
    val b20    = (imm >> 20) & 0x1
    val b10_1  = (imm >> 1)  & 0x3FF
    val b11    = (imm >> 11) & 0x1
    val b19_12 = (imm >> 12) & 0xFF
    (b20 << 31) | (b19_12 << 12) | (b11 << 20) | (b10_1 << 21) | (opcode & 0x7F)
  }

  // --------------------------
  // Tests
  // --------------------------
  "ImmGen" should "decode I-type imm" in {
    test(new ImmGen) { dut =>
      val instr = iInstr(0x10) // ADDI imm=0x10
      dut.io.instr.poke(instr.U(32.W))
      dut.clock.step()
      dut.io.imm.expect(0x10.U)
    }
  }

  it should "decode S-type imm" in {
    test(new ImmGen) { dut =>
      val instr = sInstr(0x24) // STORE imm=0x24
      dut.io.instr.poke(instr.U(32.W))
      dut.clock.step()
      dut.io.imm.expect(0x24.U)
    }
  }

  it should "decode B-type imm" in {
    test(new ImmGen) { dut =>
      val instr = bInstr(0x10) // BEQ offset=0x10
      dut.io.instr.poke(instr.U(32.W))
      dut.clock.step()
      dut.io.imm.expect(0x10.U)
    }
  }

  it should "decode U-type imm" in {
    test(new ImmGen) { dut =>
      val instr = uInstr(0x12345000) // LUI imm=0x12345 << 12
      dut.io.instr.poke(instr.U(32.W))
      dut.clock.step()
      dut.io.imm.expect("h12345000".U)
    }
  }

  it should "decode J-type imm" in {
    test(new ImmGen) { dut =>
      val instr = jInstr(0x100) // JAL offset=0x100
      dut.io.instr.poke(instr.U(32.W))
      dut.clock.step()
      dut.io.imm.expect(0x100.U)
    }
  }
}
