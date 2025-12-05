package cpu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class ControlSpec extends AnyFlatSpec with ChiselScalatestTester {

  // Helpers για encoding (όπως στο ImmGenSpec, αλλά πιο απλά)
  private def r(opc: Int, f3: Int, f7: Int): Int =
    (f7 << 25) | (f3 << 12) | (opc & 0x7F)            // rd/rs πεδία δε μας νοιάζουν εδώ
  private def i(opc: Int, f3: Int, imm: Int): Int =
    ((imm & 0xFFF) << 20) | (f3 << 12) | (opc & 0x7F)
  private def s(opc: Int, f3: Int, imm: Int): Int = {
    val hi = (imm >> 5) & 0x7F; val lo = imm & 0x1F
    (hi << 25) | (f3 << 12) | (lo << 7) | (opc & 0x7F)
  }
  private def b(opc: Int, f3: Int, off: Int): Int = {
    val b12=(off>>12)&1; val b10_5=(off>>5)&0x3F; val b4_1=(off>>1)&0xF; val b11=(off>>11)&1
    (b12<<31)|(b10_5<<25)|(f3<<12)|(b4_1<<8)|(b11<<7)|(opc&0x7F)
  }

  "Control" should "decode R-type ADD/SUB/AND/SRA" in {
    test(new Control) { dut =>
      // ADD: opcode=0x33, f3=000, f7=0
      dut.io.instr.poke(r(0x33, 0x0, 0x00).U); dut.clock.step()
      dut.io.aluFn.expect(0.U); dut.io.regWrite.expect(true.B); dut.io.useImm.expect(false.B)

      // SUB: f7=0x20
      dut.io.instr.poke(r(0x33, 0x0, 0x20).U); dut.clock.step()
      dut.io.aluFn.expect(1.U)

      // AND: f3=111
      dut.io.instr.poke(r(0x33, 0x7, 0x00).U); dut.clock.step()
      dut.io.aluFn.expect(2.U)

      // SRA: f3=101, f7=0x20
      dut.io.instr.poke(r(0x33, 0x5, 0x20).U); dut.clock.step()
      dut.io.aluFn.expect(7.U)
    }
  }

  it should "decode I-type ADDI/ORI/SRAI" in {
    test(new Control) { dut =>
      // ADDI: opcode=0x13, f3=000
      dut.io.instr.poke(i(0x13, 0x0, 0x10).U); dut.clock.step()
      dut.io.useImm.expect(true.B); dut.io.regWrite.expect(true.B); dut.io.aluFn.expect(0.U)

      // ORI: f3=110
      dut.io.instr.poke(i(0x13, 0x6, 0x1).U); dut.clock.step()
      dut.io.aluFn.expect(3.U)

      // SRAI: f3=101, bit30=1 -> βάζουμε imm με bit 30 set
      val srai = (1 << 30) | i(0x13, 0x5, 0x1)
      dut.io.instr.poke(srai.U); dut.clock.step()
      dut.io.aluFn.expect(7.U)
    }
  }

  it should "mark LOAD/STORE/BRANCH/JUMPs" in {
    test(new Control) { dut =>
      // LW: opcode=0x03, f3 αδιάφορο εδώ
      dut.io.instr.poke(i(0x03, 0x2, 0x20).U); dut.clock.step()
      dut.io.memRead.expect(true.B); dut.io.regWrite.expect(true.B); dut.io.useImm.expect(true.B)

      // SW: opcode=0x23
      dut.io.instr.poke(s(0x23, 0x2, 0x24).U); dut.clock.step()
      dut.io.memWrite.expect(true.B); dut.io.regWrite.expect(false.B)

      // BEQ: opcode=0x63, f3=000
      dut.io.instr.poke(b(0x63, 0x0, 0x10).U); dut.clock.step()
      dut.io.branch.expect(true.B)

      // JAL: opcode=0x6F
      dut.io.instr.poke(0x6F.U); dut.clock.step()
      dut.io.jump.expect(true.B); dut.io.regWrite.expect(true.B)

      // JALR: opcode=0x67
      dut.io.instr.poke(0x67.U); dut.clock.step()
      dut.io.jump.expect(true.B); dut.io.useImm.expect(true.B)
    }
  }
}
