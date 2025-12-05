package cpu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class ProgramSpec extends AnyFlatSpec with ChiselScalatestTester {

  // ---------- Encoders (Long για να μη γίνονται αρνητικά) ----------
  private def R(rd:Int, rs1:Int, rs2:Int, f3:Int, f7:Int, opc:Int=0x33): Long =
    ((f7.toLong << 25) | (rs2.toLong << 20) | (rs1.toLong << 15) |
     (f3.toLong << 12) | (rd.toLong << 7) | (opc.toLong & 0x7F)).toLong

  private def I(rd:Int, rs1:Int, imm:Int, f3:Int=0, opc:Int=0x13): Long =
    ((((imm & 0xFFF).toLong) << 20) | (rs1.toLong << 15) | (f3.toLong << 12) |
      (rd.toLong << 7) | (opc.toLong & 0x7F)).toLong

  // LW/SW: στο μοντέλο μας το imm είναι σε words
  private def L(rd:Int, rs1:Int, immWords:Int, f3:Int=2, opc:Int=0x03): Long =
    I(rd, rs1, immWords, f3, opc)

  private def S(rs2:Int, rs1:Int, immWords:Int, f3:Int=2, opc:Int=0x23): Long = {
    val imm = immWords & 0xFFF
    val hi  = (imm >> 5) & 0x7F
    val lo  = imm & 0x1F
    ((hi.toLong << 25) | (rs2.toLong << 20) | (rs1.toLong << 15) |
     (f3.toLong << 12) | (lo.toLong << 7) | (opc.toLong & 0x7F)).toLong
  }

  private def B(rs1:Int, rs2:Int, offBytes:Int, f3:Int=0, opc:Int=0x63): Long = {
    val imm   = offBytes & 0x1FFF
    val b12   = (imm >> 12) & 1
    val b10_5 = (imm >> 5) & 0x3F
    val b4_1  = (imm >> 1) & 0xF
    val b11   = (imm >> 11) & 1
    ((b12.toLong << 31) | (b10_5.toLong << 25) | (rs2.toLong << 20) |
     (rs1.toLong << 15) | (f3.toLong << 12) | (b4_1.toLong << 8) |
     (b11.toLong << 7) | (opc.toLong & 0x7F)).toLong
  }

  private def J(rd:Int, offBytes:Int, opc:Int=0x6F): Long = {
    val imm   = offBytes & 0x1FFFFF
    val b20   = (imm >> 20) & 1
    val b10_1 = (imm >> 1) & 0x3FF
    val b11   = (imm >> 11) & 1
    val b19_12= (imm >> 12) & 0xFF
    ((b20.toLong << 31) | (b19_12.toLong << 12) | (b11.toLong << 20) |
     (b10_1.toLong << 21) | (rd.toLong << 7) | (opc.toLong & 0x7F)).toLong
  }

  it should "sum an array and store result to mem[0]" in {
    val data = Seq(0,0,0,0, 1,2,3,4,5).map(_.U(32.W))

    val progLongs: Seq[Long] = Seq(
      I(1, 0, 4),            // addi x1,x0,4
      I(2, 0, 9),            // addi x2,x0,9
      I(3, 0, 0),            // addi x3,x0,0
      L(4, 1, 0),            // loop: lw x4,0(x1)
      R(3, 3, 4, 0, 0x00),   //       add x3,x3,x4
      I(1, 1, 1),            //       addi x1,x1,1
      B(1, 2, 8),            //       beq x1,x2,+8
      J(0, -16),             //       jal x0, -12 bytes (πίσω στη lw)
      S(3, 0, 0)             // done: sw x3,0(x0)
    )

    // Mask σε 32-bit και κάν’ το UInt
    val prog = progLongs.map(x => (x & 0xFFFFFFFFL).U(32.W))

    test(new Core(prog, data)) { dut =>
      for(_ <- 0 until 80) { dut.clock.step() }

      dut.io.dbgMemAddr.poke(0.U); dut.clock.step()
      val res = dut.io.dbgMemOut.peek().litValue
      assert(res == 15, s"expected 15, got $res")
    }
  }
}
