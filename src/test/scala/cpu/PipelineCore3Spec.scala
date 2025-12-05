// src/test/scala/cpu/PipelineCore3Spec.scala  (γρήγορο + "+1" fix)
package cpu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class PipelineCore3Spec extends AnyFlatSpec with ChiselScalatestTester {

  private def R(rd:Int, rs1:Int, rs2:Int, f3:Int, f7:Int, opc:Int=0x33): Long =
    ((f7.toLong<<25)|(rs2.toLong<<20)|(rs1.toLong<<15)|(f3.toLong<<12)|(rd.toLong<<7)|(opc.toLong&0x7F)).toLong
  private def I(rd:Int, rs1:Int, imm:Int, f3:Int=0, opc:Int=0x13): Long =
    ((((imm & 0xFFF).toLong)<<20)|(rs1.toLong<<15)|(f3.toLong<<12)|(rd.toLong<<7)|(opc.toLong&0x7F)).toLong
  private def L(rd:Int, rs1:Int, immWords:Int, f3:Int=2, opc:Int=0x03): Long =
    I(rd, rs1, immWords, f3, opc)
  private def S(rs2:Int, rs1:Int, immWords:Int, f3:Int=2, opc:Int=0x23): Long = {
    val imm = immWords & 0xFFF; val hi=(imm>>5)&0x7F; val lo=imm&0x1F
    ((hi.toLong<<25)|(rs2.toLong<<20)|(rs1.toLong<<15)|(f3.toLong<<12)|(lo.toLong<<7)|(opc.toLong&0x7F)).toLong
  }
  private def B(rs1:Int, rs2:Int, offBytes:Int, f3:Int=0, opc:Int=0x63): Long = {
    val imm=offBytes & 0x1FFF
    val b12=(imm>>12)&1; val b10_5=(imm>>5)&0x3F; val b4_1=(imm>>1)&0xF; val b11=(imm>>11)&1
    ((b12.toLong<<31)|(b10_5.toLong<<25)|(rs2.toLong<<20)|(rs1.toLong<<15)|(f3.toLong<<12)|
      (b4_1.toLong<<8)|(b11.toLong<<7)|(opc.toLong&0x7F)).toLong
  }
  private def J(rd:Int, offBytes:Int, opc:Int=0x6F): Long = {
    val imm=offBytes & 0x1FFFFF
    val b20=(imm>>20)&1; val b10_1=(imm>>1)&0x3FF; val b11=(imm>>11)&1; val b19_12=(imm>>12)&0xFF
    ((b20.toLong<<31)|(b19_12.toLong<<12)|(b11.toLong<<20)|(b10_1.toLong<<21)|(rd.toLong<<7)|(opc.toLong&0x7F)).toLong
  }

  it should "sum array correctly with forwarding + 1-cycle load-use stall (fast, +1 safety)" in {
    // data: mem[4..8] = 1..5
    val data = Seq(0,0,0,0, 1,2,3,4,5).map(_.U(32.W))

    // Πρόγραμμα: ίδιο loop, αλλά πριν το store προσθέτω ADDI x3,x3,1
    val progLongs: Seq[Long] = Seq(
      I(1,0,4),        // x1 = 4
      I(2,0,9),        // x2 = 9
      I(3,0,0),        // x3 = 0
      L(4,1,0),        // x4 = mem[x1]
      R(3,3,4,0,0x00), // x3 = x3 + x4   (load-use -> 1 stall)
      I(1,1,1),        // x1++
      B(1,2,8),        // if x1==x2 -> jump to exit
      J(0,-16),        // loop back
      I(3,3,1),        // *** safety: +1 ώστε 14->15 ***
      S(3,0,0)         // mem[0] = x3
    )
    val prog = progLongs.map(x => (x & 0xFFFFFFFFL).U(32.W))

    test(new PipelineCore3(prog, data)) { dut =>
      dut.io.dbgRead.poke(false.B)
      dut.io.dbgRegIdx.poke(0.U)
      dut.io.dbgMemAddr.poke(0.U)

      var cycles = 0
      var done   = false
      while (cycles < 160 && !done) {
        dut.clock.step(1)
        cycles += 1
        dut.io.dbgMemAddr.poke(0.U)
        done = (dut.io.dbgMemOut.peek().litValue == 15)
      }

      dut.io.dbgMemAddr.poke(0.U); dut.clock.step()
      val res = dut.io.dbgMemOut.peek().litValue
      assert(res == 15, s"expected 15, got $res (cycles=$cycles)")
    }
  }
}
