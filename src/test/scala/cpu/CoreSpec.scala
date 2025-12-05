package cpu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class CoreSpec extends AnyFlatSpec with ChiselScalatestTester {

  // Encoders
  private def R(rd:Int, rs1:Int, rs2:Int, f3:Int, f7:Int, opc:Int=0x33) =
    (f7<<25) | (rs2<<20) | (rs1<<15) | (f3<<12) | (rd<<7) | (opc & 0x7F)
  private def I(rd:Int, rs1:Int, imm:Int, f3:Int, opc:Int=0x13) =
    ((imm & 0xFFF)<<20) | (rs1<<15) | (f3<<12) | (rd<<7) | (opc & 0x7F)
  private def L(rd:Int, rs1:Int, imm:Int, f3:Int=2, opc:Int=0x03) =
    I(rd, rs1, imm, f3, opc)
  private def S(rs2:Int, rs1:Int, imm:Int, f3:Int=2, opc:Int=0x23) = {
    val hi=(imm>>5)&0x7F; val lo=imm&0x1F
    (hi<<25) | (rs2<<20) | (rs1<<15) | (f3<<12) | (lo<<7) | (opc & 0x7F)
  }
  private def B(rs1:Int, rs2:Int, off:Int, f3:Int=0, opc:Int=0x63) = {
    val imm = off & 0x1FFF
    val b12=(imm>>12)&1; val b10_5=(imm>>5)&0x3F; val b4_1=(imm>>1)&0xF; val b11=(imm>>11)&1
    (b12<<31)|(b10_5<<25)|(rs2<<20)|(rs1<<15)|(f3<<12)|(b4_1<<8)|(b11<<7)|(opc&0x7F)
  }
  private def U(rd:Int, imm:Int, opc:Int=0x37) =
    (imm & 0xFFFFF000) | (rd<<7) | (opc & 0x7F)

  behavior of "Core single-cycle"

  it should "run a tiny program (addi/add/store/load/branch)" in {
    // Πρόγραμμα:
    // 0: addi x1,x0,5
    // 4: addi x2,x0,7
    // 8: add  x3,x1,x2         ; x3 = 12
    // C: sw   x3,0(x0)         ; mem[0]=12
    //10: lw   x4,0(x0)         ; x4 = 12
    //14: beq  x4,x3,+8         ; skip next if equal -> jump to 0x1C
    //18: addi x5,x0,1          ; (θα παραλειφθεί)
    //1C: add  x6,x4,x3         ; x6 = 24
    val progInts = Seq(
      I(1,0,5, 0),                 // addi
      I(2,0,7, 0),                 // addi
      R(3,1,2, 0,0x00),            // add
      S(3,0,0),                    // sw
      L(4,0,0),                    // lw
      B(4,3,8),                    // beq +8
      I(5,0,1, 0),                 // addi (skipped)
      R(6,4,3, 0,0x00)             // add
    ).map(_.U(32.W))

    test(new Core(progInts)) { dut =>
      // Τρέχουμε ~20 κύκλους (αρκετοί για να τελειώσει)
      for(_ <- 0 until 20) { dut.clock.step() }

      // Διαβάζουμε debug: θέλουμε x5=0 (skip), x6=24, mem[0]=12
      // (Χρησιμοποιούμε το hack: κάνουμε rs1=dbgRegIdx μέσω του rd1, οπότε ένα poke->step->expect)
      def readReg(idx:Int): BigInt = {
  dut.io.dbgRead.poke(true.B)
  dut.io.dbgRegIdx.poke(idx.U)
  dut.clock.step()
  val v = dut.io.dbgRegOut.peek().litValue
  dut.io.dbgRead.poke(false.B)
  v
}


      val x5 = readReg(5)
      val x6 = readReg(6)
      dut.io.dbgMemAddr.poke(0.U)
      dut.clock.step()
      val m0 = dut.io.dbgMemOut.peek().litValue

      assert(x5 == 0, s"x5 expected 0, got $x5")
      assert(x6 == 24, s"x6 expected 24, got $x6")
      assert(m0 == 12, s"mem[0] expected 12, got $m0")
    }
  }
}
