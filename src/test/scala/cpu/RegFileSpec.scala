package cpu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class RegFileSpec extends AnyFlatSpec with ChiselScalatestTester {

  "RegisterFile" should "write and read a register" in {
    test(new RegisterFile) { dut =>
      // γράφουμε 123 στο x5
      dut.io.rd.poke(5.U); dut.io.wd.poke(123.U); dut.io.we.poke(true.B)
      dut.clock.step()

      // διαβάζουμε από rs1=x5
      dut.io.we.poke(false.B)
      dut.io.rs1.poke(5.U); dut.io.rs2.poke(0.U)
      dut.clock.step()
      dut.io.rd1.expect(123.U)
    }
  }

  it should "keep x0 always zero" in {
    test(new RegisterFile) { dut =>
      // δοκίμασε να γράψεις στο x0 -> πρέπει να μείνει 0
      dut.io.rd.poke(0.U); dut.io.wd.poke(999.U); dut.io.we.poke(true.B)
      dut.clock.step()

      dut.io.we.poke(false.B)
      dut.io.rs1.poke(0.U); dut.io.rs2.poke(0.U)
      dut.clock.step()
      dut.io.rd1.expect(0.U)
    }
  }

  it should "support two independent reads" in {
    test(new RegisterFile) { dut =>
      // γράψε x1=10, x2=20
      dut.io.we.poke(true.B); dut.io.rd.poke(1.U); dut.io.wd.poke(10.U); dut.clock.step()
      dut.io.rd.poke(2.U); dut.io.wd.poke(20.U); dut.clock.step()

      // διάβασε ταυτόχρονα
      dut.io.we.poke(false.B)
      dut.io.rs1.poke(1.U); dut.io.rs2.poke(2.U)
      dut.clock.step()
      dut.io.rd1.expect(10.U); dut.io.rd2.expect(20.U)
    }
  }
}
