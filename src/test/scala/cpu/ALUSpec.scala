package cpu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class ALUSpec extends AnyFlatSpec with ChiselScalatestTester {

  "ALU" should "ADD" in {
    test(new ALU) { dut =>
      dut.io.a.poke(10.U); dut.io.b.poke(32.U); dut.io.fn.poke(0.U)
      dut.clock.step(); dut.io.out.expect(42.U); dut.io.zero.expect(false.B)
    }
  }

  it should "SUB" in {
    test(new ALU) { dut =>
      dut.io.a.poke(42.U); dut.io.b.poke(42.U); dut.io.fn.poke(1.U)
      dut.clock.step(); dut.io.out.expect(0.U); dut.io.zero.expect(true.B)
    }
  }

  it should "AND" in {
    test(new ALU) { dut =>
      dut.io.a.poke("hF0".U); dut.io.b.poke("h0F".U); dut.io.fn.poke(2.U)
      dut.clock.step(); dut.io.out.expect(0.U); dut.io.zero.expect(true.B)
    }
  }

  it should "OR" in {
    test(new ALU) { dut =>
      dut.io.a.poke("hF0".U); dut.io.b.poke("h0F".U); dut.io.fn.poke(3.U)
      dut.clock.step(); dut.io.out.expect("hFF".U)
    }
  }

  it should "XOR" in {
    test(new ALU) { dut =>
      dut.io.a.poke("hAA".U); dut.io.b.poke("hFF".U); dut.io.fn.poke(4.U)
      dut.clock.step(); dut.io.out.expect("h55".U)
    }
  }

  it should "SLL" in {
    test(new ALU) { dut =>
      dut.io.a.poke(1.U); dut.io.b.poke(4.U); dut.io.fn.poke(5.U)
      dut.clock.step(); dut.io.out.expect(16.U)
    }
  }

  it should "SRL" in {
    test(new ALU) { dut =>
      dut.io.a.poke(16.U); dut.io.b.poke(2.U); dut.io.fn.poke(6.U)
      dut.clock.step(); dut.io.out.expect(4.U)
    }
  }

  it should "SRA (sign-extend right shift)" in {
    test(new ALU) { dut =>
      // -8 ως 32-bit δύοσυμπλήρωμα
      dut.io.a.poke("hFFFF_FFF8".U(32.W))
      dut.io.b.poke(1.U)
      dut.io.fn.poke(7.U)
      dut.clock.step()
      // Περιμένουμε -4 ως 32-bit: 0xFFFF_FFFC
      dut.io.out.expect("hFFFF_FFFC".U(32.W))
    }
  }
}
