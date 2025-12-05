package cpu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class AdderSpec extends AnyFlatSpec with ChiselScalatestTester {
  "Adder" should "add two numbers" in {
    test(new Adder) { dut =>
      dut.io.a.poke(10.U)
      dut.io.b.poke(32.U)
      dut.clock.step()
      dut.io.y.expect(42.U)
    }
  }
}
