package cpu

import chisel3._

class RegFileIO extends Bundle {
  val rs1 = Input(UInt(5.W))
  val rs2 = Input(UInt(5.W))
  val rd  = Input(UInt(5.W))
  val wd  = Input(UInt(32.W))
  val we  = Input(Bool())
  val rd1 = Output(UInt(32.W))
  val rd2 = Output(UInt(32.W))
}

/** 32x32 register file. x0 = 0 πάντα. */
class RegisterFile extends Module {
  val io = IO(new RegFileIO)

  val regs = RegInit(VecInit(Seq.fill(32)(0.U(32.W))))

  // read ports (ασύγχρονοι)
  io.rd1 := Mux(io.rs1.orR, regs(io.rs1), 0.U)
  io.rd2 := Mux(io.rs2.orR, regs(io.rs2), 0.U)

  // write port (συγχρονισμένος)
  when (io.we && io.rd.orR) {
    regs(io.rd) := io.wd
  }
}
