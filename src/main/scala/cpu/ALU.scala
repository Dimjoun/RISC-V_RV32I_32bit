package cpu

import chisel3._
import chisel3.util._

/** Απλή 32-bit ALU με 8 πράξεις (fn: 0..7) */
class ALU extends Module {
  val io = IO(new Bundle {
    val a    = Input(UInt(32.W))
    val b    = Input(UInt(32.W))
    val fn   = Input(UInt(4.W))
    val out  = Output(UInt(32.W))
    val zero = Output(Bool())
  })

  val shamt = io.b(4,0)
  val aS    = Wire(SInt(32.W)); aS := io.a.asSInt // ρητά 32-bit SInt

  val result = WireDefault(0.U(32.W))

  switch(io.fn) {
    is(0.U) { result := io.a + io.b }                       // ADD
    is(1.U) { result := io.a - io.b }                       // SUB
    is(2.U) { result := io.a & io.b }                       // AND
    is(3.U) { result := io.a | io.b }                       // OR
    is(4.U) { result := io.a ^ io.b }                       // XOR
    is(5.U) { result := (io.a << shamt)(31,0) }             // SLL
    is(6.U) { result := (io.a >> shamt) }                   // SRL (λογικό)
    is(7.U) { result := (aS >> shamt).asUInt }              // SRA (αριθμητικό)
  }

  io.out  := result
  io.zero := (result === 0.U)
}
