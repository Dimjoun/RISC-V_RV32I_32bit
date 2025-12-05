package cpu

import chisel3._
import chisel3.util._

class CtrlIO extends Bundle {
  val instr    = Input(UInt(32.W))
  val aluFn    = Output(UInt(4.W)) // 0..7 όπως στην ALU
  val useImm   = Output(Bool())
  val memRead  = Output(Bool())
  val memWrite = Output(Bool())
  val regWrite = Output(Bool())
  val branch   = Output(Bool())
  val jump     = Output(Bool())
}

class Control extends Module {
  val io = IO(new CtrlIO)

  val opcode = io.instr(6,0)
  val funct3 = io.instr(14,12)
  val funct7 = io.instr(31,25)

  // defaults
  io.aluFn    := 0.U
  io.useImm   := false.B
  io.memRead  := false.B
  io.memWrite := false.B
  io.regWrite := false.B
  io.branch   := false.B
  io.jump     := false.B

  // helpers για R/IMM μεταφράσεις → aluFn
  def aluFromFunct(f3: UInt, f7: UInt): UInt = {
    val out = WireDefault(0.U(4.W)) // ADD default
    switch(f3) {
      is("b000".U) { out := Mux(f7 === "b0100000".U, 1.U, 0.U) } // SUB : ADD
      is("b111".U) { out := 2.U } // AND
      is("b110".U) { out := 3.U } // OR
      is("b100".U) { out := 4.U } // XOR
      is("b001".U) { out := 5.U } // SLL
      is("b101".U) { out := Mux(f7 === "b0100000".U, 7.U, 6.U) } // SRA : SRL
    }
    out
  }

  switch(opcode) {
    is("b0110011".U) { // OP (R-type)
      io.regWrite := true.B
      io.aluFn    := aluFromFunct(funct3, funct7)
    }
    is("b0010011".U) { // OP-IMM (I-type ALU)
      io.regWrite := true.B
      io.useImm   := true.B
      // για SRLI/SRAI κοιτάμε bit 30 (μέσα στο "funct7")
      val f7i = Cat(io.instr(31,25))
      io.aluFn := MuxLookup(funct3, 0.U, Seq(
        "b000".U -> 0.U, // ADDI
        "b111".U -> 2.U, // ANDI
        "b110".U -> 3.U, // ORI
        "b100".U -> 4.U, // XORI
        "b001".U -> 5.U, // SLLI
        "b101".U -> Mux(io.instr(30), 7.U, 6.U) // SRAI : SRLI
      ))
    }
    is("b0000011".U) { // LOAD (LW)
      io.regWrite := true.B
      io.useImm   := true.B
      io.memRead  := true.B
      io.aluFn    := 0.U // addr = rs1 + imm
    }
    is("b0100011".U) { // STORE (SW)
      io.useImm   := true.B
      io.memWrite := true.B
      io.aluFn    := 0.U
    }
    is("b1100011".U) { // BRANCH (π.χ. BEQ)
      io.branch := true.B
      io.aluFn  := 1.U // SUB για σύγκριση (equal/less κλπ – εδώ BEQ)
    }
    is("b1101111".U) { // JAL
      io.jump    := true.B
      io.regWrite:= true.B // γράφει rd=pc+4
    }
    is("b1100111".U) { // JALR
      io.jump    := true.B
      io.regWrite:= true.B
      io.useImm  := true.B
      io.aluFn   := 0.U // base+imm
    }
    is("b0110111".U) { // LUI
      io.regWrite:= true.B
      io.useImm  := true.B // θα το χειριστούμε στο datapath
    }
    is("b0010111".U) { // AUIPC
      io.regWrite:= true.B
      io.useImm  := true.B
    }
  }
}
