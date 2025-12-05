package cpu

import chisel3._
import chisel3.util._

/** Single-cycle RISC-V RV32I (μίνι υποσύνολο) */
class Core(prog: Seq[UInt], dataInit: Seq[UInt] = Seq()) extends Module {
  val io = IO(new Bundle {
    // Debug reads
    val dbgRead   = Input(Bool())
    val dbgRegIdx = Input(UInt(5.W))
    val dbgRegOut = Output(UInt(32.W))
    val dbgMemAddr = Input(UInt(10.W))  // word index
    val dbgMemOut  = Output(UInt(32.W))
  })

  // --- Program Counter
  val pc = RegInit(0.U(32.W))
  val pcNext = Wire(UInt(32.W))
  pc := pcNext

  // --- Instruction memory (ROM)
  val imem = VecInit(prog)
  val instr = Mux(pc(31,2) < imem.length.U, imem(pc(31,2)), 0.U)

  // --- Υπομονάδες
  val ctrl = Module(new Control); ctrl.io.instr := instr
  val immg = Module(new ImmGen);  immg.io.instr := instr
  val imm  = immg.io.imm

  val regf = Module(new RegisterFile)
  val rs1 = instr(19,15)
  val rs2 = instr(24,20)
  val rd  = instr(11,7)

  // Debug mux: όταν dbgRead=true, ο read-port1 δείχνει dbgRegIdx
  regf.io.rs1 := Mux(io.dbgRead, io.dbgRegIdx, rs1)
  regf.io.rs2 := rs2
  regf.io.rd  := rd
  regf.io.we  := ctrl.io.regWrite

  val alu = Module(new ALU)
  alu.io.a  := regf.io.rd1
  val aluB  = Mux(ctrl.io.useImm, imm, regf.io.rd2)
  alu.io.b  := aluB
  alu.io.fn := ctrl.io.aluFn

  // --- Data memory (word-addressed, immediate read)
val initSeq: Seq[UInt] = (0 until 1024).map { i =>
  if (i < dataInit.length) dataInit(i) else 0.U(32.W)
}
val dmem = RegInit(VecInit(initSeq))


 val addrWord = alu.io.out(9,0)  // ΧΩΡΙΣ shift: δουλεύουμε σε word indices (0..1023)

  val loadData = dmem(addrWord)
  when (ctrl.io.memWrite) { dmem(addrWord) := regf.io.rd2 }

  // --- Writeback
  val opcode = instr(6,0)
  val isLUI   = opcode === "b0110111".U
  val isAUIPC = opcode === "b0010111".U
  val isJAL   = opcode === "b1101111".U
  val isJALR  = opcode === "b1100111".U
  val isLOAD  = opcode === "b0000011".U

  val wbData =
    Mux(isLOAD,  loadData,
    Mux(isLUI,   imm,
    Mux(isJAL || isJALR, pc + 4.U,
    Mux(isAUIPC, pc + imm, alu.io.out))))

  regf.io.wd := wbData

  // --- PC update (μόνο BEQ προς το παρόν)
  val takeBranch = ctrl.io.branch && (regf.io.rd1 === regf.io.rd2)
  val targetB  = pc + imm
  val targetJ  = pc + imm
  val targetJR = (regf.io.rd1 + imm) & (~1.U(32.W))
  pcNext := Mux(takeBranch, targetB,
            Mux(isJAL, targetJ,
            Mux(isJALR, targetJR, pc + 4.U)))

  // --- Debug outputs
  io.dbgRegOut := regf.io.rd1
  io.dbgMemOut := dmem(io.dbgMemAddr)
}
