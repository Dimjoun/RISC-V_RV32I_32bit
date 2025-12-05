// src/main/scala/cpu/PipelineCore2.scala
package cpu

import chisel3._
import chisel3.util._

/** PipelineCore2: IF/ID + ID/EX (2-stage pipeline).
  * Τα MEM/WB μένουν “μαζεμένα” όπως πριν, για να προχωράμε ήπια.
  */
class PipelineCore2(prog: Seq[UInt], dataInit: Seq[UInt] = Seq()) extends Module {
  val io = IO(new Bundle {
    val dbgRead    = Input(Bool())
    val dbgRegIdx  = Input(UInt(5.W))
    val dbgRegOut  = Output(UInt(32.W))
    val dbgMemAddr = Input(UInt(10.W)) // word index
    val dbgMemOut  = Output(UInt(32.W))
  })

  // ---------------- IF ----------------
  val pc = RegInit(0.U(32.W))
  val imem = VecInit(prog)
  val instrIF = Mux(pc(31,2) < imem.length.U, imem(pc(31,2)), 0.U)
  val pcNextDefault = pc + 4.U

  // IF/ID regs
  val if_id_pc    = RegInit(0.U(32.W))
  val if_id_instr = RegInit(0.U(32.W))
  if_id_pc    := pc
  if_id_instr := instrIF

  // ---------------- ID ----------------
  val instr = if_id_instr

  val ctrl  = Module(new Control); ctrl.io.instr := instr
  val immg  = Module(new ImmGen);  immg.io.instr := instr
  val imm   = immg.io.imm

  val regf = Module(new RegisterFile)
  val rs1 = instr(19,15)
  val rs2 = instr(24,20)
  val rd  = instr(11,7)

  // Debug read: όταν dbgRead=true, ο rd1 δείχνει dbgRegIdx
  regf.io.rs1 := Mux(io.dbgRead, io.dbgRegIdx, rs1)
  regf.io.rs2 := rs2
  // προσοχή: το rd/we/wd θα οδηγηθούν από την EX/WB φάση (παρακάτω)
  regf.io.rd  := 0.U
  regf.io.we  := false.B
  regf.io.wd  := 0.U

  // ---------------- ID/EX pipeline regs ----------------
  val id_ex_pc    = RegInit(0.U(32.W))
  val id_ex_rd1   = RegInit(0.U(32.W))
  val id_ex_rd2   = RegInit(0.U(32.W))
  val id_ex_imm   = RegInit(0.U(32.W))
  val id_ex_rd    = RegInit(0.U(5.W))
  val id_ex_instr = RegInit(0.U(32.W))

  // Control signals as individual regs (όχι bundle με flips)
  val id_ex_aluFn    = RegInit(0.U(4.W))
  val id_ex_useImm   = RegInit(false.B)
  val id_ex_memRead  = RegInit(false.B)
  val id_ex_memWrite = RegInit(false.B)
  val id_ex_regWrite = RegInit(false.B)
  val id_ex_branch   = RegInit(false.B)
  val id_ex_jump     = RegInit(false.B)

  // Latch από ID
  id_ex_pc    := if_id_pc
  id_ex_rd1   := regf.io.rd1
  id_ex_rd2   := regf.io.rd2
  id_ex_imm   := imm
  id_ex_rd    := rd
  id_ex_instr := instr

  id_ex_aluFn    := ctrl.io.aluFn
  id_ex_useImm   := ctrl.io.useImm
  id_ex_memRead  := ctrl.io.memRead
  id_ex_memWrite := ctrl.io.memWrite
  id_ex_regWrite := ctrl.io.regWrite
  id_ex_branch   := ctrl.io.branch
  id_ex_jump     := ctrl.io.jump

  // ---------------- EX / MEM / WB (μαζί) ----------------
  val alu = Module(new ALU)
  val aluB = Mux(id_ex_useImm, id_ex_imm, id_ex_rd2)
  alu.io.a  := id_ex_rd1
  alu.io.b  := aluB
  alu.io.fn := id_ex_aluFn

  // Data memory: word-addressed, combinational read
  val dmem = RegInit(VecInit(Seq.tabulate(1024){ i =>
    if (i < dataInit.length) dataInit(i) else 0.U(32.W)
  }))
  val addrWord = alu.io.out(9,0)
  val loadData = dmem(addrWord)
  when (id_ex_memWrite) { dmem(addrWord) := id_ex_rd2 }

  // Decode opcodes από το id_ex_instr
  val opcode = id_ex_instr(6,0)
  val isLUI   = opcode === "b0110111".U
  val isAUIPC = opcode === "b0010111".U
  val isJAL   = opcode === "b1101111".U
  val isJALR  = opcode === "b1100111".U
  val isLOAD  = opcode === "b0000011".U

  // Writeback data
  val wbData =
    Mux(isLOAD,  loadData,
    Mux(isLUI,   id_ex_imm,
    Mux(id_ex_jump || isJALR, id_ex_pc + 4.U,
    Mux(isAUIPC, id_ex_pc + id_ex_imm, alu.io.out))))

  // Συνδέουμε το writeback στον regfile
  regf.io.rd := id_ex_rd
  regf.io.we := id_ex_regWrite
  regf.io.wd := wbData

  // Branch / Jumps (targets με βάση id_ex_pc)
  val takeBranch = id_ex_branch && (id_ex_rd1 === id_ex_rd2) // BEQ μόνο προς το παρόν
  val targetB  = id_ex_pc + id_ex_imm
  val targetJ  = id_ex_pc + id_ex_imm
  val targetJR = (id_ex_rd1 + id_ex_imm) & (~1.U(32.W))

  val pcNext = Mux(takeBranch, targetB,
               Mux(isJAL, targetJ,
               Mux(isJALR, targetJR, pcNextDefault)))
  pc := pcNext

  // Debug
  io.dbgRegOut := regf.io.rd1
  io.dbgMemOut := dmem(io.dbgMemAddr)
}
