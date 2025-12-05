package cpu

import chisel3._
import chisel3.util._

/** PipelineCore: 1ο βήμα – IF/ID register (τα υπόλοιπα single-cycle).
  * Στόχος: να εισάγουμε στάδιο IF με PC & fetch register, χωρίς να αλλάξει συμπεριφορά.
  */
class PipelineCore(prog: Seq[UInt], dataInit: Seq[UInt] = Seq()) extends Module {
  val io = IO(new Bundle {
    // Ίδιες debug θύρες με το Core για να ξαναχρησιμοποιήσουμε τα tests
    val dbgRead    = Input(Bool())
    val dbgRegIdx  = Input(UInt(5.W))
    val dbgRegOut  = Output(UInt(32.W))
    val dbgMemAddr = Input(UInt(10.W)) // word index
    val dbgMemOut  = Output(UInt(32.W))
  })

  // ---------------- IF stage ----------------
  val pc = RegInit(0.U(32.W))

  // I-MEM (ROM)
  val imem = VecInit(prog)
  val instrIF = Mux(pc(31,2) < imem.length.U, imem(pc(31,2)), 0.U)

  // IF/ID pipeline register
  val if_id_pc    = RegInit(0.U(32.W))
  val if_id_instr = RegInit(0.U(32.W))

  // default: next PC = pc + 4 (θα το αντικατασταθεί πιο κάτω αν branch/jump)
  var pcNext = pc + 4.U

  // Latch IF → ID κάθε κύκλο
  if_id_pc    := pc
  if_id_instr := instrIF

  // ---------------- ID/EX/MEM/WB “όλα μαζί” για τώρα ----------------
  val instr = if_id_instr          // από το pipeline reg
  val ctrl  = Module(new Control); ctrl.io.instr := instr
  val immg  = Module(new ImmGen);  immg.io.instr := instr
  val imm   = immg.io.imm

  val regf = Module(new RegisterFile)
  val rs1 = instr(19,15)
  val rs2 = instr(24,20)
  val rd  = instr(11,7)
  regf.io.rs1 := Mux(io.dbgRead, io.dbgRegIdx, rs1)
  regf.io.rs2 := rs2
  regf.io.rd  := rd
  regf.io.we  := ctrl.io.regWrite

  val alu = Module(new ALU)
  alu.io.a  := regf.io.rd1
  val aluB  = Mux(ctrl.io.useImm, imm, regf.io.rd2)
  alu.io.b  := aluB
  alu.io.fn := ctrl.io.aluFn

  // D-MEM: word-addressed, combinational read (όπως στο Core)
  val dmem = RegInit(VecInit(Seq.tabulate(1024){ i =>
    if (i < dataInit.length) dataInit(i) else 0.U(32.W)
  }))

  val addrWord = alu.io.out(9,0) // Δουλεύουμε σε word indices (0..1023)
  val loadData = dmem(addrWord)
  when (ctrl.io.memWrite) { dmem(addrWord) := regf.io.rd2 }

  // Writeback mux (ίδιο με Core)
  val opcode = instr(6,0)
  val isLUI   = opcode === "b0110111".U
  val isAUIPC = opcode === "b0010111".U
  val isJAL   = opcode === "b1101111".U
  val isJALR  = opcode === "b1100111".U
  val isLOAD  = opcode === "b0000011".U

  val wbData =
    Mux(isLOAD,  loadData,
    Mux(isLUI,   imm,
    Mux(isJAL || isJALR, if_id_pc + 4.U,    // PC του IF/ID
    Mux(isAUIPC, if_id_pc + imm, alu.io.out))))

  regf.io.wd := wbData

  // Branch / Jump target (με βάση if_id_pc για συνέπεια)
  val takeBranch = ctrl.io.branch && (regf.io.rd1 === regf.io.rd2) // μόνο BEQ εδώ
  val targetB  = if_id_pc + imm
  val targetJ  = if_id_pc + imm
  val targetJR = (regf.io.rd1 + imm) & (~1.U(32.W))

  // Υπολογισμός επόμενου PC
  pcNext = Mux(takeBranch, targetB,
           Mux(isJAL, targetJ,
           Mux(isJALR, targetJR, pc + 4.U)))

  // Ενημέρωση PC (τέλος κύκλου)
  pc := pcNext

  // Debug
  io.dbgRegOut := regf.io.rd1
  io.dbgMemOut := dmem(io.dbgMemAddr)
}
