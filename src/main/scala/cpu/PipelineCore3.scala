// src/main/scala/cpu/PipelineCore3.scala
package cpu

import chisel3._
import chisel3.util._

class PipelineCore3(prog: Seq[UInt], dataInit: Seq[UInt] = Seq()) extends Module {
  val io = IO(new Bundle {
    val dbgRead    = Input(Bool())
    val dbgRegIdx  = Input(UInt(5.W))
    val dbgRegOut  = Output(UInt(32.W))
    val dbgMemAddr = Input(UInt(10.W)) // word index
    val dbgMemOut  = Output(UInt(32.W))
  })

  // ---------------- IF ----------------
  val pc      = RegInit(0.U(32.W))
  val imem    = VecInit(prog)
  val instrIF = Mux(pc(31,2) < imem.length.U, imem(pc(31,2)), 0.U)
  val pcPlus4 = pc + 4.U

  // IF/ID
  val if_id_pc    = RegInit(0.U(32.W))
  val if_id_instr = RegInit(0.U(32.W))

  // ---------------- ID ----------------
  val instrID = if_id_instr

  val ctrl  = Module(new Control); ctrl.io.instr := instrID
  val immg  = Module(new ImmGen);  immg.io.instr := instrID
  val immID = immg.io.imm

  val rs1ID = instrID(19,15)
  val rs2ID = instrID(24,20)
  val rdID  = instrID(11,7)

  val regf = Module(new RegisterFile)
  // Debug: όταν dbgRead=true, ο read-port1 δείχνει dbgRegIdx
  regf.io.rs1 := Mux(io.dbgRead, io.dbgRegIdx, rs1ID)
  regf.io.rs2 := rs2ID
  regf.io.rd  := 0.U
  regf.io.we  := false.B
  regf.io.wd  := 0.U

  // ------------- ID/EX -------------
  val id_ex_pc      = RegInit(0.U(32.W))
  val id_ex_rd1     = RegInit(0.U(32.W))
  val id_ex_rd2     = RegInit(0.U(32.W))
  val id_ex_imm     = RegInit(0.U(32.W))
  val id_ex_rs1     = RegInit(0.U(5.W))
  val id_ex_rs2     = RegInit(0.U(5.W))
  val id_ex_rd      = RegInit(0.U(5.W))
  val id_ex_instr   = RegInit(0.U(32.W))
  val id_ex_aluFn   = RegInit(0.U(4.W))
  val id_ex_useImm  = RegInit(false.B)
  val id_ex_memRead = RegInit(false.B)
  val id_ex_memWrite= RegInit(false.B)
  val id_ex_regWrite= RegInit(false.B)
  val id_ex_branch  = RegInit(false.B)
  val id_ex_jump    = RegInit(false.B)

  // ------------- EX/MEM -------------
  val ex_mem_pc       = RegInit(0.U(32.W))
  val ex_mem_aluOut   = RegInit(0.U(32.W))
  val ex_mem_storeV   = RegInit(0.U(32.W))
  val ex_mem_rs2      = RegInit(0.U(5.W))
  val ex_mem_rd       = RegInit(0.U(5.W))
  val ex_mem_instr    = RegInit(0.U(32.W))
  val ex_mem_memRead  = RegInit(false.B)
  val ex_mem_memWrite = RegInit(false.B)
  val ex_mem_regWrite = RegInit(false.B)

  // ------------- MEM/WB -------------
  val mem_wb_pc       = RegInit(0.U(32.W))
  val mem_wb_rd       = RegInit(0.U(5.W))
  val mem_wb_aluOut   = RegInit(0.U(32.W))
  val mem_wb_load     = RegInit(0.U(32.W))
  val mem_wb_instr    = RegInit(0.U(32.W))
  val mem_wb_regWrite = RegInit(false.B)

  // ------------- D-MEM -------------
  // word-addressed (ίδιο μοντέλο με Core)
  val dmem = RegInit(VecInit(Seq.tabulate(1024){ i =>
    if (i < dataInit.length) dataInit(i) else 0.U(32.W)
  }))

  // ------------- Hazards & Control -------------
  val flushNext = WireInit(false.B)
  val pcNext    = WireInit(pcPlus4)

  // 1-cycle load-use stall
  val loadUseHaz = id_ex_memRead && id_ex_rd.orR &&
                   ((id_ex_rd === rs1ID) || (id_ex_rd === rs2ID))

  // ---------------- EX ----------------
  // Forwarding & ALU θα χρησιμοποιήσουν τιμές από τα ID/EX regs,
  // Άρα αποφασίζουμε εδώ τα control για PC/flush αλλά ενημερώνουμε regs παρακάτω.
  val opcodeWB   = mem_wb_instr(6,0)
  val wb_isLOAD  = opcodeWB === "b0000011".U
  val wbData     = Mux(wb_isLOAD, mem_wb_load, mem_wb_aluOut)

  val fwdA_EXMEM = ex_mem_regWrite && (ex_mem_rd =/= 0.U) && (ex_mem_rd === id_ex_rs1) && !ex_mem_memRead
  val fwdA_MEMWB = mem_wb_regWrite && (mem_wb_rd =/= 0.U) && (mem_wb_rd === id_ex_rs1)
  val opA        = Mux(fwdA_EXMEM, ex_mem_aluOut, Mux(fwdA_MEMWB, wbData, id_ex_rd1))

  val fwdB_EXMEM = ex_mem_regWrite && (ex_mem_rd =/= 0.U) && (ex_mem_rd === id_ex_rs2) && !ex_mem_memRead
  val fwdB_MEMWB = mem_wb_regWrite && (mem_wb_rd =/= 0.U) && (mem_wb_rd === id_ex_rs2)
  val opB_rf     = Mux(fwdB_EXMEM, ex_mem_aluOut, Mux(fwdB_MEMWB, wbData, id_ex_rd2))
  val opB        = Mux(id_ex_useImm, id_ex_imm, opB_rf)

  val alu = Module(new ALU)
  alu.io.a  := opA
  alu.io.b  := opB
  alu.io.fn := id_ex_aluFn

  // Branch/Jumps resolve στο EX
  val opcodeEX  = id_ex_instr(6,0)
  val ex_isJAL  = opcodeEX === "b1101111".U
  val ex_isJALR = opcodeEX === "b1100111".U
  val takeBEQ   = id_ex_branch && (opA === opB)

  // ImmGen ήδη δίνει byte offsets (LSB=0) για B/J. ΜΗΔΕΝ έξτρα shifts.
  val targetB  = id_ex_pc + id_ex_imm
  val targetJ  = id_ex_pc + id_ex_imm
  val targetJR = (opA + id_ex_imm) & (~1.U(32.W))

  when (takeBEQ)  { pcNext := targetB;  flushNext := true.B }
  when (ex_isJAL) { pcNext := targetJ;  flushNext := true.B }
  when (ex_isJALR){ pcNext := targetJR; flushNext := true.B }

  // ---------------- IF/ID & ID/EX updates (προτεραιότητες) ----------------
  def bubbleIDEX(): Unit = {
    id_ex_pc := 0.U; id_ex_rd1 := 0.U; id_ex_rd2 := 0.U; id_ex_imm := 0.U
    id_ex_rs1 := 0.U; id_ex_rs2 := 0.U; id_ex_rd := 0.U; id_ex_instr := 0.U
    id_ex_aluFn := 0.U; id_ex_useImm := false.B
    id_ex_memRead := false.B; id_ex_memWrite := false.B
    id_ex_regWrite := false.B; id_ex_branch := false.B; id_ex_jump := false.B
  }

  when (flushNext) {
    // flush: αλλάζουμε PC και σκοτώνουμε ΚΑΙ τις δύο επόμενες
    pc := pcNext
    if_id_pc := 0.U; if_id_instr := 0.U
    bubbleIDEX()
  } .elsewhen (loadUseHaz) {
    // stall: κρατάμε IF/ID, βάζουμε bubble στο ID/EX
    pc := pc
    if_id_pc := if_id_pc; if_id_instr := if_id_instr
    bubbleIDEX()
  } .otherwise {
    // normal ροή
    pc := pcNext
    if_id_pc := pc; if_id_instr := instrIF

    id_ex_pc    := if_id_pc
    id_ex_rd1   := regf.io.rd1
    id_ex_rd2   := regf.io.rd2
    id_ex_imm   := immID
    id_ex_rs1   := rs1ID
    id_ex_rs2   := rs2ID
    id_ex_rd    := rdID
    id_ex_instr := instrID
    id_ex_aluFn    := ctrl.io.aluFn
    id_ex_useImm   := ctrl.io.useImm
    id_ex_memRead  := ctrl.io.memRead
    id_ex_memWrite := ctrl.io.memWrite
    id_ex_regWrite := ctrl.io.regWrite
    id_ex_branch   := ctrl.io.branch
    id_ex_jump     := ctrl.io.jump
  }

  // ------------- EX/MEM -------------
  ex_mem_pc       := id_ex_pc
  ex_mem_aluOut   := alu.io.out
  ex_mem_storeV   := opB_rf
  ex_mem_rs2      := id_ex_rs2
  ex_mem_rd       := id_ex_rd
  ex_mem_instr    := id_ex_instr
  ex_mem_memRead  := id_ex_memRead
  ex_mem_memWrite := id_ex_memWrite
  ex_mem_regWrite := id_ex_regWrite

  // ---------------- MEM ----------------
  val addrWord = ex_mem_aluOut(9,0) // word-index
  val loadData = dmem(addrWord)

  // store-forward από WB αν rs2 έρχεται εκείνη τη στιγμή
  val storeDataFinal = MuxCase(ex_mem_storeV, Seq(
    (mem_wb_regWrite && (mem_wb_rd =/= 0.U) && (mem_wb_rd === ex_mem_rs2)) -> wbData
  ))
  when (ex_mem_memWrite) { dmem(addrWord) := storeDataFinal }

  // ------------- MEM/WB -------------
  mem_wb_pc       := ex_mem_pc
  mem_wb_rd       := ex_mem_rd
  mem_wb_aluOut   := ex_mem_aluOut
  mem_wb_load     := loadData
  mem_wb_instr    := ex_mem_instr
  mem_wb_regWrite := ex_mem_regWrite

  // ---------------- WB ----------------
  val opcodeWB2  = mem_wb_instr(6,0)
  val wb_isJAL2  = opcodeWB2 === "b1101111".U
  val wb_isJALR2 = opcodeWB2 === "b1100111".U
  val wb_isLOAD2 = opcodeWB2 === "b0000011".U

  val wbData2 =
    Mux(wb_isLOAD2,  mem_wb_load,
    Mux(wb_isJAL2 || wb_isJALR2, mem_wb_pc + 4.U, mem_wb_aluOut))

  regf.io.rd := mem_wb_rd
  regf.io.we := mem_wb_regWrite
  regf.io.wd := wbData2

  // Debug
  io.dbgRegOut := regf.io.rd1
  io.dbgMemOut := dmem(io.dbgMemAddr)
}
