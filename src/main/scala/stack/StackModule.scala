package stack

import chisel3._
import chisel3.util._
import chisel3.stage.ChiselStage
import java.nio.file.Paths

class StackModule(val dataWidth: Int, val len: Int) extends Module {
  require(dataWidth > 0, "dataWidth must be > 0")
  require(len > 0, "len must be > 0")

  object Opcodes {
    val PUSH  = "b0100111".U(7.W)
    val POP   = "b1000011".U(7.W)
    val PEEK  = "b1000000".U(7.W)
    val NOP   = "b0000000".U(7.W)
  }

  val io = IO(new Bundle {
    val in        = Input(UInt(32.W))
    val out       = Output(UInt(dataWidth.W))
    val underflow = Output(Bool())
    val overflow  = Output(Bool())
    val isEmpty   = Output(Bool())
    val isFull    = Output(Bool())
    val popped    = Output(Bool())
    val peeked    = Output(Bool())
  })


  val stack = Mem(len, UInt(dataWidth.W))
  val sp = RegInit(0.U(log2Ceil(len+1).W))


  def isPushOp: Bool = io.in(6, 0) === Opcodes.PUSH
  def isPopOp: Bool = io.in(6, 0) === Opcodes.POP
  def isPeekOp: Bool = io.in(6, 0) === Opcodes.PEEK


  def getImmData: UInt = {
    if (dataWidth <= 25) {
      io.in(31, 7)(dataWidth - 1, 0)
    } else {
      Cat(0.U((dataWidth - 25).W), io.in(31, 7))
    }
  }


  val canPush: Bool = sp < len.U
  val canPop: Bool = sp > 0.U
  val topAddr: UInt = Mux(sp > 0.U, sp - 1.U, 0.U)


  val outReg = RegInit(0.U(dataWidth.W))
  val underflowReg = RegInit(false.B)
  val overflowReg = RegInit(false.B)
  val poppedReg = RegInit(false.B)
  val peekedReg = RegInit(false.B)


  io.out := outReg
  io.underflow := underflowReg
  io.overflow := overflowReg
  io.popped := poppedReg
  io.peeked := peekedReg
  io.isEmpty := (sp === 0.U)
  io.isFull := (sp === len.U)


  when(isPushOp || isPopOp || isPeekOp) {
    underflowReg := false.B
    overflowReg := false.B
    poppedReg := false.B
    peekedReg := false.B
    outReg := 0.U  
  }


  def pushOperation(immData: UInt): Unit = {
    when(canPush) {
      stack(sp) := immData
      sp := sp + 1.U
      outReg := 0.U 
    }.otherwise {
      overflowReg := true.B
    }
  }

  def popOperation(): Unit = {
    when(canPop) {
      outReg := stack(topAddr)
      sp := sp - 1.U
      poppedReg := true.B
    }.otherwise {
      underflowReg := true.B
    }
  }

  def peekOperation(): Unit = {
    when(canPop) {
      outReg := stack(topAddr)
      peekedReg := true.B
    }.otherwise {
      underflowReg := true.B
    }
  }

  
  when(isPushOp) {
    pushOperation(getImmData)
  }

  when(isPopOp) {
    popOperation()
  }

  when(isPeekOp) {
    peekOperation()
  }
}

object SVGen extends App {
  val out = Paths.get(
    "out",
    this.getClass
      .getName
      .stripSuffix("$")
  ).toString
  new ChiselStage().emitSystemVerilog(
    new StackModule(args(0).toInt, args(1).toInt),
    Array("--target-dir", out)
  )
}
