/***************************************************************************************
 * Copyright (c) 2026 Beijing Institute of Open Source Chip
 *
 * DiffTest is licensed under Mulan PSL v2.
 * You can use this software according to the terms and conditions of the Mulan PSL v2.
 * You may obtain a copy of Mulan PSL v2 at:
 *          http://license.coscl.org.cn/MulanPSL2
 *
 * THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
 * EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
 * MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
 *
 * See the Mulan PSL v2 for more details.
 ***************************************************************************************/

package difftest.fpga

import chisel3._
import chisel3.util._
import difftest.DifftestMemIO
import difftest.common.{AXI4Bundle, AXI4Stream, AXI4StreamBundle}

object MemInitState extends ChiselEnum {
  val sIdle, sSetup, sAddr, sData, sResp, sDone = Value
}

object H2CAXIs2MemState extends ChiselEnum {
  val sIdle, sReadHeader, sSetup, sReadPayload, sAddr, sData, sResp, sDone, sError = Value
}

object H2CSparseProtocol {
  val Magic = 0x48324353L // "H2CS"
  val OpEnd = 0
  val OpWriteRaw = 1
  val OpZeroFill = 2
}

class AsyncClockFIFO[T <: Data](gen: T, depth: Int, bankWidth: Int = 0) extends Module {
  require(isPow2(depth), s"AsyncClockFIFO depth must be power-of-two, got $depth")
  require(depth >= 4, s"AsyncClockFIFO depth must be at least 4, got $depth")
  require(bankWidth >= 0, s"AsyncClockFIFO bankWidth must be non-negative, got $bankWidth")

  val io = IO(new Bundle {
    val enqClock = Input(Clock())
    val enq = Flipped(Decoupled(gen))
    val deq = Decoupled(gen)
  })

  private val idxWidth = log2Ceil(depth)
  private val ptrWidth = idxWidth + 1
  private val dataWidth = io.enq.bits.asUInt.getWidth
  private val useBankedMem = bankWidth > 0 && bankWidth < dataWidth
  private val numBanks = if (useBankedMem) (dataWidth + bankWidth - 1) / bankWidth else 0
  private val bankedWidth = if (useBankedMem) numBanks * bankWidth else 0
  private val bankPadWidth = if (useBankedMem) bankedWidth - dataWidth else 0
  private val mem = if (useBankedMem) None else Some(Mem(depth, gen))
  private val memBanks =
    if (useBankedMem) Some(Seq.fill(numBanks)(Mem(depth, UInt(bankWidth.W)))) else None

  private def binToGray(x: UInt): UInt = (x >> 1) ^ x

  private def readMem(addr: UInt): T = {
    val out = Wire(chiselTypeOf(io.deq.bits))
    if (useBankedMem) {
      val bankOut = Wire(Vec(numBanks, UInt(bankWidth.W)))
      memBanks.get.zipWithIndex.foreach { case (bank, i) =>
        bankOut(i) := bank.read(addr)
      }
      out := bankOut.asUInt(dataWidth - 1, 0).asTypeOf(out)
    } else {
      out := mem.get.read(addr)
    }
    out
  }

  private def writeMem(addr: UInt, data: T): Unit = {
    if (useBankedMem) {
      val dataUInt = data.asUInt
      val writePayload =
        if (bankPadWidth > 0) {
          Cat(0.U(bankPadWidth.W), dataUInt)
        } else {
          dataUInt
        }
      val writeBanks = writePayload.asTypeOf(Vec(numBanks, UInt(bankWidth.W)))
      memBanks.get.zipWithIndex.foreach { case (bank, i) =>
        bank.write(addr, writeBanks(i))
      }
    } else {
      mem.get.write(addr, data)
    }
  }

  private val rdPtrBin = RegInit(0.U(ptrWidth.W))
  private val rdPtrGray = RegInit(0.U(ptrWidth.W))

  private val (wrPtrBin, wrPtrGray) = withClockAndReset(io.enqClock, reset) {
    val bin = RegInit(0.U(ptrWidth.W))
    val gray = RegInit(0.U(ptrWidth.W))
    (bin, gray)
  }

  private val wrPtrGraySync = RegNext(RegNext(wrPtrGray, 0.U), 0.U)
  private val empty = wrPtrGraySync === rdPtrGray

  io.deq.valid := !empty
  io.deq.bits := readMem(rdPtrBin(idxWidth - 1, 0))
  when(io.deq.fire) {
    val next = rdPtrBin + 1.U
    rdPtrBin := next
    rdPtrGray := binToGray(next)
  }

  withClockAndReset(io.enqClock, reset) {
    val rdPtrGraySync = RegNext(RegNext(rdPtrGray, 0.U), 0.U)
    val wrPtrBinNext = wrPtrBin + 1.U
    val wrPtrGrayNext = binToGray(wrPtrBinNext)
    val full = wrPtrGrayNext === Cat(
      ~rdPtrGraySync(ptrWidth - 1, ptrWidth - 2),
      rdPtrGraySync(ptrWidth - 3, 0),
    )

    io.enq.ready := !full
    when(io.enq.fire) {
      writeMem(wrPtrBin(idxWidth - 1, 0), io.enq.bits)
      wrPtrBin := wrPtrBinNext
      wrPtrGray := wrPtrGrayNext
    }
  }
}

class H2CAXIs2Mem(
  val axisWidth: Int,
  val addrWidth: Int,
  val dataWidth: Int,
  val idWidth: Int,
  val userWidth: Int,
  val baseAddr: BigInt,
) extends Module {
  require(axisWidth % 8 == 0, s"AXIS width $axisWidth must be byte-aligned")
  require(dataWidth % 8 == 0, s"AXI data width $dataWidth must be byte-aligned")
  require(axisWidth % dataWidth == 0, s"AXIS width $axisWidth must be a multiple of AXI data width $dataWidth")
  require(axisWidth >= 256, s"AXIS width $axisWidth must be at least 256 bits for sparse H2C headers")
  require(isPow2(dataWidth / 8), s"AXI data width must be power-of-two bytes, got $dataWidth bits")
  require(4096 % (dataWidth / 8) == 0 && (dataWidth / 8) <= 4096, s"AXI beatBytes ${dataWidth / 8} must divide 4096")
  require(baseAddr % (dataWidth / 8) == 0, s"H2C base address 0x${baseAddr.toString(16)} must be beat-aligned")
  require(
    baseAddr >= 0 && baseAddr < (BigInt(1) << addrWidth),
    s"H2C base address 0x${baseAddr.toString(16)} exceeds $addrWidth-bit AXI address",
  )

  val io = IO(new Bundle {
    val hostClock = Input(Clock())
    val enable = Input(Bool())
    val sparse = Input(Bool())
    val sizeMB = Input(UInt(32.W))
    val ramSizeMB = Input(UInt(32.W))
    val axis = Flipped(new AXI4Stream(axisWidth))
    val axi = new AXI4Bundle(addrWidth, dataWidth, idWidth, userWidth)
    val busy = Output(Bool())
    val done = Output(Bool())
    val error = Output(Bool())
  })

  import H2CAXIs2MemState._

  private val fifoDepth = 32
  private val axisBytes = axisWidth / 8
  private val axisShift = log2Ceil(axisBytes)
  private val chunksPerAxis = axisWidth / dataWidth
  private val chunkWidth = log2Ceil(chunksPerAxis).max(1)
  private val beatBytes = dataWidth / 8
  private val beatShift = log2Ceil(beatBytes)
  private val beatsPer4KB = 4096 / beatBytes
  private val maxBurstBeats = beatsPer4KB.min(256)
  private val rangeWidth = (addrWidth + 21).max(65)
  private val maxAddrBytes =
    if (baseAddr >= (BigInt(1) << addrWidth)) BigInt(0) else (BigInt(1) << addrWidth) - baseAddr
  private val maxBytesAddr = maxAddrBytes.U(rangeWidth.W)

  private val fifo = Module(new AsyncClockFIFO(new AXI4StreamBundle(axisWidth), fifoDepth))
  private val enableSync = withClockAndReset(io.hostClock, reset) {
    RegNext(RegNext(io.enable, false.B), false.B)
  }

  fifo.io.enqClock := io.hostClock
  fifo.io.enq.valid := io.axis.valid && enableSync
  fifo.io.enq.bits := io.axis.bits
  io.axis.ready := fifo.io.enq.ready && enableSync

  private val state = RegInit(sIdle)
  private val isSparse = RegInit(false.B)
  private val zeroMode = RegInit(false.B)
  private val addr = RegInit(baseAddr.U(addrWidth.W))
  private val beatsLeft = RegInit(0.U((addrWidth + 1).W))
  private val payload = Reg(UInt(axisWidth.W))
  private val chunk = RegInit(0.U(chunkWidth.W))
  private val burstBeats = RegInit(0.U(9.W))
  private val burstBeat = RegInit(0.U(9.W))
  private val payloadWords = payload.asTypeOf(Vec(chunksPerAxis, UInt(dataWidth.W)))
  private val beatsInPayload = chunksPerAxis.U(9.W)

  private val ramBytes = (io.ramSizeMB.pad(rangeWidth) << 20)(rangeWidth - 1, 0)
  private val h2cBytes = (io.sizeMB.pad(rangeWidth) << 20)(rangeWidth - 1, 0)
  private val effectiveMaxBytes = Mux(
    io.ramSizeMB =/= 0.U,
    Mux(ramBytes < maxBytesAddr, ramBytes, maxBytesAddr),
    Mux(io.sizeMB =/= 0.U, Mux(h2cBytes < maxBytesAddr, h2cBytes, maxBytesAddr), maxBytesAddr),
  )

  private val beatsTo4KB =
    if (beatsPer4KB == 1) 1.U(10.W)
    else beatsPer4KB.U(10.W) - addr(11, beatShift)
  private val maxThisBurst = Mux(beatsTo4KB < maxBurstBeats.U(10.W), beatsTo4KB(8, 0), maxBurstBeats.U(9.W))

  io.axi.aw.valid := state === sAddr
  io.axi.aw.bits := 0.U.asTypeOf(io.axi.aw.bits)
  io.axi.aw.bits.addr := addr
  io.axi.aw.bits.len := burstBeats(7, 0) - 1.U
  io.axi.aw.bits.size := beatShift.U
  io.axi.aw.bits.burst := 1.U

  io.axi.w.valid := state === sData
  io.axi.w.bits.data := Mux(zeroMode, 0.U, payloadWords(chunk))
  io.axi.w.bits.strb := Fill(beatBytes, 1.U(1.W))
  io.axi.w.bits.last := burstBeat === burstBeats - 1.U

  io.axi.b.ready := state === sResp
  io.axi.ar.valid := false.B
  io.axi.ar.bits := 0.U.asTypeOf(io.axi.ar.bits)
  io.axi.r.ready := false.B

  io.busy := state === sAddr || state === sData || state === sResp
  io.done := state === sDone
  io.error := state === sError
  fifo.io.deq.ready := (state === sReadPayload || state === sReadHeader) && io.enable

  when(!io.enable) {
    state := sIdle
    isSparse := false.B
    zeroMode := false.B
    addr := baseAddr.U(addrWidth.W)
    beatsLeft := (io.sizeMB << (20 - beatShift)).asUInt
    chunk := 0.U
    burstBeats := 0.U
    burstBeat := 0.U
  }.otherwise {
    switch(state) {
      is(sIdle) {
        when(io.sparse) {
          isSparse := true.B
          zeroMode := false.B
          state := sReadHeader
        }.elsewhen(beatsLeft === 0.U) {
          isSparse := false.B
          zeroMode := false.B
          state := sDone
        }.elsewhen(fifo.io.deq.valid) {
          isSparse := false.B
          zeroMode := false.B
          state := sReadPayload
        }
      }
      is(sReadHeader) {
        when(fifo.io.deq.fire) {
          val hdr = fifo.io.deq.bits.data
          val op = hdr(31, 0)
          val magic = hdr(63, 32)
          val byteOffset = hdr(127, 64)
          val byteLen = hdr(191, 128)
          val endOffset = byteOffset.pad(rangeWidth) + byteLen.pad(rangeWidth)
          val magicOk = magic === H2CSparseProtocol.Magic.U(32.W)
          val inRange = endOffset <= effectiveMaxBytes
          val rawAligned = (byteOffset(axisShift - 1, 0) === 0.U) && (byteLen(axisShift - 1, 0) === 0.U)
          val zeroAligned = (byteOffset(beatShift - 1, 0) === 0.U) && (byteLen(beatShift - 1, 0) === 0.U)
          val cmdBeats = (byteLen >> beatShift).asUInt.pad(addrWidth + 1)(addrWidth, 0)

          when(!magicOk) {
            state := sError
          }.elsewhen(op === H2CSparseProtocol.OpEnd.U(32.W)) {
            state := Mux(byteLen === 0.U, sDone, sError)
          }.elsewhen(op === H2CSparseProtocol.OpWriteRaw.U(32.W)) {
            when(inRange && rawAligned) {
              zeroMode := false.B
              addr := baseAddr.U(addrWidth.W) + byteOffset(addrWidth - 1, 0)
              beatsLeft := cmdBeats
              state := Mux(byteLen === 0.U, sReadHeader, sReadPayload)
            }.otherwise {
              state := sError
            }
          }.elsewhen(op === H2CSparseProtocol.OpZeroFill.U(32.W)) {
            when(inRange && zeroAligned) {
              zeroMode := true.B
              addr := baseAddr.U(addrWidth.W) + byteOffset(addrWidth - 1, 0)
              beatsLeft := cmdBeats
              state := Mux(byteLen === 0.U, sReadHeader, sSetup)
            }.otherwise {
              state := sError
            }
          }.otherwise {
            state := sError
          }
        }
      }
      is(sSetup) {
        burstBeats := Mux(beatsLeft > maxThisBurst, maxThisBurst, beatsLeft(8, 0))
        burstBeat := 0.U
        chunk := 0.U
        state := Mux(beatsLeft === 0.U, Mux(isSparse, sReadHeader, sDone), sAddr)
      }
      is(sReadPayload) {
        when(fifo.io.deq.fire) {
          val maxPayloadBurst = Mux(maxThisBurst < beatsInPayload, maxThisBurst, beatsInPayload)
          payload := fifo.io.deq.bits.data
          chunk := 0.U
          burstBeat := 0.U
          burstBeats := Mux(beatsLeft > maxPayloadBurst, maxPayloadBurst, beatsLeft(8, 0))
          state := sAddr
        }
      }
      is(sAddr) {
        when(io.axi.aw.fire) {
          state := sData
        }
      }
      is(sData) {
        when(io.axi.w.fire) {
          addr := addr + beatBytes.U
          when(io.axi.w.bits.last) {
            state := sResp
          }.otherwise {
            chunk := chunk + 1.U
            burstBeat := burstBeat + 1.U
          }
        }
      }
      is(sResp) {
        when(io.axi.b.fire) {
          val clearedBeats = burstBeats.asTypeOf(beatsLeft)
          beatsLeft := beatsLeft - clearedBeats
          when(io.axi.b.bits.id =/= 0.U || io.axi.b.bits.resp =/= 0.U) {
            state := sError
          }.elsewhen(beatsLeft === clearedBeats) {
            state := Mux(isSparse, sReadHeader, sDone)
          }.otherwise {
            state := Mux(zeroMode, sSetup, sReadPayload)
          }
        }
      }
      is(sDone) {
        when(!io.enable) {
          state := sIdle
        }
      }
      is(sError) {
        when(!io.enable) {
          state := sIdle
        }
      }
    }
  }
}

private[fpga] class StableUIntCDC(width: Int) extends Module {
  require(width > 0, s"CDC width must be positive, got $width")

  val io = IO(new Bundle {
    val destinationClock = Input(Clock())
    val in = Input(UInt(width.W))
    val out = Output(UInt(width.W))
  })

  private val sourceValue = RegInit(0.U(width.W))
  private val request = RegInit(false.B)
  private val acknowledge = Wire(Bool())
  private val acknowledgeSync = RegNext(RegNext(acknowledge, false.B), false.B)
  when(request === acknowledgeSync && io.in =/= sourceValue) {
    sourceValue := io.in
    request := ~request
  }

  // The source value remains stable until the request has crossed and returned.
  io.out := withClockAndReset(io.destinationClock, reset) {
    val requestSync = RegNext(RegNext(request, false.B), false.B)
    val requestSeen = RegInit(false.B)
    val value = RegInit(0.U(width.W))
    when(requestSync =/= requestSeen) {
      value := sourceValue
      requestSeen := requestSync
    }
    acknowledge := requestSeen
    value
  }
}

class DifftestMemCtrl(
  axiType: AXI4Bundle,
  hostAxisWidth: Int,
  baseAddr: BigInt,
) extends Module {
  private val addrWidth = axiType.addrWidth
  private val dataWidth = axiType.dataWidth
  private val idWidth = axiType.idWidth
  private val userWidth = axiType.userWidth
  private val beatBytes = dataWidth / 8
  require(isPow2(beatBytes), s"AXI data width must be power-of-two bytes, got $dataWidth bits")
  require(dataWidth % 64 == 0, s"AXI data width must be 64-bit aligned, got $dataWidth bits")
  require(4096 % beatBytes == 0 && beatBytes <= 4096, s"AXI beatBytes $beatBytes must divide 4096")
  require(baseAddr % beatBytes == 0, s"Base address 0x${baseAddr.toString(16)} must be $beatBytes-byte aligned")
  private val wordsPerBeat = dataWidth / 64
  private val beatShift = log2Ceil(beatBytes)
  private val beatsPer4KB = 4096 / beatBytes
  private val maxBurstBeats = beatsPer4KB.min(256)

  val io = IO(new Bundle {
    val ctrl = Flipped(new HostMemCtrlIO)
    val cpuClock = Input(Clock())
    val hostClock = Input(Clock())
    val h2c = Flipped(new AXI4Stream(hostAxisWidth))
    val cpu = Flipped(new AXI4Bundle(addrWidth, dataWidth, idWidth, userWidth))
    val mem = new AXI4Bundle(addrWidth, dataWidth, idWidth, userWidth)
  })

  import MemInitState._

  private val state = RegInit(sIdle)
  private val addr = RegInit(0.U(addrWidth.W))
  private val beatsLeft = RegInit(0.U((addrWidth + 1).W))
  private val burstBeats = Reg(UInt(9.W))
  private val beat = Reg(UInt(9.W))
  private val lfsr = RegInit(0.U(64.W))
  private val initBytesWidth = (addrWidth + 21).max(64)
  private val initSizeMB = Wire(UInt(initBytesWidth.W))
  initSizeMB := io.ctrl.ramSizeMB
  private val initBytes = (initSizeMB << 20)(initBytesWidth - 1, 0)
  private val maxInitBytes =
    if (baseAddr >= (BigInt(1) << addrWidth)) BigInt(0) else (BigInt(1) << addrWidth) - baseAddr
  private val initRangeError = io.ctrl.ramSizeMB =/= 0.U && initBytes > maxInitBytes.U(initBytesWidth.W)
  private val randomData = VecInit(lfsrWords(lfsr, wordsPerBeat)).asUInt
  private val nextState = stepLFSR(lfsr, wordsPerBeat)
  private val memDone = state === sDone
  private val memInitAxi = Wire(new AXI4Bundle(addrWidth, dataWidth, idWidth, userWidth))
  private val h2c = Module(new H2CAXIs2Mem(hostAxisWidth, addrWidth, dataWidth, idWidth, userWidth, baseAddr))
  private val cpuDelayConfig = Module(new StableUIntCDC(32))
  cpuDelayConfig.io.destinationClock := io.cpuClock
  cpuDelayConfig.io.in := io.ctrl.cpuAXIDelay
  // The CPU clock can be gated independently, so delay state must follow the AXI channel clock.
  private val cpuDelay = withClockAndReset(io.cpuClock, reset) {
    Module(new AXI4DynamicDelayer(axiType))
  }

  // Hold the mux through the CPU clock domain's drain acknowledgement. Even a short
  // enable request must be acknowledged before starting the return handshake.
  private val cpuReq = RegInit(false.B)
  private val cpuAck = Wire(Bool())
  private val cpuAckSync = RegNext(RegNext(cpuAck, false.B), false.B)
  private val memSrcCPU = cpuReq || cpuAckSync
  private val initBusy = state === sAddr || state === sData || state === sResp
  private val memSrcInit = initBusy || (!memSrcCPU && !h2c.io.busy && io.ctrl.memInit)
  private val memSrcH2C = h2c.io.busy || (!memSrcCPU && !memSrcInit && io.ctrl.memH2C)
  when(cpuReq === cpuAckSync) {
    cpuReq := io.ctrl.memCPU && !io.ctrl.memInit && !io.ctrl.memH2C && !initBusy && !h2c.io.busy
  }

  h2c.io.hostClock := io.hostClock
  h2c.io.enable := memSrcH2C
  h2c.io.sparse := io.ctrl.memH2CSparse
  h2c.io.sizeMB := io.ctrl.h2cSizeMB
  h2c.io.ramSizeMB := io.ctrl.ramSizeMB
  h2c.io.axis <> io.h2c
  cpuDelay.io.delayCycles := cpuDelayConfig.io.out
  withClockAndReset(io.cpuClock, reset) {
    // Count at the CPU boundary so the independent delay queues are included.
    val admit = RegNext(RegNext(cpuReq, false.B), false.B)
    def outstanding(issue: Bool, complete: Bool): UInt = {
      val count = RegInit(0.U(8.W))
      when(issue =/= complete) {
        count := Mux(issue, count + 1.U, count - 1.U)
      }
      assert(!complete || count =/= 0.U)
      count
    }
    val writes = outstanding(io.cpu.aw.fire, io.cpu.b.fire)
    val pendingW = outstanding(io.cpu.aw.fire, io.cpu.w.fire && io.cpu.w.bits.last)
    val reads = outstanding(io.cpu.ar.fire, io.cpu.r.fire && io.cpu.r.bits.last)
    cpuAck := RegNext(admit || writes.orR || pendingW.orR || reads.orR, false.B)
    cpuDelay.io.enable := admit || cpuAck

    // Do not admit an orphan W burst. After admission stops, only W beats
    // belonging to previously accepted addresses can still enter the delayer.
    def gate[T <: Data](src: DecoupledIO[T], dst: DecoupledIO[T], allow: Bool): Unit = {
      dst.bits := src.bits
      dst.valid := src.valid && allow
      src.ready := dst.ready && allow
    }
    gate(io.cpu.aw, cpuDelay.io.in.aw, admit && !writes.andR)
    gate(io.cpu.ar, cpuDelay.io.in.ar, admit && !reads.andR)
    gate(io.cpu.w, cpuDelay.io.in.w, pendingW.orR)
    io.cpu.r <> Queue(cpuDelay.io.in.r, entries = 2, pipe = false, flow = false)
    io.cpu.b <> Queue(cpuDelay.io.in.b, entries = 2, pipe = false, flow = false)
  }

  io.ctrl.memStatus := MuxCase(
    0.U(2.W),
    Seq(
      (memSrcCPU || initBusy || h2c.io.busy) -> 1.U(2.W),
      (io.ctrl.memInit && initRangeError) -> 3.U(2.W),
      (io.ctrl.memInit && memDone) -> 2.U(2.W),
      (io.ctrl.memH2C && h2c.io.error) -> 3.U(2.W),
      (io.ctrl.memH2C && h2c.io.done) -> 2.U(2.W),
    ),
  )

  memInitAxi.aw.valid := state === sAddr
  memInitAxi.aw.bits := 0.U.asTypeOf(memInitAxi.aw.bits)
  memInitAxi.aw.bits.addr := addr
  memInitAxi.aw.bits.len := burstBeats(7, 0) - 1.U
  memInitAxi.aw.bits.size := log2Ceil(beatBytes).U
  memInitAxi.aw.bits.burst := 1.U

  memInitAxi.w.valid := state === sData
  memInitAxi.w.bits.data := Mux(io.ctrl.seed === 0.U, 0.U, randomData)
  memInitAxi.w.bits.strb := Fill(beatBytes, 1.U(1.W))
  memInitAxi.w.bits.last := beat === burstBeats - 1.U

  memInitAxi.b.ready := state === sResp
  memInitAxi.ar.valid := false.B
  memInitAxi.ar.bits := 0.U.asTypeOf(memInitAxi.ar.bits)
  memInitAxi.r.ready := false.B

  connectMux(Seq(cpuDelay.io.out -> memSrcCPU, h2c.io.axi -> memSrcH2C, memInitAxi -> memSrcInit))

  switch(state) {
    is(sIdle) {
      when(memSrcInit && io.ctrl.ramSizeMB =/= 0.U && !initRangeError) {
        val seedState = nextLFSR(Cat(0.U(32.W), io.ctrl.seed))
        val initFirstWord = Mux(io.ctrl.seed === 0.U, 0.U, seedState)
        addr := baseAddr.U
        beatsLeft := (io.ctrl.ramSizeMB << (20 - log2Ceil(beatBytes))).asUInt
        lfsr := seedState
        printf(
          p"[FPGA_SIM] Memory random init with seed = ${io.ctrl.seed}, first word = 0x${Hexadecimal(initFirstWord)}\n"
        )
        state := sSetup
      }
    }
    is(sSetup) {
      val beatsTo4KB =
        if (beatsPer4KB == 1) 1.U(10.W)
        else beatsPer4KB.U(10.W) - addr(11, beatShift)
      val maxThisBurst = Mux(beatsTo4KB < maxBurstBeats.U(10.W), beatsTo4KB(8, 0), maxBurstBeats.U(9.W))
      burstBeats := Mux(beatsLeft > maxThisBurst, maxThisBurst, beatsLeft(8, 0))
      beat := 0.U
      state := Mux(!memSrcInit, sIdle, Mux(beatsLeft === 0.U, sDone, sAddr))
    }
    is(sAddr) {
      when(memInitAxi.aw.fire) {
        state := sData
      }
    }
    is(sData) {
      when(memInitAxi.w.fire) {
        beat := beat + 1.U
        lfsr := nextState
        when(memInitAxi.w.bits.last) {
          state := sResp
        }
      }
    }
    is(sResp) {
      when(memInitAxi.b.fire) {
        val clearedBeats = burstBeats.asTypeOf(beatsLeft)
        beatsLeft := beatsLeft - clearedBeats
        addr := addr + (burstBeats << log2Ceil(beatBytes)).asUInt
        state := Mux(beatsLeft === clearedBeats, sDone, sSetup)
      }
    }
    is(sDone) {
      when(!io.ctrl.memInit) {
        state := sIdle
      }
    }
  }

  private def nextLFSR(state: UInt): UInt = {
    val bit = state(0) ^ state(1) ^ state(3) ^ state(4)
    val next = Cat(bit, state(state.getWidth - 1, 1))
    Mux(next === 0.U, 1.U, next)
  }

  private def lfsrWords(state: UInt, n: Int): Seq[UInt] =
    Seq.iterate(state, n)(nextLFSR)

  private def stepLFSR(state: UInt, n: Int): UInt =
    (0 until n).foldLeft(state) { case (s, _) => nextLFSR(s) }

  private def connectMux(vAxis: Seq[(AXI4Bundle, Bool)]): Unit = {
    require(vAxis.nonEmpty)
    Seq("aw", "w", "ar").foreach { name =>
      val out = io.mem.elements(name).asInstanceOf[ReadyValidIO[Data]]
      val in = vAxis.map { case (axis, valid) =>
        axis.elements(name).asInstanceOf[ReadyValidIO[Data]] -> valid
      }
      out.valid := in.map { case (port, valid) => port.valid && valid }.reduce(_ || _)
      out.bits := Mux1H(in.map { case (port, valid) => valid -> port.bits.asUInt }).asTypeOf(out.bits)
      in.foreach { case (port, valid) =>
        port.ready := out.ready && valid
      }
    }
    Seq("b", "r").foreach { name =>
      val in = io.mem.elements(name).asInstanceOf[ReadyValidIO[Data]]
      val out = vAxis.map { case (axis, valid) =>
        axis.elements(name).asInstanceOf[ReadyValidIO[Data]] -> valid
      }
      out.foreach { case (port, valid) =>
        port.valid := in.valid && valid
        port.bits := in.bits.asUInt.asTypeOf(port.bits)
      }
      in.ready := Mux1H(out.map { case (port, valid) => valid -> port.ready })
    }
  }
}

object DifftestMemCtrl {
  def exposeIO(cpu: Record, mem: Record, name: String = "bore_"): DifftestMemIO = {
    val cpuPort = IO(AXI4Bundle.typeOf(cpu)).suggestName(s"${name}CpuAXI")
    AXI4Bundle.connectRecord(cpuPort, cpu)
    val memPort = IO(Flipped(AXI4Bundle.typeOf(mem))).suggestName(s"${name}MemAXI")
    AXI4Bundle.connectRecord(mem, memPort)
    DifftestMemIO(cpuPort, Some(memPort))
  }
}
