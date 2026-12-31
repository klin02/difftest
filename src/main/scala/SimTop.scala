/***************************************************************************************
 * Copyright (c) 2020-2025 Institute of Computing Technology, Chinese Academy of Sciences
 * Copyright (c) 2025 Beijing Institute of Open Source Chip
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

package difftest

import chisel3._
import chisel3.experimental.prefix
import chisel3.experimental.dataview._
import chisel3.reflect.DataMirror
import difftest.common._
import difftest.fpga.{
  DifftestMemCtrl,
  FpgaBoardParams,
  FpgaJTAGIO,
  FpgaSocIO,
  HostEndpoint,
  XDMAConfigBar,
  XDMAHostCtrlIO,
}
import difftest.gateway.Gateway

class DifftestTopIO extends Bundle {
  val exit = Output(UInt(64.W))
  val step = Output(UInt(64.W))
  val perfCtrl = new PerfCtrlIO
  val logCtrl = new LogCtrlIO
  val uart = new UARTIO
}

class PerfCtrlIO extends Bundle {
  val clean = Input(Bool())
  val dump = Input(Bool())
}

class LogCtrlIO extends Bundle {
  val begin = Input(UInt(64.W))
  val end = Input(UInt(64.W))
  val level = Input(UInt(64.W))

  def enable(timer: UInt): Bool = {
    val en = WireInit(false.B)
    en := timer >= begin && timer < end
    en
  }
}

// UART IO: input/output through the simulation framework
class UARTIO extends Bundle {
  val out = new Bundle {
    val valid = Output(Bool())
    val ch = Output(UInt(8.W))
  }
  val in = new Bundle {
    val valid = Output(Bool())
    val ch = Input(UInt(8.W))
  }
}

case class DifftestMemIO(cpu: Record, mem: Option[Record] = None)

case class DifftestJTAGIO(
  tck: Clock,
  tms: Bool,
  tdi: Bool,
  tdoData: Bool,
  tdoDriven: Bool,
  reset: Reset,
  mfrId: Option[UInt] = None,
  partNumber: Option[UInt] = None,
  version: Option[UInt] = None,
  mfrIdVal: BigInt = 0x11,
  partNumberVal: BigInt = 0x16,
  versionVal: BigInt = 0x4,
) {
  def ports: Seq[Data] =
    Seq[Data](tck, tms, tdi, tdoData, tdoDriven, reset) ++ mfrId.toSeq ++ partNumber.toSeq ++ version.toSeq

  private[difftest] def connect(ext: FpgaJTAGIO): Unit = {
    tck := ext.tck
    tms := ext.tms
    tdi := ext.tdi
    ext.tdo_data := tdoData
    ext.tdo_driven := tdoDriven
    reset := ext.reset.asTypeOf(reset)
    mfrId.foreach(_ := mfrIdVal.U)
    partNumber.foreach(_ := partNumberVal.U)
    version.foreach(_ := versionVal.U)
  }
}

case class DifftestFpgaIO(
  peri: Option[Record] = None,
  dma: Option[Record] = None,
  extIntrs: Option[UInt] = None,
  rtcClock: Option[Clock] = None,
  jtag: Option[DifftestJTAGIO] = None,
  memBaseAddr: BigInt = 0x80000000L,
  simTopInstName: String = "u_SimTop",
  unusedPorts: Seq[Data] = Seq.empty,
  tieOff: () => Unit = () => {},
) {
  def handledPorts: Seq[Data] =
    peri.toSeq ++ dma.toSeq ++ extIntrs.toSeq ++ rtcClock.toSeq ++ jtag.toSeq.flatMap(_.ports) ++ unusedPorts

  private[difftest] def connectSoc(soc: FpgaSocIO): Unit = {
    peri match {
      case Some(p) => AXI4Bundle.connectRecord(soc.peri, p)
      case None =>
        val w = Wire(AXI4Bundle.typeOf(soc.peri))
        AXI4Bundle.tieOffSlave(w)
        soc.peri.viewAs[AXI4Bundle] <> w
    }
    dma match {
      case Some(d) => AXI4Bundle.connectRecord(d, soc.dma)
      case None    => AXI4Bundle.tieOffMaster(soc.dma)
    }
    extIntrs.foreach { intrs =>
      val w = intrs.getWidth
      val extW = soc.ext_intrs.getWidth
      intrs := (if (w <= extW) soc.ext_intrs(w - 1, 0) else soc.ext_intrs.pad(w))
    }
    jtag match {
      case Some(j) => j.connect(soc.jtag)
      case None =>
        soc.jtag.tdo_data := false.B
        soc.jtag.tdo_driven := false.B
    }
    tieOff()
  }
}

private[difftest] case class SimTopHostPorts(
  refClock: Option[Clock] = None,
  refReset: Option[Bool] = None,
  pcieClock: Option[Clock] = None,
  toHostAxis: Option[VerilogAXI4StreamRecord] = None,
  fromHostAxis: Option[VerilogAXI4StreamRecord] = None,
  cfgAxilite: Option[VerilogAXI4LiteRecord] = None,
  hostCtrl: Option[XDMAHostCtrlIO] = None,
  mem: Option[VerilogAXI4Record] = None,
  clockEnable: Option[Bool] = None,
)

trait HasDiffTestInterfaces extends ImplicitClock with ImplicitReset { this: RawModule =>
  def cpuName: Option[String] = None

  private[difftest] def dutClock = implicitClock
  private[difftest] def dutReset = implicitReset
  private[difftest] def dutIOs(fpgaWrapped: Boolean = false): Seq[(String, Data)] = {
    val memPorts = difftestMemIO.toSeq.flatMap { memIO =>
      memIO.cpu +: memIO.mem.toSeq
    }
    val fpgaPorts = if (fpgaWrapped) difftestFpgaIO.toSeq.flatMap(_.handledPorts) else Seq.empty
    def memPortFilter(data: Data): Boolean = memPorts.contains(data) && (fpgaWrapped || DifftestModule.isFPGA)
    def fpgaPortFilter(data: Data): Boolean = fpgaPorts.contains(data)
    def portFilter(port: (String, Data)): Boolean = {
      memPortFilter(port._2) ||
      fpgaPortFilter(port._2) ||
      port._1.contains("bore") || // Internal port created by BoringUtils, connected to difftest only
      (port._2 match {
        case u: UARTIO => true // UART port for simulation framework, connected to difftest only
        case b: Bundle => b.elements.toSeq.exists(portFilter)
        case other     => Seq(dutClock, dutReset).contains(other)
      })
    }
    def portCollect(ports: Seq[(String, Data)]): Seq[(String, Data)] = {
      ports.filterNot(portFilter) ++
        ports.filter(portFilter).flatMap { case (root, data) =>
          if (memPortFilter(data) || fpgaPortFilter(data)) {
            Seq.empty
          } else
            data match {
              case u: UARTIO => Seq.empty
              case b: Bundle => portCollect(b.elements.toSeq.map { case (n, d) => (s"${root}_${n}", d) })
              case _         => Seq.empty
            }
        }
    }
    portCollect(DataMirror.modulePorts(this))
  }

  def connectTopIOs(difftest: DifftestTopIO): Unit = {}
  def difftestMemIO: Option[DifftestMemIO] = None
  def difftestFpgaIO: Option[DifftestFpgaIO] = None
}

// Top-level module for DiffTest simulation. Will be created by DifftestModule.top
class SimTop[T <: RawModule with HasDiffTestInterfaces](
  cpuGen: => T,
  modPrefix: Option[String],
  fpgaBoardParams: Option[FpgaBoardParams] = None,
) extends Module {
  override def desiredName: String = modPrefix.getOrElse("") + super.desiredName
  val cpu = Module(cpuGen)
  cpu.dutClock := clock

  val cpuName = cpu.cpuName.getOrElse(cpu.getClass.getName.split("\\.").last)
  val fpgaHostReset = WireInit(false.B)
  val fpgaDiffEnable = WireInit(true.B)
  val gateway = withReset(reset.asBool || fpgaHostReset) {
    DifftestModule.collect(cpuName)
  }

  // IO: difftest_*
  val difftest = IO(new DifftestTopIO)

  difftest.exit := gateway.exit.getOrElse(0.U)
  difftest.step := gateway.step.getOrElse(0.U)
  difftest.uart := DontCare

  private[difftest] val fpgaConfig: Option[DifftestFpgaIO] = cpu.difftestFpgaIO

  private[difftest] val hostPorts: SimTopHostPorts = prefix("difftest") {
    // Required signals for LogPerfControl
    val timer = RegInit(0.U(64.W))
    timer := timer + 1.U
    dontTouch(timer)

    val log_enable = difftest.logCtrl.enable(timer)
    dontTouch(log_enable)

    val ref_clock = Option.when(gateway.refClock.isDefined)(IO(Input(Clock())).suggestName("ref_clock"))
    gateway.refClock.foreach(_ := ref_clock.get)

    // IO: difftest_fpga_*
    val fpgaPorts = gateway.fpgaIO.map { fpgaIO =>
      val ref_reset = IO(Input(Bool())).suggestName("ref_reset")
      val cfgResetReq = WireInit(false.B)
      val cfgReset = withClockAndReset(ref_clock.get, ref_reset) {
        val cnt = RegInit(0.U(4.W))
        when(cfgResetReq && cnt === 0.U) {
          cnt := 10.U
        }.elsewhen(cnt =/= 0.U) {
          cnt := cnt - 1.U
        }
        cnt =/= 0.U
      }
      withClockAndReset(ref_clock.get, ref_reset || cfgReset) {
        val cfg = Module(new XDMAConfigBar)
        cfgResetReq := cfg.io.cfgReset
        val ctrl = cfg.io.hostCtrl
        val host = Module(new HostEndpoint(fpgaIO.bits.getWidth, Gateway.hostAxisWidth))

        host.io.difftest.valid := fpgaIO.valid && ctrl.diffEnable
        host.io.difftest.bits := fpgaIO.bits
        fpgaIO.ready := Mux(ctrl.diffEnable, host.io.difftest.ready, true.B)
        val pcie_clock = IO(Input(Clock()))
        host.io.pcie_clock := pcie_clock

        val toHost = host.io.to_host_axis
        val to_host_axis = IO(VerilogAXI4StreamRecord.typeOf(toHost))
        to_host_axis.viewAs[AXI4Stream] <> toHost

        val from_host_axis = IO(Flipped(new VerilogAXI4StreamRecord(Gateway.hostAxisWidth)))

        val cfg_axilite = IO(Flipped(new VerilogAXI4LiteRecord(32, 32)))
        cfg.io.axilite <> cfg_axilite.viewAs[AXI4LiteBundle]

        val hostCtrl = IO(Output(new XDMAHostCtrlIO))
        hostCtrl := ctrl
        fpgaHostReset := ctrl.reset
        fpgaDiffEnable := ctrl.diffEnable
        gateway.fpgaSquashEnable.foreach(_ := ctrl.enableSquash)
        gateway.fpgaSquashMaxFused.foreach(_ := ctrl.squashMaxFused)
        gateway.fpgaIlaBase.foreach(_ := cfg.io.ilaBase)
        gateway.fpgaIlaSize.foreach(_ := Mux(ctrl.diffEnable, cfg.io.ilaSize, 0.U))

        cfg.io.memCtrl.memStatus := 0.U
        from_host_axis.viewAs[AXI4Stream].ready := false.B
        val memBaseAddr: BigInt = fpgaConfig.map(_.memBaseAddr).getOrElse(BigInt(0x80000000L))
        val memIO = cpu.difftestMemIO.flatMap { case DifftestMemIO(cpuRecord, memRecord) =>
          val cpuAxi = Wire(AXI4Bundle.typeOf(cpuRecord))
          AXI4Bundle.connectRecord(cpuAxi, cpuRecord)
          val memCtrl = Module(new DifftestMemCtrl(cpuAxi.cloneType, Gateway.hostAxisWidth, baseAddr = memBaseAddr))
          memCtrl.io.ctrl <> cfg.io.memCtrl
          memCtrl.io.cpu_clock := clock
          memCtrl.io.pcie_clock := pcie_clock
          memCtrl.io.h2c <> from_host_axis.viewAs[AXI4Stream]
          memCtrl.io.cpu <> cpuAxi
          memRecord match {
            case Some(record) =>
              AXI4Bundle.connectRecord(record, memCtrl.io.mem)
              None
            case None =>
              val mem = IO(VerilogAXI4Record.typeOf(cpuAxi)).suggestName("mem")
              mem.viewAs[AXI4Bundle] <> memCtrl.io.mem
              Some(mem)
          }
        }
        SimTopHostPorts(
          refClock = ref_clock,
          refReset = Some(ref_reset),
          pcieClock = Some(pcie_clock),
          toHostAxis = Some(to_host_axis),
          fromHostAxis = Some(from_host_axis),
          cfgAxilite = Some(cfg_axilite),
          hostCtrl = Some(hostCtrl),
          mem = memIO,
        )
      }
    }
      .getOrElse(SimTopHostPorts(refClock = ref_clock))

    val clkEn = gateway.clockEnable.map { clockEnable =>
      val clock_enable = IO(Output(Bool())).suggestName("clock_enable")
      clock_enable := clockEnable || fpgaHostReset || !fpgaDiffEnable
      clock_enable
    }
    fpgaPorts.copy(clockEnable = clkEn)
  }

  cpu.dutReset := (reset.asBool || fpgaHostReset).asTypeOf(cpu.dutReset)
  cpu.connectTopIOs(difftest)

  private[difftest] val fpgaSoc: Option[FpgaSocIO] =
    for {
      params <- fpgaBoardParams if DifftestModule.isFPGA
      fpga <- fpgaConfig
    } yield {
      val dmaWidth = fpga.dma
        .map(AXI4Bundle.typeOf(_).dataWidth)
        .orElse(cpu.difftestMemIO.map(m => AXI4Bundle.typeOf(m.cpu).dataWidth))
        .getOrElse(64)
      val soc = IO(new FpgaSocIO(dmaWidth, params)).suggestName("fpga_soc")
      fpga.connectSoc(soc)
      soc
    }

  private[difftest] val fpgaRtcClock: Option[Clock] =
    for {
      _ <- fpgaBoardParams if DifftestModule.isFPGA
      fpga <- fpgaConfig
      rtc <- fpga.rtcClock
    } yield {
      val clk = IO(Input(Clock())).suggestName("fpga_rtc_clock")
      rtc := clk
      clk
    }

  private val remainingDutIOs = cpu.dutIOs(fpgaBoardParams.isDefined)
  private[difftest] val unhandledFpgaDutPorts: Seq[String] = remainingDutIOs.map(_._1)
  remainingDutIOs.foreach { case (name, gen) =>
    val io = IO(chiselTypeOf(gen)).suggestName(name)
    dontTouch(gen)
    io <> gen
  }

  // There should not be anymore IOs
  require(DifftestWiring.isEmpty, s"pending wires left: ${DifftestWiring.getPending}")
}
