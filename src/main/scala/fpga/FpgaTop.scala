/***************************************************************************************
 * Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
 * Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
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
import chisel3.experimental.dataview._
import difftest.{DifftestFpgaIO, DifftestTopIO, HasDiffTestInterfaces, SimTop}
import difftest.common._

/** Standardized FPGA board-facing top module around `SimTop` (DiffTest) or the CPU DUT directly (`NO_DIFF`). */
class FpgaTop[T <: RawModule with HasDiffTestInterfaces](
  cpuGen: => T,
  modPrefix: Option[String] = None,
  withDiffTest: Boolean = true,
  boardParams: FpgaBoardParams = FpgaBoardParams(),
) extends RawModule {
  val board = IO(new FpgaBoardIO)
  val diff = Option.when(withDiffTest)(IO(new FpgaDiffIO).suggestName("diff"))

  private def requireFpgaCfg(cpuName: String, cfg: Option[DifftestFpgaIO], unhandled: Seq[String]): DifftestFpgaIO = {
    val fpgaCfg = cfg.getOrElse {
      throw new IllegalArgumentException(s"FpgaTop requires $cpuName to override difftestFpgaIO")
    }
    require(
      unhandled.isEmpty,
      s"Unhandled FPGA DUT ports on $cpuName: ${unhandled.mkString(", ")}. " +
        "Bind them in difftestFpgaIO or list them in unusedPorts/tieOff.",
    )
    fpgaCfg
  }

  private def tieOffSimTopIO(io: DifftestTopIO): Unit = {
    io.perfCtrl.clean := false.B
    io.perfCtrl.dump := false.B
    io.logCtrl.begin := 0.U
    io.logCtrl.end := 0.U
    io.logCtrl.level := 0.U
    io.uart.in.ch := 0.U
  }

  private val (memSrc, memDataWidth, dmaDataWidth, bindSoc): (Record, Int, Int, FpgaSocIO => Unit) = diff match {
    case Some(d) =>
      val ctrl = Module(new DifftestFpgaCtrl)
      ctrl.suggestName("u_difftest_ctrl")
      ctrl.io.board <> board
      ctrl.io.pcie_clk := d.pcie_clk
      ctrl.io.stream_gate_en := d.stream_gate_en
      d.clock_gate_en := ctrl.io.clock_gate_en
      d.pcie_cpu_rstn := ctrl.io.pcie_cpu_rstn
      d.pcie_stream_en := ctrl.io.pcie_stream_en

      val sim = withClockAndReset(ctrl.io.board.soc_clk, (!ctrl.io.cpu_rstn_out).asBool) {
        Module(new SimTop(cpuGen, modPrefix, Some(boardParams)))
      }
      val fpgaCfg = requireFpgaCfg(sim.cpuName, sim.fpgaConfig, sim.unhandledFpgaDutPorts)
      sim.suggestName(fpgaCfg.simTopInstName)
      tieOffSimTopIO(sim.difftest)

      val host = sim.hostPorts
      host.refClock.foreach(_ := d.ref_clk)
      host.refReset.get := !d.ref_rstn
      host.pcieClock.get := d.pcie_clk

      val hostCtrl = host.hostCtrl.getOrElse(
        throw new IllegalArgumentException("FpgaTop(withDiffTest = true) requires FPGA DiffTest config ('F')")
      )
      ctrl.io.sim_clock_en := host.clockEnable.getOrElse(true.B)
      ctrl.io.host_reset := hostCtrl.reset
      ctrl.io.host_diff_en := hostCtrl.diffEnable
      d.ila_trigger := hostCtrl.ilaTrigger

      val simToHost = host.toHostAxis.get.viewAs[AXI4Stream]
      val extToHost = d.to_host_axis.viewAs[AXI4Stream]
      extToHost.valid := simToHost.valid && ctrl.io.c2h_gate
      extToHost.bits := simToHost.bits
      simToHost.ready := extToHost.ready && ctrl.io.c2h_gate

      host.fromHostAxis.get.viewAs[AXI4Stream] <> d.from_host_axis.viewAs[AXI4Stream]
      host.cfgAxilite.get.viewAs[AXI4LiteBundle] <> d.cfg_axilite.viewAs[AXI4LiteBundle]

      sim.fpgaRtcClock.foreach(_ := ctrl.io.rtc_clk_out)
      val simSoc = sim.fpgaSoc.get
      val simMem = host.mem.getOrElse(
        throw new IllegalArgumentException(s"FpgaTop requires ${sim.cpuName} to provide external difftestMemIO")
      )
      (simMem, simMem.dataWidth, simSoc.dmaDataWidth, (s: FpgaSocIO) => simSoc <> s)

    case None =>
      board.soc_clk := board.cpu_clk
      board.sys_rstn_out := board.sys_rstn
      val rstSync = Module(new DifftestRstSync)
      rstSync.suggestName("inter_soc_rstn_sync")
      rstSync.clk := board.cpu_clk
      rstSync.async_in := board.cpu_rstn
      board.soc_rstn := rstSync.sync_out

      val cpu = Module(cpuGen)
      val cpuName = cpu.cpuName.getOrElse(cpu.getClass.getName.split("\\.").last)
      val fpgaCfg = requireFpgaCfg(cpuName, cpu.difftestFpgaIO, cpu.dutIOs(fpgaWrapped = true).map(_._1))
      cpu.suggestName(fpgaCfg.simTopInstName)
      cpu.dutClock := board.cpu_clk
      cpu.dutReset := (!board.cpu_rstn).asTypeOf(cpu.dutReset)

      val dummyDifftest = Wire(new DifftestTopIO)
      dummyDifftest.exit := 0.U
      dummyDifftest.step := 0.U
      dummyDifftest.uart := DontCare
      tieOffSimTopIO(dummyDifftest)
      cpu.connectTopIOs(dummyDifftest)
      fpgaCfg.rtcClock.foreach(_ := board.rtc_clk)

      val cpuMem = cpu.difftestMemIO
        .getOrElse(throw new IllegalArgumentException(s"FpgaTop requires $cpuName to provide difftestMemIO"))
        .cpu
      val mWidth = AXI4Bundle.typeOf(cpuMem).dataWidth
      val dWidth = fpgaCfg.dma.map(AXI4Bundle.typeOf(_).dataWidth).getOrElse(mWidth)
      (cpuMem, mWidth, dWidth, (s: FpgaSocIO) => fpgaCfg.connectSoc(s))
  }

  val mem = IO(new VerilogAXI4Record(boardParams.memAddrWidth, memDataWidth, boardParams.memIdWidth, 0))
  AXI4Bundle.connectRecord(mem, memSrc)

  val soc = IO(new FpgaSocIO(dmaDataWidth, boardParams))
  bindSoc(soc)
}
