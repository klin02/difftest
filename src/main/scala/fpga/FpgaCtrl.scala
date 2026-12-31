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
import chisel3.experimental.ExtModule
import difftest.common.{VerilogAXI4LiteRecord, VerilogAXI4Record, VerilogAXI4StreamRecord}
import difftest.gateway.Gateway

case class FpgaBoardParams(
  memAddrWidth: Int = 36,
  memIdWidth: Int = 14,
  periAddrWidth: Int = 31,
  periDataWidth: Int = 64,
  periIdWidth: Int = 2,
  dmaAddrWidth: Int = 36,
  dmaIdWidth: Int = 14,
  extIntrWidth: Int = 64,
)

class FpgaBoardIO extends Bundle {
  val cpu_clk = Input(Clock())
  val rtc_clk = Input(Clock())
  val sys_rstn = Input(Bool())
  val cpu_rstn = Input(Bool())
  val soc_clk = Output(Clock())
  val soc_rstn = Output(Bool())
  val sys_rstn_out = Output(Bool())
}

class FpgaJTAGIO extends Bundle {
  val tck = Input(Clock())
  val tms = Input(Bool())
  val tdi = Input(Bool())
  val tdo_data = Output(Bool())
  val tdo_driven = Output(Bool())
  val reset = Input(Bool())
}

class FpgaSocIO(val dmaDataWidth: Int, val params: FpgaBoardParams = FpgaBoardParams()) extends Bundle {
  val peri = new VerilogAXI4Record(params.periAddrWidth, params.periDataWidth, params.periIdWidth, 0)
  val dma = Flipped(new VerilogAXI4Record(params.dmaAddrWidth, dmaDataWidth, params.dmaIdWidth, 0))
  val ext_intrs = Input(UInt(params.extIntrWidth.W))
  val jtag = new FpgaJTAGIO
}

class FpgaDiffIO(axisWidth: Int = Gateway.hostAxisWidth) extends Bundle {
  val ref_clk = Input(Clock())
  val ref_rstn = Input(Bool())
  val pcie_clk = Input(Clock())
  val stream_gate_en = Input(Bool())
  val clock_gate_en = Output(Bool())
  val pcie_cpu_rstn = Output(Bool())
  val pcie_stream_en = Output(Bool())
  val ila_trigger = Output(Bool())
  val to_host_axis = new VerilogAXI4StreamRecord(axisWidth)
  val from_host_axis = Flipped(new VerilogAXI4StreamRecord(axisWidth))
  val cfg_axilite = Flipped(new VerilogAXI4LiteRecord(32, 32))
}

class DifftestClockGate extends ExtModule {
  val CK = IO(Input(Clock()))
  val E = IO(Input(Bool()))
  val Q = IO(Output(Clock()))
}

class DifftestRstSync(syncStages: Int = 3, pipelineStages: Int = 1, init: Int = 0)
  extends ExtModule(Map("SYNC_STAGES" -> syncStages, "PIPELINE_STAGES" -> pipelineStages, "INIT" -> init)) {
  val clk = IO(Input(Clock()))
  val async_in = IO(Input(Bool()))
  val sync_out = IO(Output(Bool()))
}

/** FPGA DiffTest runtime control plane (clock gating, reset sync, PCIe startup wait, C2H stream gating). */
class DifftestFpgaCtrl(startupWaitBits: Int = 20) extends RawModule {
  val io = IO(new Bundle {
    val board = new FpgaBoardIO
    val pcie_clk = Input(Clock())
    val stream_gate_en = Input(Bool())
    val sim_clock_en = Input(Bool())
    val host_reset = Input(Bool())
    val host_diff_en = Input(Bool())
    val rtc_clk_out = Output(Clock())
    val cpu_rstn_out = Output(Bool())
    val clock_gate_en = Output(Bool())
    val pcie_cpu_rstn = Output(Bool())
    val pcie_stream_en = Output(Bool())
    val c2h_gate = Output(Bool())
  })

  io.board.sys_rstn_out := io.board.sys_rstn && !io.host_reset
  io.cpu_rstn_out := io.board.cpu_rstn && !io.host_reset
  io.clock_gate_en := io.sim_clock_en || !io.host_diff_en || !io.board.sys_rstn_out || !io.cpu_rstn_out

  val SOC_CLK_CTRL = Module(new DifftestClockGate)
  SOC_CLK_CTRL.CK := io.board.cpu_clk
  SOC_CLK_CTRL.E := io.clock_gate_en
  io.board.soc_clk := SOC_CLK_CTRL.Q

  val RTC_CLK_CTRL = Module(new DifftestClockGate)
  RTC_CLK_CTRL.CK := io.board.rtc_clk
  RTC_CLK_CTRL.E := io.clock_gate_en
  io.rtc_clk_out := RTC_CLK_CTRL.Q

  val inter_soc_rstn_sync = Module(new DifftestRstSync)
  inter_soc_rstn_sync.clk := io.board.soc_clk
  inter_soc_rstn_sync.async_in := io.cpu_rstn_out
  io.board.soc_rstn := inter_soc_rstn_sync.sync_out

  val difftest_cpu_rstn_pcie_sync = Module(new DifftestRstSync)
  difftest_cpu_rstn_pcie_sync.clk := io.pcie_clk
  difftest_cpu_rstn_pcie_sync.async_in := io.cpu_rstn_out
  io.pcie_cpu_rstn := difftest_cpu_rstn_pcie_sync.sync_out

  val difftest_host_enable_pcie_sync = Module(new DifftestRstSync)
  difftest_host_enable_pcie_sync.clk := io.pcie_clk
  difftest_host_enable_pcie_sync.async_in := io.host_diff_en

  val startupReadyPcie = io.pcie_cpu_rstn && difftest_host_enable_pcie_sync.sync_out
  withClockAndReset(io.pcie_clk, (!startupReadyPcie).asBool) {
    val startupWaitCnt = RegInit(0.U(startupWaitBits.W))
    val streamEnablePcie = RegInit(false.B)
    when(startupWaitCnt.andR) {
      streamEnablePcie := true.B
    }.otherwise {
      startupWaitCnt := startupWaitCnt + 1.U
      streamEnablePcie := false.B
    }
    io.pcie_stream_en := streamEnablePcie
  }

  io.c2h_gate := !io.stream_gate_en || io.pcie_stream_en
}
