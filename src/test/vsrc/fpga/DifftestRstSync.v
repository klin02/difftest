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

// Multi-stage active-low/level synchronizer with explicit Xilinx/UVHS CDC attributes.
module DifftestRstSync #(
    parameter integer SYNC_STAGES     = 3,
    parameter integer PIPELINE_STAGES = 1,
    parameter [0:0]   INIT            = 1'b0
) (
    input  wire clk,
    input  wire async_in,
    output wire sync_out
);

  (* ASYNC_REG = "TRUE" *) reg [SYNC_STAGES-1:0] sreg = {SYNC_STAGES{INIT}};
  always @(posedge clk) begin
    sreg <= {sreg[SYNC_STAGES-2:0], async_in};
  end

  generate
    if (PIPELINE_STAGES == 0) begin : gen_no_pipe
      assign sync_out = sreg[SYNC_STAGES-1];
    end else if (PIPELINE_STAGES == 1) begin : gen_one_pipe
      reg sreg_pipe = INIT;
      always @(posedge clk) begin
        sreg_pipe <= sreg[SYNC_STAGES-1];
      end
      assign sync_out = sreg_pipe;
    end else begin : gen_multi_pipe
      (* shreg_extract = "no" *) reg [PIPELINE_STAGES-1:0] sreg_pipe = {PIPELINE_STAGES{INIT}};
      always @(posedge clk) begin
        sreg_pipe <= {sreg_pipe[PIPELINE_STAGES-2:0], sreg[SYNC_STAGES-1]};
      end
      assign sync_out = sreg_pipe[PIPELINE_STAGES-1];
    end
  endgenerate

endmodule
