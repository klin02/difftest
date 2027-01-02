package difftest.fpga

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import difftest.common.{AXI4Bundle, AXI4LiteBundle, AXI4Stream}
import org.scalatest.funsuite.AnyFunSuite

private class MemCtrlTop extends Module {
  val bar = IO(Flipped(new AXI4LiteBundle(32, 32)))
  val cpu = IO(Flipped(new AXI4Bundle(36, 256, 4)))
  val mem = IO(new AXI4Bundle(36, 256, 4))
  val h2c = IO(Flipped(new AXI4Stream(512)))
  val cfgReset = IO(Output(Bool()))
  val cfg = Module(new HostConfigBar)
  val ctrl = Module(new DifftestMemCtrl(chiselTypeOf(mem), 512, 0x80000000L))
  cfg.io.axilite <> bar
  cfgReset := cfg.io.cfgReset
  ctrl.io.ctrl <> cfg.io.memCtrl
  ctrl.io.cpuClock := clock
  ctrl.io.hostClock := clock
  ctrl.io.cpu <> cpu
  ctrl.io.mem <> mem
  ctrl.io.h2c <> h2c
}

class DifftestMemCtrlSpec extends AnyFunSuite with ChiselSim {
  private class Driver(dut: MemCtrlTop) {
    val bar = dut.bar
    val mem = dut.mem
    val cpu = dut.cpu
    val h2c = dut.h2c

    def waitFor(signal: Bool): Unit = {
      var cycles = 0
      while (!signal.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      signal.expect(true.B)
    }

    def write(addr: Int, data: Int): Unit = {
      bar.aw.bits.addr.poke(addr.U)
      bar.aw.valid.poke(true.B)
      bar.w.bits.data.poke(data.U)
      bar.w.bits.strb.poke(15.U)
      bar.w.valid.poke(true.B)
      bar.aw.ready.expect(true.B)
      bar.w.ready.expect(true.B)
      dut.clock.step()
      bar.aw.valid.poke(false.B)
      bar.w.valid.poke(false.B)
      bar.b.valid.expect(true.B)
      dut.clock.step()
    }

    def read(addr: Int, expected: Int): Unit = {
      bar.ar.bits.addr.poke(addr.U)
      bar.ar.valid.poke(true.B)
      bar.ar.ready.expect(true.B)
      dut.clock.step()
      bar.ar.valid.poke(false.B)
      bar.r.valid.expect(true.B)
      bar.r.bits.data.expect(expected.U)
      dut.clock.step()
    }

    def send(word: BigInt): Unit = {
      h2c.valid.poke(true.B)
      h2c.bits.data.poke(word.U)
      h2c.bits.keep.poke(((BigInt(1) << 64) - 1).U)
      waitFor(h2c.ready)
      dut.clock.step()
      h2c.valid.poke(false.B)
    }

    def header(op: Int, offset: Int, bytes: Int): BigInt =
      (BigInt(bytes) << 128) | (BigInt(offset) << 64) | (BigInt(0x48324353) << 32) | op

    // Only pulse AWREADY/WREADY and BVALID here: every DDR handshake is checked.
    var remaining = 0

    def address(addr: Long, beats: Int, id: Int): Unit = {
      assert(remaining == 0)
      remaining = beats
      waitFor(mem.aw.valid)
      mem.aw.ready.poke(true.B)
      mem.aw.valid.expect(true.B)
      mem.aw.bits.addr.expect(addr.U)
      mem.aw.bits.len.expect((beats - 1).U)
      mem.aw.bits.id.expect(id.U)
      mem.aw.bits.size.expect(5.U)
      mem.aw.bits.burst.expect(1.U)
      dut.clock.step()
      mem.aw.ready.poke(false.B)
    }

    def beat(data: BigInt): Unit = {
      assert(remaining > 0)
      remaining -= 1
      waitFor(mem.w.valid)
      mem.w.ready.poke(true.B)
      mem.w.valid.expect(true.B)
      mem.w.bits.data.expect(data.U)
      mem.w.bits.strb.expect(0xffffffffL.U)
      mem.w.bits.last.expect((remaining == 0).B)
      dut.clock.step()
      mem.w.ready.poke(false.B)
    }

    def response(id: Int, resp: Int = 0): Unit = {
      assert(remaining == 0)
      mem.b.bits.id.poke(id.U)
      mem.b.bits.resp.poke(resp.U)
      mem.b.valid.poke(true.B)
      waitFor(mem.b.ready)
      dut.clock.step()
      mem.b.valid.poke(false.B)
    }

    def drainCPU(reset: Boolean): Unit = {
      write(0x30, 3)
      write(0x24, 1)
      write(0x04, 0)
      cpu.w.valid.poke(true.B)
      cpu.w.bits.data.poke(11.U)
      cpu.w.bits.strb.poke(0xffffffffL.U)
      cpu.w.bits.last.poke(false.B)
      waitFor(cpu.aw.ready)
      cpu.w.ready.expect(false.B)
      cpu.aw.bits.addr.poke(0x80002000L.U)
      cpu.aw.bits.id.poke(5.U)
      cpu.aw.bits.len.poke(2.U)
      cpu.aw.bits.size.poke(5.U)
      cpu.aw.bits.burst.poke(1.U)
      cpu.aw.valid.poke(true.B)
      cpu.ar.bits.addr.poke(0x80003000L.U)
      cpu.ar.bits.id.poke(6.U)
      cpu.ar.bits.len.poke(1.U)
      cpu.ar.bits.size.poke(5.U)
      cpu.ar.bits.burst.poke(1.U)
      cpu.ar.valid.poke(true.B)
      cpu.ar.ready.expect(true.B)
      dut.clock.step()
      cpu.aw.valid.poke(false.B)
      cpu.ar.valid.poke(false.B)
      cpu.w.ready.expect(true.B)
      dut.clock.step()
      cpu.w.valid.poke(false.B)
      address(0x80002000L, 3, 5)
      mem.ar.valid.expect(true.B)
      mem.ar.ready.poke(true.B)
      dut.clock.step()
      mem.ar.ready.poke(false.B)
      beat(11)

      if (reset) write(0, 1)
      else {
        write(0x24, 0)
        write(0x28, 3)
      }
      read(0x24, 2)
      cpu.aw.ready.expect(false.B)
      cpu.ar.ready.expect(false.B)
      for (i <- 12 to 13) {
        cpu.w.bits.data.poke(i.U)
        cpu.w.bits.last.poke((i == 13).B)
        cpu.w.valid.poke(true.B)
        cpu.w.ready.expect(true.B)
        dut.clock.step()
        cpu.w.valid.poke(false.B)
        beat(i)
      }
      cpu.w.ready.expect(false.B)
      h2c.ready.expect(false.B)
      dut.cfgReset.expect(false.B)
      // Leave RLAST outstanding on the reset path, B on the H2C path.
      def completeWrite(): Unit = {
        response(5)
        waitFor(cpu.b.valid)
        cpu.b.bits.id.expect(5.U)
        dut.clock.step()
      }
      if (reset) completeWrite()
      for (last <- Seq(false, true)) {
        mem.r.bits.id.poke(6.U)
        mem.r.bits.last.poke(last.B)
        mem.r.valid.poke(true.B)
        waitFor(mem.r.ready)
        dut.clock.step()
        mem.r.valid.poke(false.B)
        waitFor(cpu.r.valid)
        cpu.r.bits.last.expect(last.B)
        h2c.ready.expect(false.B)
        dut.cfgReset.expect(false.B)
        dut.clock.step()
      }
      if (!reset) {
        dut.clock.step(6)
        read(0x24, 2)
        h2c.ready.expect(false.B)
        completeWrite()
      }
      dut.clock.step(6)
      read(0x24, 0)
      dut.cfgReset.expect(reset.B)
    }

    bar.b.ready.poke(true.B)
    bar.r.ready.poke(true.B)
    cpu.b.ready.poke(true.B)
    cpu.r.ready.poke(true.B)

    def applyReset(): Unit = {
      dut.cfgReset.expect(true.B)
      dut.reset.poke(true.B)
      dut.clock.step(10)
      dut.reset.poke(false.B)
      read(0x04, 1)
    }

    def sparseTransfer(): Unit = {
      val low = BigInt("a5" * 32, 16)
      val high = BigInt("5a" * 32, 16)
      send(header(1, 0, 64))
      send((high << 256) | low)
      send(header(2, 0xfe0, 96))
      send(header(0, 0, 0))
      address(0x80000000L, 2, 0)
      beat(low)
      beat(high)
      response(0)
      address(0x80000fe0L, 1, 0)
      beat(0)
      response(0)
      address(0x80001000L, 2, 0)
      beat(0)
      beat(0)
      response(0)
      dut.clock.step(4)
      read(0x28, 6)
    }
  }

  test("sparse H2C capability, fallback probe and zero-fill across 4 KiB") {
    simulate(new MemCtrlTop) { dut =>
      val bus = new Driver(dut)
      import bus._
      read(0x40, 1)
      write(0x28, 2)
      read(0x28, 4)
      write(0x28, 0)
      write(0x1c, 1)
      write(0x28, 3)
      sparseTransfer()
    }
  }

  test("drain CPU AXI before CFG_RESET or sparse H2C, including delayed W, B and RLAST") {
    simulate(new MemCtrlTop) { dut =>
      val bus = new Driver(dut)
      bus.drainCPU(reset = true)
      bus.applyReset()
      bus.write(0x1c, 1)
      bus.drainCPU(reset = false)
      bus.sparseTransfer()
    }
  }

  test("reject bad H2C responses and defer CFG_RESET during host writes") {
    simulate(new MemCtrlTop) { dut =>
      val bus = new Driver(dut)
      import bus._
      for ((id, resp) <- Seq((1, 0), (0, 2))) {
        write(0x28, 3)
        send(header(2, 0, 32))
        address(0x80000000L, 1, 0)
        beat(0)
        response(id, resp)
        dut.clock.step(2)
        read(0x28, 7)
        write(0x28, 0)
      }

      // A direct CFG_RESET must also wait for a host-owned AW through its B.
      for ((reg, beats) <- Seq((0x20, 128), (0x28, 2))) {
        write(0x1c, 1)
        write(reg, if (reg == 0x20) 1 else 3)
        if (reg == 0x28) send(header(2, 0, 64))
        address(0x80000000L, beats, 0)
        beat(0)
        write(0, 1)
        dut.cfgReset.expect(false.B)
        for (_ <- 1 until beats) beat(0)
        dut.cfgReset.expect(false.B)
        response(0)
        applyReset()
      }
    }
  }
}
