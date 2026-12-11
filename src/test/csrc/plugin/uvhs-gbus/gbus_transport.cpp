// clang-format off
#include "gbus_transport.h"
#include <cstring> // Generated difftest-dpic.h / difftest-delta.h use memset/memcpy without including <cstring>.
#include "difftest-dpic.h"
// clang-format on
#include "gbd3_native_decode.h"
#include "xdma.h"
#include <algorithm>
#include <cerrno>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <fcntl.h>
#include <limits>
#include <sys/stat.h>
#include <unistd.h>
#include <uvaps_gbus_runtime.h>
#include <vector>

// Standalone transport tests may use a stub difftest header that omits this
// FPGA Batch declaration; production FPGA builds get the same symbol from the
// generated header.
extern "C" void v_difftest_Batch(uint8_t io[CONFIG_DIFFTEST_BATCH_BYTELEN]);

namespace {
thread_local const GbusTransport *g_dispatch_owner = nullptr;

struct DispatchWorkerScope {
  const GbusTransport *prev;
  explicit DispatchWorkerScope(const GbusTransport *owner) : prev(g_dispatch_owner) {
    g_dispatch_owner = owner;
  }
  ~DispatchWorkerScope() {
    g_dispatch_owner = prev;
  }
};

// GBS2 GeneralBD local register offsets (relative to config_base_ = 0x1000).
constexpr uint64_t GBUS_REG_C2H_STATUS = 0x1200;
constexpr uint64_t GBUS_REG_C2H_CTRL = 0x1204;
constexpr uint64_t GBUS_REG_C2H_ID = 0x1208;
constexpr uint64_t GBUS_REG_C2H_GEOMETRY = 0x120c;
constexpr uint64_t GBUS_REG_C2H_DMA_BASE = 0x1210;
constexpr uint64_t GBUS_REG_C2H_CAPACITY = 0x1214;
constexpr uint64_t GBUS_REG_C2H_FEATURE = 0x1238;
// Read: published-unreturned slots (0..2); Write: return sequence number.
constexpr uint64_t GBUS_REG_C2H_AVAILABLE = 0x123c;
// Contiguous 4-word diagnostic snapshot: {status, pending, next_seq, prod_seq}.
constexpr uint64_t GBUS_REG_C2H_SNAPSHOT = 0x1248;
constexpr uint64_t GBUS_REG_C2H_SLOT_NEXT_SEQ = 0x1250;
constexpr uint64_t GBUS_REG_C2H_SLOT_PROD_SEQ = 0x1254;
constexpr uint64_t GBUS_REG_C2H_SLOT_BLOCK_CYCLES = 0x1258;
constexpr uint64_t GBUS_REG_C2H_SLOT_WAIT_CYCLES = 0x125c;
// GeneralBD->AXI-Lite BAR bridge status: [31]=present, [2]=!sys_rstn_sync,
// [1]=rd_err (W1C), [0]=wr_err (W1C).
constexpr uint64_t GBUS_REG_BAR_STATUS = 0x1260;

constexpr uint32_t GBUS_BAR_STATUS_PRESENT = 1U << 31;
constexpr uint32_t GBUS_BAR_STATUS_SYS_RST = 1U << 2;
constexpr uint32_t GBUS_BAR_STATUS_RD_ERR = 1U << 1;
constexpr uint32_t GBUS_BAR_STATUS_WR_ERR = 1U << 0;

// GBS2 ABI identity and geometry.  GBS2 (0x47425332) intentionally differs
// from the retired GBS1 SRAM register window (0x47425331) so mismatched
// bitstreams fail fast instead of misinterpreting registers.
constexpr uint32_t GBUS_C2H_SLOT_ID_MAGIC = 0x47425332u;   // ASCII "GBS2"
constexpr uint32_t GBUS_C2H_LEGACY_GBS1_ID = 0x47425331u;  // ASCII "GBS1"
constexpr uint32_t GBUS_C2H_SLOT_HEADER_TAG = 0x534c5431u; // ASCII "SLT1"
constexpr uint64_t GBUS_C2H_SLOT_APERTURE = 0x0fb00000ULL;
constexpr uint32_t GBUS_C2H_SLOT_CAPACITY = 0x00100000u;
constexpr uint32_t GBUS_C2H_SLOT_COUNT = 2;
constexpr uint32_t GBUS_C2H_SLOT_STRIDE = 0x00080000u;
constexpr uint32_t GBUS_C2H_SLOT_FRAMES = 960;
constexpr uint32_t GBUS_C2H_SLOT_FRAME_BYTES = 544;
constexpr uint32_t GBUS_C2H_SLOT_HEADER_BYTES = 32;
constexpr uint32_t GBUS_C2H_SLOT_READ_BYTES =
    GBUS_C2H_SLOT_HEADER_BYTES + GBUS_C2H_SLOT_FRAMES * GBUS_C2H_SLOT_FRAME_BYTES;
constexpr uint32_t GBUS_C2H_EXPECTED_GEOMETRY = (GBUS_C2H_SLOT_FRAMES << 16) | GBUS_C2H_SLOT_FRAME_BYTES;
constexpr uint32_t GBUS_C2H_FEATURE_REQUIRED = 0x1fu; // present | slot_header | dual_slot | zero_mask | bar_status
constexpr uint32_t GBUS_C2H_BATCH_BYTES = 64;
constexpr uint32_t GBUS_H2C_MAX_CHUNK = 0x7ffe0u;

static_assert(GBUS_C2H_SLOT_FRAME_BYTES == Gbd3NativeDecoder::wire_bytes);
static_assert(GBUS_C2H_SLOT_READ_BYTES == 522272);
static_assert(GBUS_C2H_SLOT_READ_BYTES % 32 == 0);
static_assert(sizeof(FpgaPackgeHead) == Gbd3NativeDecoder::native_bytes);

constexpr uint32_t GBUS_C2H_STATUS_PRESENT = 1U << 31;
constexpr uint32_t GBUS_C2H_STATUS_FRAME_ERROR = 1U << 30;
constexpr uint32_t GBUS_C2H_STATUS_PROTOCOL_ERROR = 1U << 29;
constexpr uint32_t GBUS_C2H_STATUS_ENABLED = 1U << 7;

constexpr uint32_t GBUS_C2H_CTRL_ENABLE = 1U << 0;
constexpr uint32_t GBUS_C2H_CTRL_ARMED = 1U << 1;

uint64_t monotonic_us() {
  return static_cast<uint64_t>(
      std::chrono::duration_cast<std::chrono::microseconds>(std::chrono::steady_clock::now().time_since_epoch())
          .count());
}

uint64_t env_u64(const char *name, uint64_t fallback, uint64_t maximum = std::numeric_limits<uint64_t>::max()) {
  const char *v = std::getenv(name);
  if (!v)
    return fallback;
  char *end = nullptr;
  errno = 0;
  unsigned long long parsed = std::strtoull(v, &end, 0);
  if (errno || end == v || *end || *v < '0' || *v > '9' || parsed > maximum) {
    std::fprintf(stderr, "[fpga-host] invalid %s=%s\n", name, v);
    std::exit(EXIT_FAILURE);
  }
  return static_cast<uint64_t>(parsed);
}

uint32_t load_le32_at(const uint8_t *p) {
  return static_cast<uint32_t>(p[0]) | (static_cast<uint32_t>(p[1]) << 8) | (static_cast<uint32_t>(p[2]) << 16) |
         (static_cast<uint32_t>(p[3]) << 24);
}

uint32_t load_le32(const std::vector<uint8_t> &v) {
  return v.size() < 4 ? 0U : load_le32_at(v.data());
}

bool all_zero(const uint8_t *first, const uint8_t *last) {
  return std::all_of(first, last, [](uint8_t byte) { return byte == 0; });
}

std::vector<uint8_t> store_le32(uint32_t value) {
  return {static_cast<uint8_t>(value), static_cast<uint8_t>(value >> 8), static_cast<uint8_t>(value >> 16),
          static_cast<uint8_t>(value >> 24)};
}

enum class SlotHeaderCheck {
  Valid,
  AllZeroReset,
  Invalid,
};

SlotHeaderCheck parse_slot_header(const uint8_t *header, uint32_t expected_seq, uint32_t &valid_frames, uint32_t &tag,
                                  uint32_t &header_seq, bool &zero_tail) {
  tag = load_le32_at(header);
  header_seq = load_le32_at(header + 4);
  valid_frames = load_le32_at(header + 8);
  zero_tail = all_zero(header + 12, header + GBUS_C2H_SLOT_HEADER_BYTES);
  if (tag == GBUS_C2H_SLOT_HEADER_TAG && header_seq == expected_seq && valid_frames >= 1 &&
      valid_frames <= GBUS_C2H_SLOT_FRAMES && zero_tail)
    return SlotHeaderCheck::Valid;
  if (all_zero(header, header + GBUS_C2H_SLOT_HEADER_BYTES))
    return SlotHeaderCheck::AllZeroReset;
  return SlotHeaderCheck::Invalid;
}
} // namespace

GbusTransport::GbusTransport() {
  prototyping_ = static_cast<uint8_t>(env_u64("GBUS_PROTOTYPING_INSTANCE", 0, 255));
  board_ = static_cast<uint8_t>(env_u64("GBUS_BOARD", 0, 255));
  // On the UVHS U2.2 topology, value 2 selects B0.F2 (daemon fpgaId 3).
  fpga_ = static_cast<uint8_t>(env_u64("GBUS_FPGA", 2, 255));
  const uint64_t dma_fpga = env_u64("GBUS_DMA_FPGA", fpga_, 255);
  h2c_dma_fpga_ = static_cast<uint8_t>(env_u64("GBUS_H2C_DMA_FPGA", dma_fpga, 255));
  c2h_dma_fpga_ = static_cast<uint8_t>(env_u64("GBUS_C2H_DMA_FPGA", dma_fpga, 255));
  config_instance_ = static_cast<uint8_t>(env_u64("GBUS_CONFIG_INSTANCE", 0, 255));
  ddr_instance_ = static_cast<uint8_t>(env_u64("GBUS_DDR_INSTANCE", 0, 255));
  channel_ = static_cast<uint8_t>(env_u64("GBUS_CHANNEL", 0, 255));
  port_ = static_cast<uint8_t>(env_u64("GBUS_PORT", 0, 255));
  config_base_ = env_u64("GBUS_CONFIG_BASE", 0x1000ULL, 0xc000);
  ddr_base_ = env_u64("GBUS_DDR_BASE", 0x0ULL, GBUS_C2H_SLOT_APERTURE);
  if (config_base_ < 0x1000 || config_base_ % 4 || ddr_base_ % 32) {
    std::fprintf(stderr, "[fpga-host] invalid GBus config/DDR base alignment or range\n");
    std::exit(EXIT_FAILURE);
  }
  h2c_chunk_bytes_ = static_cast<uint32_t>(env_u64("GBUS_H2C_CHUNK_BYTES", 256, GBUS_H2C_MAX_CHUNK));
  if (!h2c_chunk_bytes_ || h2c_chunk_bytes_ % 32) {
    std::fprintf(stderr, "[fpga-host] H2C chunk must be 32..0x%x bytes and a multiple of 32\n", GBUS_H2C_MAX_CHUNK);
    std::exit(EXIT_FAILURE);
  }
  c2h_slot_poll_ = env_u64("GBUS_C2H_SLOT_POLL", 0, 1) != 0;
  c2h_consume_verify_ = env_u64("GBUS_C2H_CONSUME_VERIFY", c2h_slot_poll_ ? 1 : 0, 1) != 0;
  h2c_verify_ = env_u64("GBUS_H2C_VERIFY", 0, 1) != 0;
  timing_ = env_u64("GBUS_TIMING", 0, 1) != 0;
  c2h_dispatch_queue_limit_ = static_cast<size_t>(env_u64("GBUS_C2H_DISPATCH_QUEUE", 4, 64));
  if (!c2h_dispatch_queue_limit_)
    c2h_dispatch_queue_limit_ = 1;
  c2h_idle_timeout_sec_ = static_cast<uint32_t>(env_u64("GBUS_C2H_IDLE_TIMEOUT_SEC", 30, 3600));
  c2h_poll_us_ = static_cast<uint32_t>(env_u64("GBUS_C2H_POLL_US", 100, 1000000));
  c2h_slot_read_retries_ = static_cast<uint32_t>(env_u64("GBUS_C2H_SLOT_READ_RETRIES", 2, 10));

  const char *host = std::getenv("GBUS_HOST");
  host_ = host && *host ? host : "localhost";
  initialized_ = gbus_initialize(host_.c_str());
  if (!initialized_) {
    std::fprintf(stderr, "[fpga-host] GBus initialize failed (host=%s)\n", host_.c_str());
    std::exit(EXIT_FAILURE);
  }
  std::fprintf(stderr,
               "[fpga-host] GBus initialized host=%s board=%u fpga=%u h2c_fpga=%u c2h_fpga=%u "
               "config_base=0x%llx ddr_base=0x%llx\n",
               host_.c_str(), board_, fpga_, h2c_dma_fpga_, c2h_dma_fpga_,
               static_cast<unsigned long long>(config_base_), static_cast<unsigned long long>(ddr_base_));
  // Validate the GBS2 bitstream ABI read-only immediately after SDK init,
  // before any BAR reset/config writes, H2C loads, or --no-link waits occur.
  c2h_probe_gbs2();
}

GbusTransport::~GbusTransport() {
  stop();
  c2h_finish_dispatch();
  c2h_slot_cleanup_dma_file();
  if (initialized_) {
    if (!gbus_finalize()) {
      std::fprintf(stderr, "[fpga-host] GBus finalize failed; socket close unconfirmed\n");
    } else {
      std::fprintf(stderr, "[fpga-host] GBus finalized; socket close confirmed\n");
    }
    initialized_ = false;
  }
}

bool GbusTransport::on_dispatch_thread() const {
  return g_dispatch_owner == this;
}

void GbusTransport::record_async_failure(const char *message) {
  {
    std::lock_guard<std::mutex> lock(fatal_error_mutex_);
    if (fatal_error_.empty() && message && *message)
      fatal_error_ = message;
  }
  c2h_slot_failed_.store(true, std::memory_order_release);
  stop();
}

void GbusTransport::fail_io_or_exit(const char *message) {
  if (on_dispatch_thread()) {
    std::fprintf(stderr, "[fpga-host] %s (stopping dispatch worker for clean teardown)\n", message);
    record_async_failure(message);
    return;
  }
  fail_and_exit(message);
}

void GbusTransport::fail_and_exit(const char *message) {
  std::fprintf(stderr, "[fpga-host] %s\n", message);
  stop();
  c2h_finish_dispatch();
  c2h_slot_cleanup_dma_file();
  if (initialized_) {
    if (!gbus_finalize())
      std::fprintf(stderr, "[fpga-host] GBus finalize failed during error shutdown\n");
    initialized_ = false;
  }
  std::exit(EXIT_FAILURE);
}

void GbusTransport::start(bool enable_diff) {
  running_.store(true, std::memory_order_release);
  if (!enable_diff) {
    while (running_.load(std::memory_order_acquire) && signal_num == 0)
      usleep(10000);
    return;
  }
  c2h_drain_slots();
}

void GbusTransport::stop() {
  running_.store(false, std::memory_order_release);
  {
    std::lock_guard<std::mutex> lock(c2h_dispatch_mutex_);
    c2h_dispatch_cv_.notify_all();
  }
}

// ---------------------------------------------------------------- register I/O

bool GbusTransport::try_reg_read(uint64_t offset, uint32_t &out) {
  std::lock_guard<std::recursive_mutex> lock(runtime_mutex_);
  std::vector<uint8_t> data;
  const uint64_t begin = monotonic_us();
  const int rc = gbus_read(prototyping_, board_, fpga_, config_instance_, config_base_ + offset, 1, data);
  ++c2h_reg_calls_;
  c2h_reg_us_ += monotonic_us() - begin;
  if (rc != 1 || data.size() != 4) {
    dprintf(STDERR_FILENO,
            "[fpga-host] GBus C2H register read failed rc=%d offset=0x%llx size=4 actual=%zu begin=%llu end=%llu\n", rc,
            static_cast<unsigned long long>(config_base_ + offset), data.size(), static_cast<unsigned long long>(begin),
            static_cast<unsigned long long>(monotonic_us()));
    return false;
  }
  out = load_le32(data);
  return true;
}

bool GbusTransport::try_reg_write(uint64_t offset, uint32_t value) {
  std::lock_guard<std::recursive_mutex> lock(runtime_mutex_);
  auto data = store_le32(value);
  const uint64_t begin = monotonic_us();
  const int rc = gbus_write(prototyping_, board_, fpga_, config_instance_, config_base_ + offset, 1, data);
  ++c2h_write_calls_;
  c2h_write_us_ += monotonic_us() - begin;
  if (rc != 1) {
    dprintf(STDERR_FILENO,
            "[fpga-host] GBus C2H register write failed rc=%d offset=0x%llx size=4 value=0x%x begin=%llu end=%llu\n",
            rc, static_cast<unsigned long long>(config_base_ + offset), value, static_cast<unsigned long long>(begin),
            static_cast<unsigned long long>(monotonic_us()));
    return false;
  }
  return true;
}

uint32_t GbusTransport::c2h_reg_read(uint64_t offset) {
  uint32_t value = 0;
  if (!try_reg_read(offset, value))
    fail_and_exit("GBus C2H register read failed");
  return value;
}

void GbusTransport::c2h_reg_write(uint64_t offset, uint32_t value) {
  if (!try_reg_write(offset, value))
    fail_and_exit("GBus C2H register write failed");
}

// ------------------------------------------------------------------ GBS2 probe

void GbusTransport::c2h_probe_gbs2() {
  if (CONFIG_DIFFTEST_BATCH_BYTELEN != GBUS_C2H_BATCH_BYTES)
    fail_and_exit("GBS2 requires a 64-byte DiffTest Batch payload");

  const uint32_t id = c2h_reg_read(GBUS_REG_C2H_ID);
  if (id != GBUS_C2H_SLOT_ID_MAGIC) {
    char message[224];
    if (id == GBUS_C2H_LEGACY_GBS1_ID) {
      std::snprintf(message, sizeof(message),
                    "GBus C2H endpoint reports legacy GBS1 (0x%08x); this host requires GBS2 (0x%08x) — "
                    "program a matching GBS2 bitstream",
                    id, GBUS_C2H_SLOT_ID_MAGIC);
    } else {
      std::snprintf(message, sizeof(message), "GBus C2H endpoint id mismatch: got 0x%08x, expected GBS2 (0x%08x)", id,
                    GBUS_C2H_SLOT_ID_MAGIC);
    }
    fail_and_exit(message);
  }

  const uint32_t geometry = c2h_reg_read(GBUS_REG_C2H_GEOMETRY);
  const uint32_t base = c2h_reg_read(GBUS_REG_C2H_DMA_BASE);
  const uint32_t capacity = c2h_reg_read(GBUS_REG_C2H_CAPACITY);
  const uint32_t feature = c2h_reg_read(GBUS_REG_C2H_FEATURE);
  if (geometry != GBUS_C2H_EXPECTED_GEOMETRY) {
    char message[192];
    std::snprintf(message, sizeof(message),
                  "GBS2 geometry mismatch: got 0x%08x (slot_frames=%u frame_bytes=%u), expected 0x%08x", geometry,
                  geometry >> 16, geometry & 0xffffU, GBUS_C2H_EXPECTED_GEOMETRY);
    fail_and_exit(message);
  }
  if (base != GBUS_C2H_SLOT_APERTURE || capacity != GBUS_C2H_SLOT_CAPACITY) {
    char message[192];
    std::snprintf(message, sizeof(message),
                  "GBS2 aperture/capacity mismatch: base=0x%08x capacity=0x%08x (expected 0x%llx / 0x%08x)", base,
                  capacity, static_cast<unsigned long long>(GBUS_C2H_SLOT_APERTURE), GBUS_C2H_SLOT_CAPACITY);
    fail_and_exit(message);
  }
  if ((feature & GBUS_C2H_FEATURE_REQUIRED) != GBUS_C2H_FEATURE_REQUIRED) {
    char message[192];
    std::snprintf(message, sizeof(message),
                  "GBS2 feature register 0x%08x lacks required flags 0x%08x "
                  "(bar_status/zero_mask/dual_slot/header/present)",
                  feature, GBUS_C2H_FEATURE_REQUIRED);
    fail_and_exit(message);
  }
  if (c2h_dma_fpga_ != fpga_ || port_ != 0 || channel_ != 0 || ddr_instance_ != 0)
    fail_and_exit("GBS2 invalid port-0 DMA topology (C2H aperture lives on config fpga port 0)");

  uint32_t bar_status = 0;
  bool bar_probe_ok = false;
  for (int attempt = 0; attempt < 3; ++attempt) {
    std::vector<uint8_t> bar_data;
    const int ret =
        gbus_read(prototyping_, board_, fpga_, config_instance_, config_base_ + GBUS_REG_BAR_STATUS, 1, bar_data);
    if (ret == 1 && bar_data.size() == 4) {
      bar_status = load_le32(bar_data);
      if (bar_status & GBUS_BAR_STATUS_PRESENT) {
        bar_probe_ok = true;
        break;
      }
      char message[160];
      std::snprintf(message, sizeof(message), "GBS2 BAR_STATUS (0x1260) missing PRESENT bit: status=0x%08x",
                    bar_status);
      fail_and_exit(message);
    }
    if (attempt + 1 < 3)
      usleep(1000);
  }
  if (!bar_probe_ok)
    fail_and_exit("GBS2 BAR_STATUS (0x1260) probe failed (SDK error or short read)");

  if (bar_status & (GBUS_BAR_STATUS_WR_ERR | GBUS_BAR_STATUS_RD_ERR)) {
    auto clr = store_le32(GBUS_BAR_STATUS_WR_ERR | GBUS_BAR_STATUS_RD_ERR);
    if (gbus_write(prototyping_, board_, fpga_, config_instance_, config_base_ + GBUS_REG_BAR_STATUS, 1, clr) != 1)
      fail_and_exit("GBus BAR status clear failed");
  }

  std::fprintf(stderr,
               "[fpga-host] GBS2 slot stream base=0x%08x capacity=%u slots=%u stride=0x%x "
               "frames_per_slot=%u frame_bytes=%u slot_read_bytes=%u feature=0x%08x\n",
               base, capacity, GBUS_C2H_SLOT_COUNT, GBUS_C2H_SLOT_STRIDE, GBUS_C2H_SLOT_FRAMES,
               GBUS_C2H_SLOT_FRAME_BYTES, GBUS_C2H_SLOT_READ_BYTES, feature);
}

// ------------------------------------------------------------------ GBS2 slots

void GbusTransport::c2h_slot_cleanup_dma_file() {
  if (!c2h_slot_dma_path_.empty()) {
    ::unlink(c2h_slot_dma_path_.c_str());
    c2h_slot_dma_path_.clear();
  }
  if (!c2h_slot_dma_dir_.empty()) {
    ::rmdir(c2h_slot_dma_dir_.c_str());
    c2h_slot_dma_dir_.clear();
  }
}

// Every slot is one 522,272-byte burst.  Use the vendor SDK's synchronous file
// read into a private mkdtemp() directory (preferring tmpfs when TMPDIR is
// unset) so large bursts avoid vector staging limits without shared-tmp races.
GbusSlotDmaStatus GbusTransport::c2h_slot_dma_read(uint64_t offset, uint32_t bytes, std::vector<uint8_t> &out) {
  if (c2h_slot_dma_path_.empty()) {
    std::vector<std::string> dirs;
    const char *tmp = std::getenv("TMPDIR");
    if (tmp && *tmp)
      dirs.emplace_back(tmp);
    for (const char *fallback: {"/dev/shm", "/tmp", "."}) {
      if (std::find(dirs.begin(), dirs.end(), fallback) == dirs.end())
        dirs.emplace_back(fallback);
    }
    bool created = false;
    for (const auto &dir: dirs) {
      std::string tmpl = dir + "/gbus-slot-XXXXXX";
      std::vector<char> buf(tmpl.begin(), tmpl.end());
      buf.push_back('\0');
      if (::mkdtemp(buf.data()) == nullptr)
        continue;
      c2h_slot_dma_dir_.assign(buf.data());
      c2h_slot_dma_path_ = c2h_slot_dma_dir_ + "/slot.bin";
      created = true;
      break;
    }
    if (!created) {
      std::fprintf(stderr, "[fpga-host] GBS2 cannot create a private DMA dir in TMPDIR, /dev/shm, /tmp or .: %s\n",
                   std::strerror(errno));
      return GbusSlotDmaStatus::CreateError;
    }
  } else {
    // Always start from a missing file so a failed/short SDK write cannot be
    // mistaken for a fresh slot.
    ::unlink(c2h_slot_dma_path_.c_str());
  }

  int rc;
  {
    std::lock_guard<std::recursive_mutex> lock(runtime_mutex_);
    rc = gbus_dma_read(prototyping_, board_, c2h_dma_fpga_, ddr_instance_, offset, bytes, channel_, port_,
                       c2h_slot_dma_path_, 0);
  }
  if (rc != 1)
    return GbusSlotDmaStatus::SdkError;

  const int fd = ::open(c2h_slot_dma_path_.c_str(), O_RDONLY);
  if (fd < 0) {
    std::fprintf(stderr, "[fpga-host] GBS2 cannot open DMA result %s: %s\n", c2h_slot_dma_path_.c_str(),
                 std::strerror(errno));
    return GbusSlotDmaStatus::FileOpenError;
  }
  struct stat st {};
  if (::fstat(fd, &st) != 0 || st.st_size < static_cast<off_t>(bytes)) {
    std::fprintf(stderr, "[fpga-host] GBS2 DMA result %s is short: size=%lld expected=%u\n", c2h_slot_dma_path_.c_str(),
                 static_cast<long long>(st.st_size), bytes);
    ::close(fd);
    ::unlink(c2h_slot_dma_path_.c_str());
    return GbusSlotDmaStatus::ShortFile;
  }
  out.resize(bytes);
  size_t got = 0;
  while (got < bytes) {
    const ssize_t n = ::pread(fd, out.data() + got, bytes - got, static_cast<off_t>(got));
    if (n < 0 && errno == EINTR) {
      if (signal_num != 0) {
        ::close(fd);
        ::unlink(c2h_slot_dma_path_.c_str());
        return GbusSlotDmaStatus::ReadError;
      }
      continue;
    }
    if (n <= 0) {
      std::fprintf(stderr, "[fpga-host] GBS2 short read from DMA result at %zu/%u: %s\n", got, bytes,
                   n < 0 ? std::strerror(errno) : "EOF");
      ::close(fd);
      ::unlink(c2h_slot_dma_path_.c_str());
      return GbusSlotDmaStatus::ReadError;
    }
    got += static_cast<size_t>(n);
  }
  ::close(fd);
  ::unlink(c2h_slot_dma_path_.c_str());
  return GbusSlotDmaStatus::Ok;
}

bool GbusTransport::c2h_slot_diagnostics(uint32_t &status, uint32_t &pending, uint32_t &next_seq, uint32_t &prod_seq,
                                         bool &grouped) {
  grouped = false;
  std::vector<uint8_t> data;
  const uint64_t begin = monotonic_us();
  int rc;
  {
    std::lock_guard<std::recursive_mutex> lock(runtime_mutex_);
    rc = gbus_read(prototyping_, board_, fpga_, config_instance_, config_base_ + GBUS_REG_C2H_SNAPSHOT, 4, data);
  }
  ++c2h_reg_calls_;
  c2h_reg_us_ += monotonic_us() - begin;
  if (rc == 1 && data.size() == 16) {
    grouped = true;
    status = load_le32_at(data.data() + 0);
    pending = load_le32_at(data.data() + 4);
    next_seq = load_le32_at(data.data() + 8);
    prod_seq = load_le32_at(data.data() + 12);
    return true;
  }
  return try_reg_read(GBUS_REG_C2H_STATUS, status) && try_reg_read(GBUS_REG_C2H_AVAILABLE, pending) &&
         try_reg_read(GBUS_REG_C2H_SLOT_NEXT_SEQ, next_seq) && try_reg_read(GBUS_REG_C2H_SLOT_PROD_SEQ, prod_seq);
}

bool GbusTransport::c2h_arm_slot_capture(unsigned &attempts, uint32_t &ctrl, uint32_t &status) {
  using Clock = std::chrono::steady_clock;
  const auto deadline = Clock::now() + std::chrono::seconds(1);
  const useconds_t poll_us = std::max(c2h_poll_us_, 1000U);
  attempts = 0;
  ctrl = 0;
  status = 0;
  while (running_.load(std::memory_order_acquire) && signal_num == 0) {
    if (!try_reg_write(GBUS_REG_C2H_CTRL, GBUS_C2H_CTRL_ENABLE))
      return false;
    ++attempts;
    if (!try_reg_read(GBUS_REG_C2H_CTRL, ctrl))
      return false;
    if (ctrl & GBUS_C2H_CTRL_ARMED)
      return true;
    if (Clock::now() >= deadline)
      break;
    usleep(poll_us);
  }
  (void)try_reg_read(GBUS_REG_C2H_STATUS, status);
  return false;
}

bool GbusTransport::c2h_validate_slot_frames(const uint8_t *slot_data, uint32_t expected_seq, uint32_t valid_frames,
                                             uint8_t &frame_seq, const char *tag) {
  for (uint32_t i = 0; i < valid_frames; ++i) {
    const uint8_t *frame = slot_data + GBUS_C2H_SLOT_HEADER_BYTES + static_cast<size_t>(i) * GBUS_C2H_SLOT_FRAME_BYTES;
    const unsigned words = static_cast<unsigned>(frame[1]) | (static_cast<unsigned>(frame[2]) << 8);
    if (frame[0] != frame_seq) {
      std::fprintf(stderr, "[fpga-host] GBS2 %s frame sequence mismatch slot_seq=%u frame=%u expected=%u actual=%u\n",
                   tag, expected_seq, i, frame_seq, frame[0]);
      return false;
    }
    if (frame[3] != 2 || !words || words > 256 || !all_zero(frame + 4, frame + GBUS_C2H_SLOT_HEADER_BYTES) ||
        !all_zero(frame + GBUS_C2H_SLOT_HEADER_BYTES + 2 * words, frame + GBUS_C2H_SLOT_FRAME_BYTES)) {
      std::fprintf(stderr, "[fpga-host] GBS2 %s invalid GBD3 frame header/tail slot_seq=%u frame=%u unit=%u words=%u\n",
                   tag, expected_seq, i, frame[3], words);
      return false;
    }
    ++frame_seq;
  }
  return true;
}

void GbusTransport::c2h_log_slot_progress(uint64_t elapsed_ms, uint32_t valid_frames) {
  const uint64_t slots_done = c2h_slot_count_;
  if (slots_done > 2 && (slots_done & (slots_done - 1)) != 0)
    return;
  const char *mode = c2h_slot_poll_ ? "slot-poll" : "slot-prepost";
  const unsigned prepost_flag = c2h_slot_poll_ ? 0U : 1U;
  std::fprintf(
      stderr,
      "[fpga-host] GBUS_TIMING c2h frames=%llu bytes=%llu elapsed_ms=%lld avg_frame_us=%.1f "
      "last_batch=%u dma_calls=%llu dma_us=%llu reg_calls=%llu reg_us=%llu "
      "block_calls=0 block_us=0 write_calls=%llu write_us=%llu dispatch_us=%llu "
      "poll_us=%u slots=%llu wire_bytes=%llu padding_bytes=%llu stream=1 mode=%s prepost=%u\n",
      static_cast<unsigned long long>(c2h_slot_frames_), static_cast<unsigned long long>(c2h_slot_valid_bytes_),
      static_cast<long long>(elapsed_ms),
      c2h_slot_frames_ ? static_cast<double>(elapsed_ms) * 1000.0 / static_cast<double>(c2h_slot_frames_) : 0.0,
      valid_frames, static_cast<unsigned long long>(c2h_dma_calls_), static_cast<unsigned long long>(c2h_dma_us_),
      static_cast<unsigned long long>(c2h_reg_calls_), static_cast<unsigned long long>(c2h_reg_us_),
      static_cast<unsigned long long>(c2h_write_calls_), static_cast<unsigned long long>(c2h_write_us_),
      static_cast<unsigned long long>(c2h_dispatch_us_.load(std::memory_order_relaxed)), c2h_poll_us_,
      static_cast<unsigned long long>(c2h_slot_count_), static_cast<unsigned long long>(c2h_slot_wire_bytes_),
      static_cast<unsigned long long>(c2h_slot_padding_bytes_), mode, prepost_flag);
  std::fprintf(
      stderr, "[fpga-host] GBS2 %s progress mode=%s prepost=%u frames=%llu bytes=%llu slots=%llu wire_bytes=%llu\n",
      c2h_slot_poll_ ? "poll" : "prepost", mode, prepost_flag, static_cast<unsigned long long>(c2h_slot_frames_),
      static_cast<unsigned long long>(c2h_slot_valid_bytes_), static_cast<unsigned long long>(c2h_slot_count_),
      static_cast<unsigned long long>(c2h_slot_wire_bytes_));
}

void GbusTransport::c2h_slot_receiver_prepost() {
  using Clock = std::chrono::steady_clock;
  uint32_t expected = 0;
  uint8_t frame_seq = 0;
  const auto fail = [&](const char *reason) {
    std::fprintf(stderr, "[fpga-host] GBS2 prepost %s slot_seq=%u running=%u\n", reason, expected,
                 running_.load(std::memory_order_acquire) ? 1U : 0U);
    record_async_failure(reason);
  };

  uint32_t blocking_cycles = 0;
  uint32_t wait_cycles = 0;
  if (!try_reg_read(GBUS_REG_C2H_SLOT_BLOCK_CYCLES, blocking_cycles) ||
      !try_reg_read(GBUS_REG_C2H_SLOT_WAIT_CYCLES, wait_cycles)) {
    fail("initial diagnostic counter read failed; slot not released");
    return;
  }

  unsigned arm_attempts = 0;
  uint32_t ctrl = 0, status = 0;
  if (!c2h_arm_slot_capture(arm_attempts, ctrl, status)) {
    if (signal_num == 0 && running_.load(std::memory_order_acquire)) {
      std::fprintf(stderr, "[fpga-host] GBS2 prepost arm timeout attempts=%u ctrl=0x%08x status=0x%08x\n", arm_attempts,
                   ctrl, status);
      fail("could not arm before slot read; slot not released");
    }
    return;
  }
  std::fprintf(stderr,
               "[fpga-host] GBS2 prepost receiver armed=1 arm_attempts=%u first_seq=0 "
               "blocking_cycles=%u wait_cycles=%u poll_us=%u mode=slot-prepost prepost=1\n",
               arm_attempts, blocking_cycles, wait_cycles, c2h_poll_us_);

  const auto started = Clock::now();
  auto last_progress = started;
  std::vector<uint8_t> slot;
  std::vector<uint8_t> block;

  while (running_.load(std::memory_order_acquire) && signal_num == 0) {
    const uint32_t index = expected & 1U;
    const uint64_t offset = GBUS_C2H_SLOT_APERTURE + static_cast<uint64_t>(index) * GBUS_C2H_SLOT_STRIDE;
    uint32_t valid = 0;
    bool got = false;
    unsigned reset_retries = 0;
    unsigned timeouts = 0;
    bool saw_published = false;
    unsigned published_dma_errors = 0;

    while (running_.load(std::memory_order_acquire) && signal_num == 0) {
      const uint64_t begin = monotonic_us();
      const GbusSlotDmaStatus dma_status = c2h_slot_dma_read(offset, GBUS_C2H_SLOT_READ_BYTES, slot);
      ++c2h_dma_calls_;
      c2h_dma_us_ += monotonic_us() - begin;

      if (dma_status == GbusSlotDmaStatus::SdkError) {
        // If trap handling or Ctrl-C stopped the transport while this preposted
        // read was blocked in RTL, exit cleanly without extra tail reads.
        if (!running_.load(std::memory_order_acquire) || signal_num != 0)
          break;

        uint32_t diag_status = 0, diag_pending = 0, diag_next = 0, diag_prod = 0;
        bool grouped = false;
        if (!c2h_slot_diagnostics(diag_status, diag_pending, diag_next, diag_prod, grouped)) {
          fail("active DMA failed and diagnostics are unavailable (disconnect?); slot not released");
          return;
        }
        if (!(diag_status & GBUS_C2H_STATUS_PRESENT) ||
            (diag_status & (GBUS_C2H_STATUS_FRAME_ERROR | GBUS_C2H_STATUS_PROTOCOL_ERROR))) {
          std::fprintf(stderr,
                       "[fpga-host] GBS2 prepost hardware error diag grouped=%u status=0x%08x pending=%u "
                       "next_seq=%u prod_seq=%u\n",
                       grouped ? 1U : 0U, diag_status, diag_pending, diag_next, diag_prod);
          fail("RTL reported framing/protocol error; slot not released");
          return;
        }
        if (diag_next != expected || (c2h_slot_count_ > 0 && !(diag_status & GBUS_C2H_STATUS_ENABLED))) {
          std::fprintf(stderr,
                       "[fpga-host] GBS2 prepost stream reset/desync diag grouped=%u status=0x%08x pending=%u "
                       "next_seq=%u prod_seq=%u expected=%u\n",
                       grouped ? 1U : 0U, diag_status, diag_pending, diag_next, diag_prod, expected);
          fail("RTL stream reset or sequence desync mid-run; DiffTest cannot resync, restart fpga-host");
          return;
        }
        if (diag_pending > 0) {
          if (!saw_published) {
            // The DMA read that just failed may have been an empty-slot timeout
            // racing with publication; record that the slot is now published
            // and issue at least one read before counting post-publish errors.
            saw_published = true;
            std::fprintf(stderr,
                         "[fpga-host] GBS2 prepost slot_seq=%u published during wait (grouped=%u status=0x%08x "
                         "pending=%u); retrying DMA\n",
                         expected, grouped ? 1U : 0U, diag_status, diag_pending);
            usleep(c2h_poll_us_);
            continue;
          }
          ++published_dma_errors;
          if (published_dma_errors > c2h_slot_read_retries_) {
            std::fprintf(stderr,
                         "[fpga-host] GBS2 prepost persistent DMA failure on published slot "
                         "attempts=%u grouped=%u status=0x%08x pending=%u next_seq=%u prod_seq=%u expected=%u\n",
                         published_dma_errors, grouped ? 1U : 0U, diag_status, diag_pending, diag_next, diag_prod,
                         expected);
            fail("persistent DMA failure on published slot; slot not released");
            return;
          }
          std::fprintf(stderr,
                       "[fpga-host] GBS2 prepost DMA failed while slot_seq=%u is published (attempt=%u/%u, "
                       "grouped=%u status=0x%08x pending=%u); retrying\n",
                       expected, published_dma_errors, c2h_slot_read_retries_, grouped ? 1U : 0U, diag_status,
                       diag_pending);
          usleep(c2h_poll_us_);
          continue;
        }
        ++timeouts;
        if (c2h_idle_timeout_sec_ && Clock::now() - last_progress >= std::chrono::seconds(c2h_idle_timeout_sec_)) {
          std::fprintf(stderr,
                       "[fpga-host] GBS2 prepost idle timeout diag grouped=%u status=0x%08x pending=%u "
                       "next_seq=%u prod_seq=%u expected=%u\n",
                       grouped ? 1U : 0U, diag_status, diag_pending, diag_next, diag_prod, expected);
          fail("no slot progress; RTL wait kept timing out, slot not released");
          return;
        }
        if (timeouts == 1 || (timeouts & 0x3ffU) == 0) {
          std::fprintf(stderr,
                       "[fpga-host] GBS2 prepost read timed out waiting for slot_seq=%u (attempt=%u, "
                       "grouped=%u status=0x%08x pending=%u); retrying\n",
                       expected, timeouts, grouped ? 1U : 0U, diag_status, diag_pending);
        }
        if (c2h_slot_count_ == 0 && !(diag_status & GBUS_C2H_STATUS_ENABLED)) {
          if (!try_reg_write(GBUS_REG_C2H_CTRL, GBUS_C2H_CTRL_ENABLE)) {
            fail("re-arm write failed after timeout; slot not released");
            return;
          }
        }
        usleep(c2h_poll_us_);
        continue;
      }

      if (dma_status != GbusSlotDmaStatus::Ok) {
        if (!running_.load(std::memory_order_acquire) || signal_num != 0)
          break;
        fail("local DMA-file error; slot not released");
        return;
      }

      if (!running_.load(std::memory_order_acquire) || signal_num != 0)
        break;

      uint32_t tag = 0, header_seq = 0;
      bool zero_tail = false;
      const SlotHeaderCheck hdr = parse_slot_header(slot.data(), expected, valid, tag, header_seq, zero_tail);
      if (hdr == SlotHeaderCheck::Valid) {
        got = true;
        break;
      }
      if (hdr == SlotHeaderCheck::AllZeroReset) {
        if (c2h_slot_count_ > 0) {
          std::fprintf(stderr,
                       "[fpga-host] GBS2 prepost mid-run stream reset (all-zero header at slot_seq=%u); "
                       "DiffTest cannot resync\n",
                       expected);
          fail("mid-run stream reset detected; restart fpga-host");
          return;
        }
        if (reset_retries < c2h_slot_read_retries_) {
          ++reset_retries;
          std::fprintf(stderr, "[fpga-host] GBS2 prepost slot_seq=%u returned an all-zero header (reset); retry=%u\n",
                       expected, reset_retries);
          if (!try_reg_write(GBUS_REG_C2H_CTRL, GBUS_C2H_CTRL_ENABLE)) {
            fail("re-arm write failed after reset response; slot not released");
            return;
          }
          usleep(1000);
          continue;
        }
      }
      std::fprintf(stderr,
                   "[fpga-host] GBS2 prepost invalid slot header slot_seq=%u tag=0x%08x header_seq=%u valid=%u "
                   "zero_tail=%u; slot not released\n",
                   expected, tag, header_seq, valid, zero_tail ? 1U : 0U);
      fail("invalid slot header; slot not released");
      return;
    }

    if (!got)
      break;

    if (!c2h_validate_slot_frames(slot.data(), expected, valid, frame_seq, "prepost")) {
      fail("frame validation failed; slot not released");
      return;
    }

    const size_t valid_bytes = static_cast<size_t>(valid) * GBUS_C2H_SLOT_FRAME_BYTES;
    block.assign(slot.begin() + GBUS_C2H_SLOT_HEADER_BYTES,
                 slot.begin() + GBUS_C2H_SLOT_HEADER_BYTES + static_cast<ptrdiff_t>(valid_bytes));
    if (!c2h_submit_batch(expected, std::move(block)))
      break;
    block.clear();

    const uint32_t returned = expected;
    expected = static_cast<uint32_t>(returned + 1U);
    if (!try_reg_write(GBUS_REG_C2H_AVAILABLE, returned)) {
      if (signal_num != 0)
        break;
      fail("slot return write failed; slot not released");
      return;
    }

    if (c2h_consume_verify_) {
      uint32_t next_after = 0;
      if (!try_reg_read(GBUS_REG_C2H_SLOT_NEXT_SEQ, next_after)) {
        if (signal_num != 0)
          break;
        fail("post-consume verification read failed");
        return;
      }
      if (next_after != expected) {
        if (signal_num != 0)
          break;
        std::fprintf(stderr,
                     "[fpga-host] GBS2 prepost CONSUME was not applied returned=%u expected_next=%u observed_next=%u\n",
                     returned, expected, next_after);
        fail("CONSUME was not applied");
        return;
      }
    }

    ++c2h_slot_count_;
    c2h_expected_next_seq_ = expected;
    c2h_slot_frames_ += valid;
    c2h_slot_valid_bytes_ += valid_bytes;
    c2h_slot_wire_bytes_ += GBUS_C2H_SLOT_READ_BYTES;
    c2h_slot_padding_bytes_ += GBUS_C2H_SLOT_READ_BYTES - GBUS_C2H_SLOT_HEADER_BYTES - valid_bytes;
    last_progress = Clock::now();

    const auto elapsed_ms = std::chrono::duration_cast<std::chrono::milliseconds>(Clock::now() - started).count();
    c2h_log_slot_progress(static_cast<uint64_t>(elapsed_ms), valid);
  }

  std::fprintf(stderr, "[fpga-host] GBS2 prepost receiver stopped %s after slots=%llu frames=%llu wire_bytes=%llu\n",
               c2h_slot_failed_.load(std::memory_order_acquire) ? "on error" : "cleanly",
               static_cast<unsigned long long>(c2h_slot_count_), static_cast<unsigned long long>(c2h_slot_frames_),
               static_cast<unsigned long long>(c2h_slot_wire_bytes_));
}

void GbusTransport::c2h_slot_receiver_poll() {
  using Clock = std::chrono::steady_clock;
  uint32_t expected = 0;
  uint8_t frame_seq = 0;
  const auto fail = [&](const char *reason, uint32_t published, uint32_t next) {
    std::fprintf(stderr, "[fpga-host] GBS2 poll %s slot_seq=%u published=%u next_seq=%u running=%u\n", reason, expected,
                 published, next, running_.load(std::memory_order_acquire) ? 1U : 0U);
    record_async_failure(reason);
  };

  uint32_t blocking_cycles = 0;
  uint32_t wait_cycles = 0;
  if (!try_reg_read(GBUS_REG_C2H_SLOT_NEXT_SEQ, expected) ||
      !try_reg_read(GBUS_REG_C2H_SLOT_BLOCK_CYCLES, blocking_cycles) ||
      !try_reg_read(GBUS_REG_C2H_SLOT_WAIT_CYCLES, wait_cycles)) {
    fail("initial register read failed; slot not released", 0, expected);
    return;
  }

  unsigned arm_attempts = 0;
  uint32_t ctrl = 0, status = 0;
  if (!c2h_arm_slot_capture(arm_attempts, ctrl, status)) {
    if (signal_num == 0 && running_.load(std::memory_order_acquire)) {
      std::fprintf(stderr, "[fpga-host] GBS2 poll arm timeout attempts=%u ctrl=0x%08x status=0x%08x\n", arm_attempts,
                   ctrl, status);
      fail("could not arm before slot poll; slot not released", 0, expected);
    }
    return;
  }
  std::fprintf(stderr,
               "[fpga-host] GBS2 poll receiver armed=1 arm_attempts=%u next_seq=%u "
               "blocking_cycles=%u wait_cycles=%u poll_us=%u mode=slot-poll prepost=0\n",
               arm_attempts, expected, blocking_cycles, wait_cycles, c2h_poll_us_);

  const auto started = Clock::now();
  auto last_progress = started;
  uint32_t quiet_polls = 0;
  uint32_t previous_published = 0;
  std::vector<uint8_t> slot;
  std::vector<uint8_t> block;

  while (running_.load(std::memory_order_acquire) && signal_num == 0) {
    uint32_t published = 0;
    if (!try_reg_read(GBUS_REG_C2H_AVAILABLE, published)) {
      if (!running_.load(std::memory_order_acquire) || signal_num != 0)
        break;
      fail("published-slot count read failed; slot not released", 0, expected);
      return;
    }
    if (published > GBUS_C2H_SLOT_COUNT) {
      fail("invalid published-slot count; slot not released", published, expected);
      return;
    }
    if (published != previous_published) {
      previous_published = published;
      last_progress = Clock::now();
    }

    if (published == 0) {
      ++quiet_polls;
      if ((quiet_polls & 0x3fU) == 0) {
        uint32_t cur_status = 0, cur_ctrl = 0, next = 0;
        if (!try_reg_read(GBUS_REG_C2H_STATUS, cur_status)) {
          if (!running_.load(std::memory_order_acquire) || signal_num != 0)
            break;
          fail("status read failed while idle; slot not released", published, expected);
          return;
        }
        if (!(cur_status & GBUS_C2H_STATUS_PRESENT) ||
            (cur_status & (GBUS_C2H_STATUS_FRAME_ERROR | GBUS_C2H_STATUS_PROTOCOL_ERROR))) {
          std::fprintf(stderr, "[fpga-host] GBS2 poll hardware error while idle status=0x%08x expected=%u\n",
                       cur_status, expected);
          fail("RTL reported framing/protocol error; slot not released", published, expected);
          return;
        }
        if (!try_reg_read(GBUS_REG_C2H_CTRL, cur_ctrl)) {
          if (!running_.load(std::memory_order_acquire) || signal_num != 0)
            break;
          fail("ctrl read failed while idle; slot not released", published, expected);
          return;
        }
        if (!(cur_ctrl & GBUS_C2H_CTRL_ARMED)) {
          if (c2h_slot_count_ > 0) {
            fail("mid-run stream reset detected while idle; DiffTest cannot resync, restart fpga-host", published,
                 expected);
            return;
          }
          if (!try_reg_write(GBUS_REG_C2H_CTRL, GBUS_C2H_CTRL_ENABLE)) {
            if (!running_.load(std::memory_order_acquire) || signal_num != 0)
              break;
            fail("re-arm write failed while idle; slot not released", published, expected);
            return;
          }
        }
        if (!try_reg_read(GBUS_REG_C2H_SLOT_NEXT_SEQ, next)) {
          if (!running_.load(std::memory_order_acquire) || signal_num != 0)
            break;
          fail("next_seq read failed while idle; slot not released", published, expected);
          return;
        }
        if (next != expected) {
          fail("next-sequence changed while idle; slot not released", published, next);
          return;
        }
      }
      if (c2h_idle_timeout_sec_ && Clock::now() - last_progress >= std::chrono::seconds(c2h_idle_timeout_sec_)) {
        uint32_t next = expected;
        (void)try_reg_read(GBUS_REG_C2H_SLOT_NEXT_SEQ, next);
        fail("no slot progress; slot not released", published, next);
        return;
      }
      usleep(c2h_poll_us_);
      continue;
    }
    quiet_polls = 0;

    uint32_t next = 0;
    if (!try_reg_read(GBUS_REG_C2H_SLOT_NEXT_SEQ, next)) {
      if (!running_.load(std::memory_order_acquire) || signal_num != 0)
        break;
      fail("next-sequence read failed; slot not released", published, expected);
      return;
    }
    if (next != expected) {
      fail("next-sequence mismatch; refusing to read out of order, slot not released", published, next);
      return;
    }

    const uint32_t index = expected & 1U;
    const uint64_t offset = GBUS_C2H_SLOT_APERTURE + static_cast<uint64_t>(index) * GBUS_C2H_SLOT_STRIDE;
    uint32_t valid = 0;
    bool slot_ok = false;
    for (unsigned attempt = 0; attempt <= c2h_slot_read_retries_; ++attempt) {
      const uint64_t begin = monotonic_us();
      const GbusSlotDmaStatus dma_status = c2h_slot_dma_read(offset, GBUS_C2H_SLOT_READ_BYTES, slot);
      ++c2h_dma_calls_;
      c2h_dma_us_ += monotonic_us() - begin;
      if (!running_.load(std::memory_order_acquire) || signal_num != 0)
        break;

      if (dma_status != GbusSlotDmaStatus::Ok) {
        if (dma_status == GbusSlotDmaStatus::SdkError) {
          uint32_t diag_status = 0, diag_pending = 0, diag_next = 0, diag_prod = 0;
          bool grouped = false;
          if (!c2h_slot_diagnostics(diag_status, diag_pending, diag_next, diag_prod, grouped)) {
            fail("DMA read failed and diagnostics are unavailable (disconnect?); slot not released", published, next);
            return;
          }
          if (!(diag_status & GBUS_C2H_STATUS_PRESENT) ||
              (diag_status & (GBUS_C2H_STATUS_FRAME_ERROR | GBUS_C2H_STATUS_PROTOCOL_ERROR))) {
            std::fprintf(stderr,
                         "[fpga-host] GBS2 poll hardware error diag grouped=%u status=0x%08x pending=%u "
                         "next_seq=%u prod_seq=%u\n",
                         grouped ? 1U : 0U, diag_status, diag_pending, diag_next, diag_prod);
            fail("RTL reported framing/protocol error; slot not released", diag_pending, diag_next);
            return;
          }
          if (diag_next != expected || (c2h_slot_count_ > 0 && !(diag_status & GBUS_C2H_STATUS_ENABLED))) {
            fail("RTL stream reset or sequence desync mid-run; DiffTest cannot resync, restart fpga-host", diag_pending,
                 diag_next);
            return;
          }
          if (attempt < c2h_slot_read_retries_) {
            std::fprintf(stderr,
                         "[fpga-host] GBS2 poll slot_seq=%u slot=%u DMA read failed (SLVERR/timeout), attempt=%u; "
                         "slot is kept\n",
                         expected, index, attempt + 1);
            if (c2h_slot_count_ == 0 && !(diag_status & GBUS_C2H_STATUS_ENABLED) &&
                !try_reg_write(GBUS_REG_C2H_CTRL, GBUS_C2H_CTRL_ENABLE)) {
              fail("re-arm write failed; slot not released", published, next);
              return;
            }
            usleep(1000);
            continue;
          }
        }
        fail(dma_status != GbusSlotDmaStatus::SdkError ? "local DMA-file error; slot not released"
                                                       : "DMA read failed (SLVERR/timeout); slot not released",
             published, next);
        return;
      }

      uint32_t tag = 0, header_seq = 0;
      bool zero_tail = false;
      const SlotHeaderCheck hdr = parse_slot_header(slot.data(), expected, valid, tag, header_seq, zero_tail);
      if (hdr == SlotHeaderCheck::Valid) {
        slot_ok = true;
        break;
      }
      if (hdr == SlotHeaderCheck::AllZeroReset) {
        if (c2h_slot_count_ > 0) {
          std::fprintf(stderr,
                       "[fpga-host] GBS2 poll mid-run stream reset (all-zero header at slot_seq=%u); "
                       "DiffTest cannot resync\n",
                       expected);
          fail("mid-run stream reset detected; restart fpga-host", published, next);
          return;
        }
        if (attempt < c2h_slot_read_retries_) {
          std::fprintf(stderr, "[fpga-host] GBS2 poll slot_seq=%u slot=%u returned all-zero header (reset); retrying\n",
                       expected, index);
          if (!try_reg_write(GBUS_REG_C2H_CTRL, GBUS_C2H_CTRL_ENABLE)) {
            fail("re-arm write failed after reset response; slot not released", published, next);
            return;
          }
          usleep(1000);
          continue;
        }
      }
      std::fprintf(stderr,
                   "[fpga-host] GBS2 poll invalid slot header slot_seq=%u slot=%u tag=0x%08x header_seq=%u "
                   "valid=%u zero_tail=%u\n",
                   expected, index, tag, header_seq, valid, zero_tail ? 1U : 0U);
      fail("invalid slot header; slot not released", published, next);
      return;
    }

    if (!slot_ok)
      break;

    if (!c2h_validate_slot_frames(slot.data(), expected, valid, frame_seq, "poll")) {
      fail("frame validation failed; slot not released", published, next);
      return;
    }

    const size_t valid_bytes = static_cast<size_t>(valid) * GBUS_C2H_SLOT_FRAME_BYTES;
    block.assign(slot.begin() + GBUS_C2H_SLOT_HEADER_BYTES,
                 slot.begin() + GBUS_C2H_SLOT_HEADER_BYTES + static_cast<ptrdiff_t>(valid_bytes));
    if (!c2h_submit_batch(expected, std::move(block)))
      break;
    block.clear();

    const uint32_t returned = expected;
    expected = static_cast<uint32_t>(expected + 1U);
    if (!try_reg_write(GBUS_REG_C2H_AVAILABLE, returned)) {
      if (signal_num != 0)
        break;
      fail("slot return write failed; slot not released", published, returned);
      return;
    }

    if (c2h_consume_verify_) {
      uint32_t published_after = 0, next_after = 0;
      if (!try_reg_read(GBUS_REG_C2H_AVAILABLE, published_after) ||
          !try_reg_read(GBUS_REG_C2H_SLOT_NEXT_SEQ, next_after)) {
        if (signal_num != 0)
          break;
        fail("post-consume verification read failed", published, returned);
        return;
      }
      if (next_after != expected) {
        if (signal_num != 0)
          break;
        fail("CONSUME was not applied", published_after, next_after);
        return;
      }
      if (published_after > GBUS_C2H_SLOT_COUNT) {
        fail("invalid published-slot count after CONSUME", published_after, next_after);
        return;
      }
    }

    ++c2h_slot_count_;
    c2h_expected_next_seq_ = expected;
    c2h_slot_frames_ += valid;
    c2h_slot_valid_bytes_ += valid_bytes;
    c2h_slot_wire_bytes_ += GBUS_C2H_SLOT_READ_BYTES;
    c2h_slot_padding_bytes_ += GBUS_C2H_SLOT_READ_BYTES - GBUS_C2H_SLOT_HEADER_BYTES - valid_bytes;
    last_progress = Clock::now();

    const auto elapsed_ms = std::chrono::duration_cast<std::chrono::milliseconds>(Clock::now() - started).count();
    c2h_log_slot_progress(static_cast<uint64_t>(elapsed_ms), valid);
  }

  std::fprintf(stderr, "[fpga-host] GBS2 poll receiver stopped %s after slots=%llu frames=%llu wire_bytes=%llu\n",
               c2h_slot_failed_.load(std::memory_order_acquire) ? "on error" : "cleanly",
               static_cast<unsigned long long>(c2h_slot_count_), static_cast<unsigned long long>(c2h_slot_frames_),
               static_cast<unsigned long long>(c2h_slot_wire_bytes_));
}

void GbusTransport::c2h_drain_slots() {
  using Clock = std::chrono::steady_clock;
  const auto started = Clock::now();
  const char *mode = c2h_slot_poll_ ? "slot-poll" : "slot-prepost";
  const unsigned prepost_flag = c2h_slot_poll_ ? 0U : 1U;
  std::fprintf(stderr, "[fpga-host] GBS2 receive path=%s prepost=%u\n", mode, prepost_flag);

  c2h_dispatch_stop_ = false;
  c2h_dispatch_thread_ = std::thread([this] { c2h_dispatch_worker(); });
  std::thread receiver([this] {
    if (c2h_slot_poll_)
      c2h_slot_receiver_poll();
    else
      c2h_slot_receiver_prepost();
  });
  receiver.join();
  c2h_finish_dispatch();
  c2h_slot_cleanup_dma_file();

  // On a normal (non-signal, non-failed) exit after consuming at least one
  // slot, verify once before link teardown that the stream stayed enabled and
  // RTL applied the final CONSUME.  This preserves zero steady-state status
  // reads per slot in default prepost mode while catching a silently dropped
  // final CONSUME or late mid-run stream reset after GOOD TRAP.
  if (!c2h_slot_failed_.load(std::memory_order_acquire) && signal_num == 0 && c2h_slot_count_ > 0) {
    uint32_t final_status = 0;
    uint32_t final_next = 0;
    if (!try_reg_read(GBUS_REG_C2H_SNAPSHOT, final_status) || !try_reg_read(GBUS_REG_C2H_SLOT_NEXT_SEQ, final_next)) {
      record_async_failure("final post-consume verification read failed");
    } else if (!(final_status & GBUS_C2H_STATUS_PRESENT) ||
               (final_status & (GBUS_C2H_STATUS_FRAME_ERROR | GBUS_C2H_STATUS_PROTOCOL_ERROR))) {
      std::fprintf(stderr, "[fpga-host] GBS2 final check hardware error status=0x%08x next_seq=%u expected_next=%u\n",
                   final_status, final_next, c2h_expected_next_seq_);
      record_async_failure("RTL reported framing/protocol error before shutdown");
    } else if (!(final_status & GBUS_C2H_STATUS_ENABLED) || final_next != c2h_expected_next_seq_) {
      std::fprintf(stderr,
                   "[fpga-host] GBS2 final CONSUME was not applied status=0x%08x observed_next=%u expected_next=%u\n",
                   final_status, final_next, c2h_expected_next_seq_);
      record_async_failure("final CONSUME was not applied");
    }
  }

  const auto total_ms = std::chrono::duration_cast<std::chrono::milliseconds>(Clock::now() - started).count();
  std::fprintf(stderr,
               "[fpga-host] GBUS_TIMING c2h totals frames=%llu bytes=%llu batches=%llu "
               "elapsed_ms=%lld avg_frame_us=%.1f dma_calls=%llu dma_us=%llu "
               "reg_calls=%llu reg_us=%llu block_calls=0 block_us=0 "
               "write_calls=%llu write_us=%llu dispatch_us=%llu dual_batches=0 dual_fallbacks=0 wide_batches=0 "
               "stream=1 mode=%s prepost=%u slots=%llu wire_bytes=%llu padding_bytes=%llu\n",
               static_cast<unsigned long long>(c2h_slot_frames_),
               static_cast<unsigned long long>(c2h_slot_valid_bytes_), static_cast<unsigned long long>(c2h_slot_count_),
               static_cast<long long>(total_ms),
               c2h_slot_frames_ ? static_cast<double>(total_ms) * 1000.0 / static_cast<double>(c2h_slot_frames_) : 0.0,
               static_cast<unsigned long long>(c2h_dma_calls_), static_cast<unsigned long long>(c2h_dma_us_),
               static_cast<unsigned long long>(c2h_reg_calls_), static_cast<unsigned long long>(c2h_reg_us_),
               static_cast<unsigned long long>(c2h_write_calls_), static_cast<unsigned long long>(c2h_write_us_),
               static_cast<unsigned long long>(c2h_dispatch_us_.load(std::memory_order_relaxed)), mode, prepost_flag,
               static_cast<unsigned long long>(c2h_slot_count_), static_cast<unsigned long long>(c2h_slot_wire_bytes_),
               static_cast<unsigned long long>(c2h_slot_padding_bytes_));
  std::fprintf(stderr,
               "[fpga-host] GBS2 totals slots=%llu valid_frames=%llu valid_bytes=%llu wire_bytes=%llu "
               "padding_bytes=%llu wire_efficiency=%.2f%%\n",
               static_cast<unsigned long long>(c2h_slot_count_), static_cast<unsigned long long>(c2h_slot_frames_),
               static_cast<unsigned long long>(c2h_slot_valid_bytes_),
               static_cast<unsigned long long>(c2h_slot_wire_bytes_),
               static_cast<unsigned long long>(c2h_slot_padding_bytes_),
               c2h_slot_wire_bytes_
                   ? 100.0 * static_cast<double>(c2h_slot_valid_bytes_) / static_cast<double>(c2h_slot_wire_bytes_)
                   : 0.0);

  if (c2h_slot_failed_.load(std::memory_order_acquire)) {
    std::string msg;
    {
      std::lock_guard<std::mutex> lock(fatal_error_mutex_);
      msg = fatal_error_;
    }
    fail_and_exit(msg.empty() ? "GBS2 hardware/decode error: terminating without releasing the failing slot"
                              : msg.c_str());
  }
}

// ------------------------------------------------------------------ dispatch

void GbusTransport::c2h_dispatch_range(uint32_t slot_seq, const uint8_t *packet, size_t packet_size) {
  if (packet_size % sizeof(DmaDiffPackge) != 0) {
    std::fprintf(stderr, "[fpga-host] GBS2 incomplete native record slot_seq=%u bytes=%zu\n", slot_seq, packet_size);
    record_async_failure("GBS2 incomplete native record in copied slot");
    return;
  }
  const uint64_t begin = monotonic_us();
  for (size_t offset = 0; offset < packet_size && running_.load(std::memory_order_acquire) && signal_num == 0;
       offset += sizeof(DmaDiffPackge)) {
    DmaDiffPackge record;
    std::memcpy(&record, packet + offset, sizeof(record));
#if (DMA_PACKGE_PADDING > 0)
    if (record.padding[0] > 1) {
      std::fprintf(stderr, "[fpga-host] GBS2 invalid transport padding flag=%u slot_seq=%u offset=%zu\n",
                   record.padding[0], slot_seq, offset);
      record_async_failure("GBS2 invalid transport padding flag in copied slot");
      return;
    }
#endif
    if (!dma_packet_is_padding(record))
      v_difftest_Batch(record.diff_packge);
  }
  c2h_dispatch_us_.fetch_add(monotonic_us() - begin, std::memory_order_relaxed);
}

bool GbusTransport::c2h_submit_batch(uint32_t slot_seq, std::vector<uint8_t> &&payload) {
  std::unique_lock<std::mutex> lock(c2h_dispatch_mutex_);
  c2h_dispatch_cv_.wait(lock, [this] {
    return !running_.load(std::memory_order_acquire) || signal_num != 0 ||
           c2h_dispatch_queue_.size() < c2h_dispatch_queue_limit_;
  });
  if (!running_.load(std::memory_order_acquire) || signal_num != 0)
    return false;
  c2h_dispatch_queue_.push_back(DispatchBlock{slot_seq, std::move(payload)});
  c2h_dispatch_cv_.notify_all();
  return true;
}

void GbusTransport::c2h_dispatch_worker() {
  DispatchWorkerScope worker_scope(this);
  Gbd3NativeDecoder decoder;
  for (;;) {
    DispatchBlock block;
    {
      std::unique_lock<std::mutex> lock(c2h_dispatch_mutex_);
      c2h_dispatch_cv_.wait(lock, [this] {
        return c2h_dispatch_stop_ || !running_.load(std::memory_order_acquire) || signal_num != 0 ||
               !c2h_dispatch_queue_.empty();
      });
      if (!running_.load(std::memory_order_acquire) || signal_num != 0)
        return;
      if (c2h_dispatch_queue_.empty())
        return;
      block = std::move(c2h_dispatch_queue_.front());
      c2h_dispatch_queue_.pop_front();
      c2h_dispatch_cv_.notify_all();
    }
    for (size_t offset = 0; offset < block.bytes.size() && running_.load(std::memory_order_acquire) && signal_num == 0;
         offset += GBUS_C2H_SLOT_FRAME_BYTES) {
      const uint8_t *frame = block.bytes.data() + offset;
      if (!decoder.frame(frame, [this, slot_seq = block.slot_seq](const uint8_t *native) {
            c2h_dispatch_range(slot_seq, native, Gbd3NativeDecoder::native_bytes);
          })) {
        const unsigned words = static_cast<unsigned>(frame[1]) | (static_cast<unsigned>(frame[2]) << 8);
        const bool tail_zero =
            words <= 256 && all_zero(frame + GBUS_C2H_SLOT_HEADER_BYTES + 2 * words, frame + GBUS_C2H_SLOT_FRAME_BYTES);
        std::fprintf(stderr,
                     "[fpga-host] GBS2 GBD3 decode failed slot_seq=%u block_offset=%zu seq=%u count=%u unit=%u "
                     "header_zero=%u tail_zero=%u (slot already copied/queued for return)\n",
                     block.slot_seq, offset, frame[0], words, frame[3],
                     all_zero(frame + 4, frame + GBUS_C2H_SLOT_HEADER_BYTES) ? 1U : 0U, tail_zero ? 1U : 0U);
        record_async_failure("GBS2 GBD3 decode error in copied slot");
        return;
      }
    }
  }
}

void GbusTransport::c2h_finish_dispatch() {
  if (!c2h_dispatch_thread_.joinable() || on_dispatch_thread())
    return;
  {
    std::lock_guard<std::mutex> lock(c2h_dispatch_mutex_);
    c2h_dispatch_stop_ = true;
  }
  c2h_dispatch_cv_.notify_all();
  c2h_dispatch_thread_.join();
}

// ------------------------------------------------------------------ BAR & H2C

void GbusTransport::check_bar_status(const char *op, uint64_t address) {
  std::vector<uint8_t> data;
  if (gbus_read(prototyping_, board_, fpga_, config_instance_, config_base_ + GBUS_REG_BAR_STATUS, 1, data) != 1 ||
      data.size() != 4) {
    std::fprintf(stderr, "[fpga-host] GBus BAR status read failed after %s offset=0x%llx\n", op,
                 static_cast<unsigned long long>(address));
    fail_io_or_exit("GBus BAR status read failed");
    return;
  }
  const uint32_t status = load_le32(data);
  if (!(status & GBUS_BAR_STATUS_PRESENT)) {
    std::fprintf(stderr, "[fpga-host] GBus BAR status missing PRESENT bit after %s offset=0x%llx status=0x%08x\n", op,
                 static_cast<unsigned long long>(address), status);
    fail_io_or_exit("GBus BAR status missing PRESENT bit");
    return;
  }
  if (status & (GBUS_BAR_STATUS_WR_ERR | GBUS_BAR_STATUS_RD_ERR)) {
    std::fprintf(stderr,
                 "[fpga-host] GBus BAR AXI-Lite error after %s offset=0x%llx status=0x%08x "
                 "(wr_err=%u rd_err=%u sys_rst=%u)\n",
                 op, static_cast<unsigned long long>(address), status, (status & GBUS_BAR_STATUS_WR_ERR) ? 1U : 0U,
                 (status & GBUS_BAR_STATUS_RD_ERR) ? 1U : 0U, (status & GBUS_BAR_STATUS_SYS_RST) ? 1U : 0U);
    fail_io_or_exit("GBus BAR AXI-Lite error (SLVERR/reset abort)");
  }
}

void GbusTransport::fpga_io(uint64_t address, uint32_t value) {
  std::lock_guard<std::recursive_mutex> lock(runtime_mutex_);
  if (!initialized_) {
    fail_io_or_exit("GBus fpga_io called before initialization");
    return;
  }
  auto data = store_le32(value);
  const int rc = gbus_write(prototyping_, board_, fpga_, config_instance_, config_base_ + address, 1, data);
  if (rc != 1) {
    dprintf(STDERR_FILENO, "[fpga-host] GBus register write failed offset=0x%llx\n",
            static_cast<unsigned long long>(address));
    fail_io_or_exit("GBus register write failed");
    return;
  }
  if (address <= HOST_IO_ILA_SIZE && address % 4 == 0) {
    // GeneralBD's write ACK is posted; the ordered read waits for the BAR's B
    // response and checks BAR_STATUS for any SLVERR/reset-aborted write or read.
    const uint32_t observed = fpga_io_read(address);
    if (c2h_slot_failed_.load(std::memory_order_acquire))
      return;
    if (address != HOST_IO_CFG_RESET && address != HOST_IO_MEM_INIT && address != HOST_IO_MEM_H2C &&
        observed != value) {
      std::fprintf(stderr, "[fpga-host] GBus BAR write readback mismatch offset=0x%llx wrote=0x%08x read=0x%08x\n",
                   static_cast<unsigned long long>(address), value, observed);
      fail_io_or_exit("GBus BAR write readback mismatch");
      return;
    }
  } else {
    check_bar_status("write", address);
  }
}

uint32_t GbusTransport::fpga_io_read(uint64_t address) {
  std::lock_guard<std::recursive_mutex> lock(runtime_mutex_);
  if (!initialized_) {
    fail_io_or_exit("GBus fpga_io_read called before initialization");
    return 0;
  }
  std::vector<uint8_t> data;
  if (gbus_read(prototyping_, board_, fpga_, config_instance_, config_base_ + address, 1, data) != 1 ||
      data.size() != 4) {
    std::fprintf(stderr, "[fpga-host] GBus register read failed offset=0x%llx\n",
                 static_cast<unsigned long long>(address));
    fail_io_or_exit("GBus register read failed");
    return 0;
  }
  const uint32_t value = load_le32(data);
  check_bar_status("read", address);
  return value;
}

void GbusTransport::wait_fpga_io_done(uint64_t address, const char *tag) {
  std::lock_guard<std::recursive_mutex> lock(runtime_mutex_);
  const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(60);
  uint32_t status = 0;
  do {
    status = fpga_io_read(address) & 3U;
    if (status == 2U) {
      std::fprintf(stderr, "[fpga-host] GBus %s complete (status=2)\n", tag);
      return;
    }
    if (status == 3U) {
      std::fprintf(stderr, "[fpga-host] GBus %s failed: address range exceeds AXI width\n", tag);
      fail_and_exit("GBus memory operation failed");
    }
    usleep(1000);
  } while (std::chrono::steady_clock::now() < deadline);
  std::fprintf(stderr, "[fpga-host] GBus timeout waiting for %s (last status=%u)\n", tag, status);
  fail_and_exit("GBus memory operation timed out");
}

void GbusTransport::h2c_load_workload(const void *payload, uint64_t size) {
  std::lock_guard<std::recursive_mutex> lock(runtime_mutex_);
  if (!initialized_ || !payload || !size)
    fail_and_exit("GBus DMA workload requires initialized transport and non-empty payload");
  if (size % 32 || size > std::numeric_limits<size_t>::max() || port_ != 0)
    fail_and_exit("GBus padded H2C payload must be 32-byte aligned on port 0");

  const uint64_t chunk = h2c_chunk_bytes_;
  const uint64_t window_space = GBUS_C2H_SLOT_APERTURE - ddr_base_;
  const uint64_t stream_window = (window_space / chunk) * chunk;
  if (stream_window == 0)
    fail_and_exit("GBus H2C window below C2H aperture is smaller than one chunk");
  uint8_t verify_fpga = 0;
  if (h2c_verify_) {
    if (ddr_base_ != 0) {
      fail_and_exit(
          "GBUS_H2C_VERIFY=1 requires GBUS_DDR_BASE=0 (sequential H2CAXIs2Mem always loads from DDR offset 0)");
    }
    const char *vf = std::getenv("GBUS_H2C_VERIFY_FPGA");
    if (!vf || !*vf) {
      fail_and_exit(
          "GBUS_H2C_VERIFY=1 requires GBUS_H2C_VERIFY_FPGA targeting a readable DDR port "
          "(U_GBUS_H2C_AXIS is write-only)");
    }
    verify_fpga = static_cast<uint8_t>(env_u64("GBUS_H2C_VERIFY_FPGA", 0, 255));
    if (size > window_space)
      fail_and_exit("GBus H2C readback verification requires payload <= port-0 space below C2H aperture");
  }

  const auto *bytes = static_cast<const uint8_t *>(payload);
  const auto h2c_begin = std::chrono::steady_clock::now();
  uint64_t h2c_requests = 0;
  for (uint64_t offset = 0; offset < size; offset += chunk) {
    const size_t count = static_cast<size_t>((size - offset) < chunk ? (size - offset) : chunk);
    // H2CAXIs2Mem ignores AXI addresses and streams sequentially into physical
    // DRAM from 0x80000000.  In non-verify mode, wrap port-0 offsets inside
    // [ddr_base_, GBUS_C2H_SLOT_APERTURE) so >251 MiB images load cleanly.
    // In verify mode, keep linear offsets matching the readback address map.
    const uint64_t wire_offset = h2c_verify_ ? (ddr_base_ + offset) : (ddr_base_ + (offset % stream_window));
    std::vector<uint8_t> data(bytes + offset, bytes + offset + count);
    if (gbus_dma_write(prototyping_, board_, h2c_dma_fpga_, ddr_instance_, wire_offset, count, channel_, port_, data) !=
        1) {
      std::fprintf(stderr, "[fpga-host] GBus DMA workload write failed offset=0x%llx wire=0x%llx size=%zu\n",
                   static_cast<unsigned long long>(offset), static_cast<unsigned long long>(wire_offset), count);
      fail_and_exit("GBus DMA workload write failed");
    }
    ++h2c_requests;
  }
  if (timing_) {
    const auto h2c_us =
        std::chrono::duration_cast<std::chrono::microseconds>(std::chrono::steady_clock::now() - h2c_begin).count();
    std::fprintf(stderr,
                 "[fpga-host] GBUS_TIMING h2c bytes=%llu chunk=%llu requests=%llu elapsed_us=%lld avg_us=%.1f\n",
                 static_cast<unsigned long long>(size), static_cast<unsigned long long>(chunk),
                 static_cast<unsigned long long>(h2c_requests), static_cast<long long>(h2c_us),
                 h2c_requests ? static_cast<double>(h2c_us) / static_cast<double>(h2c_requests) : 0.0);
  }

  if (h2c_verify_) {
    // Wait for H2CAXIs2Mem to flush the streamed workload to DDR before reading
    // back from the explicit readable DDR endpoint.  Read-only check: sequential
    // H2CAXIs2Mem cannot patch individual addresses in place.
    wait_fpga_io_done(HOST_IO_MEM_H2C, "memory H2C load");
    constexpr uint64_t verify_chunk = 1ULL << 18; // 256 KiB, under 0x7FFFF cap
    for (uint64_t offset = 0; offset < size; offset += verify_chunk) {
      const size_t count = static_cast<size_t>((size - offset) < verify_chunk ? (size - offset) : verify_chunk);
      std::vector<uint8_t> back;
      if (gbus_dma_read(prototyping_, board_, verify_fpga, ddr_instance_, ddr_base_ + offset, count, channel_, port_,
                        back) != 1 ||
          back.size() != count) {
        std::fprintf(stderr, "[fpga-host] GBus H2C readback failed fpga=%u offset=0x%llx size=%zu actual=%zu\n",
                     verify_fpga, static_cast<unsigned long long>(offset), count, back.size());
        fail_and_exit("GBus H2C readback read failed");
      }
      if (!std::equal(back.begin(), back.end(), bytes + offset)) {
        size_t first_diff = 0;
        while (first_diff < count && back[first_diff] == bytes[offset + first_diff])
          ++first_diff;
        std::fprintf(stderr,
                     "[fpga-host] GBus H2C readback mismatch fpga=%u offset=0x%llx expected=0x%02x got=0x%02x\n",
                     verify_fpga, static_cast<unsigned long long>(offset + first_diff), bytes[offset + first_diff],
                     back[first_diff]);
        fail_and_exit("GBus H2C readback mismatch");
      }
    }
    std::fprintf(stderr, "[fpga-host] GBus H2C readback verified fpga=%u bytes=%llu\n", verify_fpga,
                 static_cast<unsigned long long>(size));
  }

  std::fprintf(stderr, "[fpga-host] GBus DMA workload queued %llu bytes\n", static_cast<unsigned long long>(size));
}

void GbusTransport::validate_guest_ram(uint64_t base, uint64_t size) const {
  (void)base;
  (void)size;
}
