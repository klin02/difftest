/***************************************************************************************
 * Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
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
#ifndef __H2C_SPARSE_H__
#define __H2C_SPARSE_H__

#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <stdexcept>
#include <vector>

namespace h2c_sparse {

constexpr uint32_t MAGIC = 0x48324353u; // "H2CS"
constexpr uint32_t OP_END = 0u;
constexpr uint32_t OP_WRITE_RAW = 1u;
constexpr uint32_t OP_ZERO_FILL = 2u;

constexpr size_t PAGE_BYTES = 4096u;
constexpr uint64_t MAX_RAW_CHUNK_BYTES = 64ull * 1024ull * 1024ull;     // 64 MiB
constexpr uint64_t MAX_ZERO_CHUNK_BYTES = 1024ull * 1024ull * 1024ull;  // 1 GiB
constexpr size_t STAGE_BYTES = 4ull * 1024ull * 1024ull;                // 4 MiB (matches relay MAX_BLOCK)

struct Stats {
  uint64_t image_bytes = 0;
  uint64_t ram_bytes = 0;
  uint64_t wire_bytes = 0;
  uint64_t raw_bytes = 0;
  uint64_t zero_fill_bytes = 0;
  uint64_t raw_cmds = 0;
  uint64_t zero_cmds = 0;
  uint64_t end_cmds = 0;
  double elapsed_ms = 0.0;
};

inline void put_le32(uint8_t *dst, uint32_t val) {
  dst[0] = static_cast<uint8_t>(val & 0xffu);
  dst[1] = static_cast<uint8_t>((val >> 8) & 0xffu);
  dst[2] = static_cast<uint8_t>((val >> 16) & 0xffu);
  dst[3] = static_cast<uint8_t>((val >> 24) & 0xffu);
}

inline void put_le64(uint8_t *dst, uint64_t val) {
  for (int i = 0; i < 8; ++i) {
    dst[i] = static_cast<uint8_t>((val >> (8 * i)) & 0xffu);
  }
}

inline uint32_t get_le32(const uint8_t *src) {
  return static_cast<uint32_t>(src[0]) | (static_cast<uint32_t>(src[1]) << 8) |
         (static_cast<uint32_t>(src[2]) << 16) | (static_cast<uint32_t>(src[3]) << 24);
}

inline uint64_t get_le64(const uint8_t *src) {
  uint64_t val = 0;
  for (int i = 0; i < 8; ++i) {
    val |= static_cast<uint64_t>(src[i]) << (8 * i);
  }
  return val;
}

inline void encode_header(uint8_t *dst, size_t axis_bytes, uint32_t op, uint64_t byte_offset, uint64_t byte_len) {
  std::memset(dst, 0, axis_bytes);
  put_le32(dst + 0, op);
  put_le32(dst + 4, MAGIC);
  put_le64(dst + 8, byte_offset);
  put_le64(dst + 16, byte_len);
}

inline bool is_region_all_zero(const uint8_t *ptr, size_t nbytes) {
  size_t i = 0;
  uint64_t acc = 0;
  for (; i + 64 <= nbytes; i += 64) {
    uint64_t w0, w1, w2, w3, w4, w5, w6, w7;
    std::memcpy(&w0, ptr + i, 8);
    std::memcpy(&w1, ptr + i + 8, 8);
    std::memcpy(&w2, ptr + i + 16, 8);
    std::memcpy(&w3, ptr + i + 24, 8);
    std::memcpy(&w4, ptr + i + 32, 8);
    std::memcpy(&w5, ptr + i + 40, 8);
    std::memcpy(&w6, ptr + i + 48, 8);
    std::memcpy(&w7, ptr + i + 56, 8);
    acc |= (w0 | w1 | w2 | w3 | w4 | w5 | w6 | w7);
    if (acc != 0)
      return false;
  }
  for (; i + 8 <= nbytes; i += 8) {
    uint64_t w;
    std::memcpy(&w, ptr + i, 8);
    if (w != 0)
      return false;
  }
  for (; i < nbytes; ++i) {
    if (ptr[i] != 0)
      return false;
  }
  return true;
}

template <typename EmitFn>
inline Stats encode_stream(
    const void *payload,
    uint64_t size,
    uint64_t ram_size,
    bool zero_tail,
    size_t axis_bytes,
    EmitFn &&emit) {
  if (axis_bytes < 32 || (axis_bytes % 32) != 0) {
    throw std::invalid_argument("sparse H2C axis_bytes must be a multiple of 32 and >= 32");
  }
  if (size == 0 || payload == nullptr) {
    throw std::invalid_argument("sparse H2C requires non-null payload and non-zero size");
  }
  if ((size % axis_bytes) != 0) {
    throw std::invalid_argument("sparse H2C size must be aligned to axis_bytes");
  }
  if (zero_tail && (ram_size < size || (ram_size % axis_bytes) != 0)) {
    throw std::invalid_argument("sparse H2C ram_size must be >= size and aligned to axis_bytes when zero_tail=true");
  }

  const auto t0 = std::chrono::steady_clock::now();
  const auto *base = static_cast<const uint8_t *>(payload);

  Stats stats;
  stats.image_bytes = size;
  stats.ram_bytes = ram_size;

  std::vector<uint8_t> stage;
  stage.reserve(STAGE_BYTES);
  std::vector<uint8_t> hdr(axis_bytes, 0);

  auto flush_stage = [&](bool is_last_flush) {
    if (!stage.empty()) {
      emit(stage.data(), stage.size(), is_last_flush);
      stage.clear();
    }
  };

  auto append_bytes = [&](const uint8_t *src, size_t len) {
    if (len == 0)
      return;
    if (len >= STAGE_BYTES) {
      flush_stage(false);
      size_t off = 0;
      while (off < len) {
        size_t chunk = std::min<size_t>(STAGE_BYTES, len - off);
        emit(src + off, chunk, false);
        off += chunk;
      }
      return;
    }
    if (stage.size() + len > STAGE_BYTES) {
      flush_stage(false);
    }
    stage.insert(stage.end(), src, src + len);
  };

  auto emit_zero_fill = [&](uint64_t offset, uint64_t total_len) {
    while (total_len > 0) {
      uint64_t chunk = std::min<uint64_t>(MAX_ZERO_CHUNK_BYTES, total_len);
      encode_header(hdr.data(), axis_bytes, OP_ZERO_FILL, offset, chunk);
      append_bytes(hdr.data(), axis_bytes);
      stats.wire_bytes += axis_bytes;
      stats.zero_fill_bytes += chunk;
      stats.zero_cmds += 1;
      offset += chunk;
      total_len -= chunk;
    }
  };

  auto emit_write_raw = [&](uint64_t offset, uint64_t total_len) {
    while (total_len > 0) {
      uint64_t chunk = std::min<uint64_t>(MAX_RAW_CHUNK_BYTES, total_len);
      encode_header(hdr.data(), axis_bytes, OP_WRITE_RAW, offset, chunk);
      append_bytes(hdr.data(), axis_bytes);
      append_bytes(base + offset, static_cast<size_t>(chunk));
      stats.wire_bytes += axis_bytes + chunk;
      stats.raw_bytes += chunk;
      stats.raw_cmds += 1;
      offset += chunk;
      total_len -= chunk;
    }
  };

  bool in_run = false;
  bool run_is_zero = false;
  uint64_t run_start = 0;
  uint64_t run_len = 0;

  for (uint64_t off = 0; off < size;) {
    const size_t step = static_cast<size_t>(std::min<uint64_t>(PAGE_BYTES, size - off));
    const bool page_zero = is_region_all_zero(base + off, step);
    if (!in_run) {
      in_run = true;
      run_is_zero = page_zero;
      run_start = off;
      run_len = step;
    } else if (page_zero == run_is_zero) {
      run_len += step;
    } else {
      if (run_is_zero) {
        emit_zero_fill(run_start, run_len);
      } else {
        emit_write_raw(run_start, run_len);
      }
      run_is_zero = page_zero;
      run_start = off;
      run_len = step;
    }
    off += step;
  }

  if (in_run) {
    if (run_is_zero) {
      uint64_t total_zero = run_len;
      if (zero_tail && ram_size > size) {
        total_zero += (ram_size - size);
      }
      emit_zero_fill(run_start, total_zero);
    } else {
      emit_write_raw(run_start, run_len);
      if (zero_tail && ram_size > size) {
        emit_zero_fill(size, ram_size - size);
      }
    }
  } else if (zero_tail && ram_size > size) {
    emit_zero_fill(size, ram_size - size);
  }

  encode_header(hdr.data(), axis_bytes, OP_END, 0, 0);
  append_bytes(hdr.data(), axis_bytes);
  stats.wire_bytes += axis_bytes;
  stats.end_cmds += 1;
  flush_stage(true);

  const auto t1 = std::chrono::steady_clock::now();
  stats.elapsed_ms = std::chrono::duration<double, std::milli>(t1 - t0).count();
  return stats;
}

} // namespace h2c_sparse

#endif // __H2C_SPARSE_H__
