#ifndef ISA_FIELDS_H
#define ISA_FIELDS_H

#include <stdbool.h>
#include <stdint.h>

static inline uint16_t isa_pack_u4(uint16_t x) { return x & 0x000F; }

static inline uint16_t isa_pack_u8(uint16_t x) { return x & 0x00FF; }

static inline uint16_t isa_pack_s8(int16_t x) { return ((uint16_t)x) & 0x00FF; }

static inline int16_t isa_sign_extend_8(uint16_t x) {
  uint16_t low = x & 0x00FF;
  return (int16_t)((low & 0x0080) ? (low | 0xFF00) : low);
}

static inline int16_t isa_unpack_s8(uint16_t inst) {
  return isa_sign_extend_8(inst & 0x00FF);
}

static inline bool isa_fits_s8(int v) { return v >= -128 && v <= 127; }

#endif
