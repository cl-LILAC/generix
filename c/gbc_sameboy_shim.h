/*
 * Generix Game Boy / Game Boy Color SameBoy C11 Shim (ABI v1)
 *
 * Thin, self-contained C11 interface wrapping libsameboy for SBCL (sb-alien).
 * All pixel buffers use Generix's native little-endian premultiplied BGRA8888
 * uint32_t layout: 0xFF000000 | (R << 16) | (G << 8) | B.
 *
 * Non-blocking design: breakpoints and watchpoints are checked in C callbacks
 * installed on SameBoy (execution / read / write) and set an internal stop
 * latch without blocking on stdin. Stepping functions check the latch and
 * return a structured gx_gbc_stop_info_t immediately.
 */

#ifndef GENERIX_GBC_SAMEBOY_SHIM_H
#define GENERIX_GBC_SAMEBOY_SHIM_H

#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

#define GX_GBC_SHIM_ABI_VERSION 1u

#define GX_GBC_SCREEN_W   160u
#define GX_GBC_SCREEN_H   144u
#define GX_GBC_TILESET_W  256u  /* 2 banks x 16 tiles x 8px (CGB); left 128px on DMG */
#define GX_GBC_TILESET_H  192u  /* 24 rows x 8px = 384 tiles per bank */
#define GX_GBC_TILEMAP_W  256u  /* 32x32 tiles */
#define GX_GBC_TILEMAP_H  256u
#define GX_GBC_OAM_COUNT  40u
#define GX_GBC_MAX_BREAKPOINTS 128u
#define GX_GBC_MAX_WATCHPOINTS 64u

/* Model selection */
enum gx_gbc_model {
    GX_GBC_MODEL_CGB_E   = 0,
    GX_GBC_MODEL_CGB_C   = 1,
    GX_GBC_MODEL_DMG_B   = 2,
    GX_GBC_MODEL_MGB     = 3,
    GX_GBC_MODEL_AGB_A   = 4
};

/* Joypad bitmask (matches SameBoy GB_key_mask_t) */
enum gx_gbc_key_mask {
    GX_GBC_KEY_RIGHT  = (1u << 0),
    GX_GBC_KEY_LEFT   = (1u << 1),
    GX_GBC_KEY_UP     = (1u << 2),
    GX_GBC_KEY_DOWN   = (1u << 3),
    GX_GBC_KEY_A      = (1u << 4),
    GX_GBC_KEY_B      = (1u << 5),
    GX_GBC_KEY_SELECT = (1u << 6),
    GX_GBC_KEY_START  = (1u << 7)
};

/* Memory regions for direct reads/writes */
enum gx_gbc_region {
    GX_GBC_REGION_BUS      = 0, /* 16-bit CPU address space (safe read / bus write) */
    GX_GBC_REGION_ROM      = 1, /* Cartridge ROM bytes */
    GX_GBC_REGION_WRAM     = 2, /* Work RAM (all banks linear: 8 KiB DMG / 32 KiB CGB) */
    GX_GBC_REGION_VRAM     = 3, /* Video RAM (all banks linear: 8 KiB DMG / 16 KiB CGB) */
    GX_GBC_REGION_OAM      = 4, /* 160 bytes OAM */
    GX_GBC_REGION_HRAM     = 5, /* 127 bytes HRAM */
    GX_GBC_REGION_IO       = 6, /* 128 bytes I/O registers */
    GX_GBC_REGION_CART_RAM = 7, /* External SRAM */
    GX_GBC_REGION_BGP      = 8, /* 64 bytes CGB BG palette RAM */
    GX_GBC_REGION_OBP      = 9  /* 64 bytes CGB OBJ palette RAM */
};

/* Stop reason returned by step functions */
enum gx_gbc_stop_reason {
    GX_GBC_STOP_NONE             = 0,
    GX_GBC_STOP_FRAME            = 1,
    GX_GBC_STOP_STEP             = 2,
    GX_GBC_STOP_SCANLINE         = 3,
    GX_GBC_STOP_BREAKPOINT       = 4,
    GX_GBC_STOP_WATCHPOINT_READ  = 5,
    GX_GBC_STOP_WATCHPOINT_WRITE = 6,
    GX_GBC_STOP_CYCLE_LIMIT      = 7,
    GX_GBC_STOP_ERROR            = 8
};

/* Watchpoint flags */
enum gx_gbc_watch_flags {
    GX_GBC_WATCH_READ  = (1u << 0),
    GX_GBC_WATCH_WRITE = (1u << 1)
};

/* Palette modes for tileset/tilemap debug rendering */
enum gx_gbc_palette_mode {
    GX_GBC_PAL_NONE = 0,
    GX_GBC_PAL_BG   = 1,
    GX_GBC_PAL_OBJ  = 2,
    GX_GBC_PAL_AUTO = 3
};

/* Snapshot of CPU + key hardware state (POD, flat C ABI) */
typedef struct gx_gbc_cpu_state {
    uint16_t af;
    uint16_t bc;
    uint16_t de;
    uint16_t hl;
    uint16_t sp;
    uint16_t pc;

    uint8_t  ime;
    uint8_t  halted;
    uint8_t  cgb_mode;
    uint8_t  double_speed;

    uint16_t rom_bank;
    uint16_t rom0_bank;
    uint8_t  vram_bank;
    uint8_t  wram_bank;
    uint8_t  sram_bank;
    uint8_t  ly;

    uint8_t  lcdc;
    uint8_t  stat;
    uint8_t  scx;
    uint8_t  scy;
    uint8_t  wx;
    uint8_t  wy;
    uint8_t  if_reg;
    uint8_t  ie_reg;

    uint64_t total_cycles;  /* 8 MHz SameBoy ticks accumulated */
    uint64_t frame_count;
    double   frame_cpu_usage;
    double   second_cpu_usage;
} gx_gbc_cpu_state_t;

/* Stop event details after any step call */
typedef struct gx_gbc_stop_info {
    uint32_t reason;        /* enum gx_gbc_stop_reason */
    int32_t  bp_id;         /* breakpoint or watchpoint ID, or -1 */
    uint16_t pc;
    uint16_t addr;          /* target address for watchpoint/breakpoint */
    uint16_t bank;          /* active bank at stop */
    uint8_t  value;         /* byte read/written for watchpoint, or opcode */
    uint8_t  reserved;
    uint64_t cycles_run;    /* cycles executed in this call */
} gx_gbc_stop_info_t;

/* Compact OAM sprite info (without the 512B per-sprite image; pixels fetched separately if needed) */
typedef struct gx_gbc_oam_entry {
    uint8_t  index;
    uint8_t  x;
    uint8_t  y;
    uint8_t  tile;
    uint8_t  flags;
    uint8_t  height;        /* 8 or 16 */
    uint8_t  obscured;      /* 1 if obscured by 10-sprites-per-line limit */
    uint8_t  reserved;
    uint16_t oam_addr;
    uint16_t reserved2;
} gx_gbc_oam_entry_t;

/* Opaque handle */
typedef struct gx_gbc_instance gx_gbc_t;

/* ABI & lifecycle */
uint32_t gx_gbc_abi_version(void);
gx_gbc_t *gx_gbc_create(int32_t model);
void gx_gbc_destroy(gx_gbc_t *ctx);

/* Boot ROM & Cartridge ROM loading (return 0 on success, negative errno/code on error) */
int32_t gx_gbc_load_boot_rom(gx_gbc_t *ctx, const char *path);
int32_t gx_gbc_load_boot_rom_buffer(gx_gbc_t *ctx, const uint8_t *buf, size_t len);
int32_t gx_gbc_load_rom(gx_gbc_t *ctx, const char *path);
int32_t gx_gbc_load_rom_buffer(gx_gbc_t *ctx, const uint8_t *buf, size_t len);
int32_t gx_gbc_load_symbols(gx_gbc_t *ctx, const char *path);
void    gx_gbc_reset(gx_gbc_t *ctx, int32_t quick);
void    gx_gbc_switch_model(gx_gbc_t *ctx, int32_t model);

/* ROM metadata */
int32_t  gx_gbc_get_rom_title(gx_gbc_t *ctx, char *out_buf, size_t cap);
uint32_t gx_gbc_get_rom_crc32(gx_gbc_t *ctx);
int32_t  gx_gbc_get_model(gx_gbc_t *ctx);
int32_t  gx_gbc_is_cgb_mode(gx_gbc_t *ctx);

/* Execution (all populate *out_stop if non-NULL and return stop reason) */
/* Only use with two freshly loaded private cores, stepped exclusively as a pair. */
int32_t gx_gbc_link_step(gx_gbc_t *a, gx_gbc_t *b, uint32_t frames, int32_t connected);
uint64_t gx_gbc_link_bits(gx_gbc_t *ctx);
uint32_t gx_gbc_step_instruction(gx_gbc_t *ctx, gx_gbc_stop_info_t *out_stop);
uint32_t gx_gbc_step_frame(gx_gbc_t *ctx, gx_gbc_stop_info_t *out_stop);
uint32_t gx_gbc_step_frames(gx_gbc_t *ctx, uint32_t count, gx_gbc_stop_info_t *out_stop);
uint32_t gx_gbc_step_scanline(gx_gbc_t *ctx, gx_gbc_stop_info_t *out_stop);
uint32_t gx_gbc_run_until_break(gx_gbc_t *ctx, uint64_t max_cycles, gx_gbc_stop_info_t *out_stop);

/* Input */
void     gx_gbc_set_key_mask(gx_gbc_t *ctx, uint8_t mask);
uint8_t  gx_gbc_get_key_mask(gx_gbc_t *ctx);

/* CPU & Hardware state */
int32_t  gx_gbc_get_cpu_state(gx_gbc_t *ctx, gx_gbc_cpu_state_t *out_state);

/* Memory access */
uint8_t  gx_gbc_read_u8(gx_gbc_t *ctx, uint16_t addr);
void     gx_gbc_write_u8(gx_gbc_t *ctx, uint16_t addr, uint8_t val);
int32_t  gx_gbc_read_region(gx_gbc_t *ctx, int32_t region, uint32_t offset,
                            uint8_t *out_buf, uint32_t len);
int32_t  gx_gbc_write_region(gx_gbc_t *ctx, int32_t region, uint32_t offset,
                             const uint8_t *in_buf, uint32_t len);
uint32_t gx_gbc_region_size(gx_gbc_t *ctx, int32_t region);

/* Graphics & debug surfaces (all BGRA8888 uint32_t) */
const uint32_t *gx_gbc_framebuffer_ptr(gx_gbc_t *ctx);
int32_t gx_gbc_draw_tileset(gx_gbc_t *ctx, uint32_t *out_bgra,
                            int32_t palette_mode, uint8_t palette_index);
int32_t gx_gbc_draw_tilemap(gx_gbc_t *ctx, uint32_t *out_bgra,
                            int32_t palette_mode, uint8_t palette_index,
                            int32_t map_select, int32_t tileset_select);
int32_t gx_gbc_get_oam(gx_gbc_t *ctx, gx_gbc_oam_entry_t *out_entries,
                       uint32_t max_entries, uint8_t *out_obj_height);
int32_t gx_gbc_get_palettes_bgra(gx_gbc_t *ctx, uint32_t *out_bg32, uint32_t *out_obj32);

/* Zero-allocation integer-scaled clipped BGRA8888 blit into a Generix rgba-canvas */
void gx_gbc_blit_scaled(const uint32_t *src_bgra, int32_t src_w, int32_t src_h,
                        uint32_t *dst_bgra, int32_t dst_w, int32_t dst_h,
                        int32_t dst_x, int32_t dst_y, int32_t scale,
                        int32_t clip_x0, int32_t clip_y0, int32_t clip_x1, int32_t clip_y1);

/* Non-blocking breakpoints & watchpoints (bank < 0 matches any bank) */
int32_t gx_gbc_bp_add(gx_gbc_t *ctx, uint16_t addr, int32_t bank);
int32_t gx_gbc_bp_remove(gx_gbc_t *ctx, int32_t bp_id);
void    gx_gbc_bp_clear(gx_gbc_t *ctx);

int32_t gx_gbc_wp_add(gx_gbc_t *ctx, uint16_t addr, uint16_t len, uint32_t flags);
int32_t gx_gbc_wp_remove(gx_gbc_t *ctx, int32_t wp_id);
void    gx_gbc_wp_clear(gx_gbc_t *ctx);

/* Save states (in-memory buffers and file paths) */
size_t  gx_gbc_save_state_size(gx_gbc_t *ctx);
int32_t gx_gbc_save_state_to_buffer(gx_gbc_t *ctx, uint8_t *out_buf, size_t cap);
int32_t gx_gbc_load_state_from_buffer(gx_gbc_t *ctx, const uint8_t *buf, size_t len);
int32_t gx_gbc_save_state_file(gx_gbc_t *ctx, const char *path);
int32_t gx_gbc_load_state_file(gx_gbc_t *ctx, const char *path);

/* SameBoy built-in textual debugger command + captured log output */
int32_t gx_gbc_exec_debugger_cmd(gx_gbc_t *ctx, const char *cmd, char *out_buf, size_t cap);
int32_t gx_gbc_drain_log(gx_gbc_t *ctx, char *out_buf, size_t cap);

/* Bulk bus read (for high-FPS Blinkenlights / memory heatmaps) */
int32_t gx_gbc_read_bus_slice(gx_gbc_t *ctx, uint16_t start_addr,
                              uint8_t *out_buf, uint32_t len);

/* Stereo 48 kHz APU Audio Ring Buffer, Optional Native Sink & Channel Levels */
uint32_t gx_gbc_audio_sample_rate(gx_gbc_t *ctx);
uint32_t gx_gbc_audio_available_frames(gx_gbc_t *ctx);
uint32_t gx_gbc_drain_audio(gx_gbc_t *ctx, int16_t *out_stereo, uint32_t max_frames);
void     gx_gbc_clear_audio(gx_gbc_t *ctx);
int32_t  gx_gbc_audio_start(gx_gbc_t *ctx);
void     gx_gbc_audio_stop(gx_gbc_t *ctx);
int32_t  gx_gbc_audio_running(gx_gbc_t *ctx);
void     gx_gbc_set_audio_muted(gx_gbc_t *ctx, int32_t muted);
int32_t  gx_gbc_get_audio_muted(gx_gbc_t *ctx);
int32_t  gx_gbc_get_apu_levels(gx_gbc_t *ctx, uint8_t out_levels[4]);

/* Battery-backed Cartridge SRAM (.sav) persistence */
int32_t  gx_gbc_battery_size(gx_gbc_t *ctx);
int32_t  gx_gbc_load_battery(gx_gbc_t *ctx, const char *path);
int32_t  gx_gbc_save_battery(gx_gbc_t *ctx, const char *path);

/* Code/Data Logger (CDL) per-ROM-byte flags & API (additive ABI v1) */
enum gx_gbc_cdl_flags {
    GX_GBC_CDL_CODE        = 0x01u,
    GX_GBC_CDL_DATA        = 0x02u,
    GX_GBC_CDL_TARGET      = 0x04u,
    GX_GBC_CDL_ENTRY       = 0x08u,
    GX_GBC_CDL_BANK_SWITCH = 0x10u
};

int32_t  gx_gbc_cdl_start(gx_gbc_t *ctx);
void     gx_gbc_cdl_stop(gx_gbc_t *ctx);
void     gx_gbc_cdl_reset(gx_gbc_t *ctx);
int32_t  gx_gbc_cdl_active(gx_gbc_t *ctx);
uint32_t gx_gbc_cdl_size(gx_gbc_t *ctx);
int32_t  gx_gbc_cdl_copy(gx_gbc_t *ctx, uint8_t *out_flags, uint32_t cap);

/* Deterministic power-on RAM/OAM PRNG seeding (for lockstep diffing) */
void     gx_gbc_seed_random(uint64_t seed);

/* PPU layer visibility mask (additive ABI v1) */
enum gx_gbc_layer_flags {
    GX_GBC_LAYER_BG     = 1u,
    GX_GBC_LAYER_OBJ    = 2u,
    GX_GBC_LAYER_WINDOW = 4u,
    GX_GBC_LAYER_ALL    = 7u
};

void     gx_gbc_set_layer_mask(gx_gbc_t *ctx, uint32_t mask);
uint32_t gx_gbc_get_layer_mask(gx_gbc_t *ctx);

/* VRAM Tile Write-Provenance Tracker (additive ABI v1, Wave 7) */
#define GX_GBC_VRAM_TILE_SLOTS 768u /* 2 banks x 384 tiles ($8000-$97FF) */

enum gx_gbc_vram_write_kind {
    GX_GBC_VRAM_WRITE_NONE = 0,
    GX_GBC_VRAM_WRITE_CPU  = 1,
    GX_GBC_VRAM_WRITE_GDMA = 2,
    GX_GBC_VRAM_WRITE_HDMA = 3
};

typedef struct gx_gbc_vram_prov {
    uint16_t pc;       /* CPU PC performing direct write or triggering HDMA5 */
    uint16_t rom_bank; /* Active ROM bank for PC (CPU) or DMA source (GDMA/HDMA) */
    uint16_t dma_src;  /* Source address for GDMA/HDMA (0 for direct CPU writes) */
    uint8_t  kind;     /* enum gx_gbc_vram_write_kind */
    uint8_t  valid;    /* 1 if populated since reset/load, else 0 */
} gx_gbc_vram_prov_t;

int32_t  gx_gbc_vram_prov_start(gx_gbc_t *ctx);
void     gx_gbc_vram_prov_stop(gx_gbc_t *ctx);
void     gx_gbc_vram_prov_reset(gx_gbc_t *ctx);
int32_t  gx_gbc_vram_prov_active(gx_gbc_t *ctx);
int32_t  gx_gbc_vram_prov_get(gx_gbc_t *ctx, uint8_t vram_bank, uint16_t tile_idx,
                              gx_gbc_vram_prov_t *out_entry);

#ifdef __cplusplus
}
#endif

#endif /* GENERIX_GBC_SAMEBOY_SHIM_H */
