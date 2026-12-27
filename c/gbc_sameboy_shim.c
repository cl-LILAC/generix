/*
 * Generix Game Boy / Game Boy Color SameBoy C11 Shim (ABI v1)
 *
 * Implements c/gbc_sameboy_shim.h against SameBoy's Core headers.
 * Compiles cleanly under:
 *   gcc -std=c11 -O2 -g -fPIC -Wall -Wextra -Werror -I<SameBoy>/Core -c c/gbc_sameboy_shim.c
 */

#define _POSIX_C_SOURCE 200809L

#include "gbc_sameboy_shim.h"

#include <dlfcn.h>
#include <errno.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "gb.h"
#include "random.h"

#define GX_GBC_LOG_BUF_SIZE     65536u
#define GX_GBC_MAX_FRAME_CYC    4000000ull
#define GX_GBC_MAX_LINE_CYC     280896ull
#define GX_GBC_DEFAULT_RUN_CYC  1404480ull
#define GX_GBC_AUDIO_RATE       48000u
#define GX_GBC_AUDIO_RING_FRAMES 8192u /* power of 2 (~170 ms @ 48 kHz) */
#define GX_GBC_AUDIO_RING_MASK   (GX_GBC_AUDIO_RING_FRAMES - 1u)

typedef struct {
    int32_t  id;
    uint16_t addr;
    int32_t  bank; /* < 0 matches any bank */
    bool     active;
} gx_gbc_bp_t;

typedef struct {
    int32_t  id;
    uint16_t addr;
    uint16_t len;
    uint32_t flags; /* GX_GBC_WATCH_READ | GX_GBC_WATCH_WRITE */
    bool     active;
} gx_gbc_wp_t;

struct gx_gbc_instance {
    GB_gameboy_t *gb;
    gx_gbc_t *link_peer;
    uint64_t link_due, link_bits;
    bool link_bit;

    /* Native 160x144 premultiplied BGRA8888 framebuffer */
    uint32_t framebuffer[GX_GBC_SCREEN_W * GX_GBC_SCREEN_H];

    /* Cached input & execution counters */
    uint8_t  key_mask;
    uint64_t total_cycles;
    uint64_t frame_count;

    /* Non-blocking stop latch & stepping guard */
    bool               stepping_active;
    bool               vblank_seen;
    bool               stop_latched;
    gx_gbc_stop_info_t stop_info;

    /* Breakpoint & watchpoint tables */
    gx_gbc_bp_t breakpoints[GX_GBC_MAX_BREAKPOINTS];
    uint32_t    bp_count;
    int32_t     next_bp_id;

    gx_gbc_wp_t watchpoints[GX_GBC_MAX_WATCHPOINTS];
    uint32_t    wp_read_count;
    uint32_t    wp_write_count;
    int32_t     next_wp_id;

    /* Internal log ring/buffer + active debugger command capture */
    char   log_buf[GX_GBC_LOG_BUF_SIZE];
    size_t log_len;

    char  *cmd_capture_buf;
    size_t cmd_capture_cap;
    size_t cmd_capture_len;

    /* Lock-free SPSC 48 kHz stereo PCM audio ring buffer + optional PulseAudio/PipeWire sink */
    int16_t         audio_ring[GX_GBC_AUDIO_RING_FRAMES * 2u];
    atomic_uint     audio_read_pos;
    atomic_uint     audio_write_pos;
    atomic_int      audio_muted;
    atomic_int      audio_running;
    atomic_int      audio_stop_req;
    atomic_int      audio_clear_req;
    atomic_int      audio_sleeping;
    pthread_mutex_t audio_wake_mu;
    pthread_cond_t  audio_wake_cv;
    bool            audio_sync_init;
    bool            audio_cond_monotonic;
    pthread_t       audio_thread;
    bool            audio_thread_spawned;
    void           *pa_stream;

    /* Code/Data Logger (CDL) per-ROM-byte flags */
    uint8_t *cdl_flags;
    uint32_t cdl_size;
    uint32_t cdl_last_exec_off;
    bool     cdl_active;
    bool     cdl_has_last_exec;

    /* PPU layer visibility mask (GX_GBC_LAYER_BG | OBJ | WINDOW) */
    uint32_t layer_mask;

    /* VRAM Tile Write-Provenance Tracker (2 banks x 384 tiles = 768 slots) */
    gx_gbc_vram_prov_t vram_prov[GX_GBC_VRAM_TILE_SLOTS];
    bool               vram_prov_active;
};

/* -------------------------------------------------------------------------
 * Helpers & Model/Enum Mapping
 * ------------------------------------------------------------------------- */

static GB_model_t gx_model_to_gb(int32_t model)
{
    switch (model) {
        case GX_GBC_MODEL_CGB_E: return GB_MODEL_CGB_E;
        case GX_GBC_MODEL_CGB_C: return GB_MODEL_CGB_C;
        case GX_GBC_MODEL_DMG_B: return GB_MODEL_DMG_B;
        case GX_GBC_MODEL_MGB:   return GB_MODEL_MGB;
        case GX_GBC_MODEL_AGB_A: return GB_MODEL_AGB_A;
        default:                 return GB_MODEL_CGB_E;
    }
}

static int32_t gx_gb_to_model(GB_model_t model)
{
    switch (model) {
        case GB_MODEL_CGB_E: return GX_GBC_MODEL_CGB_E;
        case GB_MODEL_CGB_C: return GX_GBC_MODEL_CGB_C;
        case GB_MODEL_DMG_B: return GX_GBC_MODEL_DMG_B;
        case GB_MODEL_MGB:   return GX_GBC_MODEL_MGB;
        case GB_MODEL_AGB_A: return GX_GBC_MODEL_AGB_A;
        default:
            if ((model & GB_MODEL_FAMILY_MASK) == GB_MODEL_DMG_FAMILY) {
                return GX_GBC_MODEL_DMG_B;
            }
            if ((model & GB_MODEL_FAMILY_MASK) == GB_MODEL_MGB_FAMILY) {
                return GX_GBC_MODEL_MGB;
            }
            return GX_GBC_MODEL_CGB_E;
    }
}

static GB_palette_type_t gx_map_palette_mode(int32_t mode)
{
    switch (mode) {
        case GX_GBC_PAL_NONE: return GB_PALETTE_NONE;
        case GX_GBC_PAL_BG:   return GB_PALETTE_BACKGROUND;
        case GX_GBC_PAL_OBJ:  return GB_PALETTE_OAM;
        case GX_GBC_PAL_AUTO: return GB_PALETTE_AUTO;
        default:              return GB_PALETTE_NONE;
    }
}

static GB_map_type_t gx_map_tilemap_select(int32_t sel)
{
    switch (sel) {
        case 1:
        case 0x9800: return GB_MAP_9800;
        case 2:
        case 0x9C00: return GB_MAP_9C00;
        default:     return GB_MAP_AUTO;
    }
}

static GB_tileset_type_t gx_map_tileset_select(int32_t sel)
{
    switch (sel) {
        case 1:
        case 0x8800: return GB_TILESET_8800;
        case 2:
        case 0x8000: return GB_TILESET_8000;
        default:     return GB_TILESET_AUTO;
    }
}

static int32_t gx_normalize_err(int ret)
{
    if (ret == 0) {
        return 0;
    }
    return (ret > 0) ? -ret : ret;
}

static void gx_clear_framebuffer(gx_gbc_t *ctx)
{
    const size_t n = (size_t)GX_GBC_SCREEN_W * (size_t)GX_GBC_SCREEN_H;
    for (size_t i = 0; i < n; i++) {
        ctx->framebuffer[i] = 0xFF000000u;
    }
}

static uint16_t gx_active_bank_for_addr(gx_gbc_t *ctx, uint16_t addr)
{
    size_t sz = 0;
    uint16_t bank = 0;
    if (addr < 0x4000u) {
        if (GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_ROM0, &sz, &bank) && sz > 0) {
            return bank;
        }
        return 0;
    }
    if (addr < 0x8000u) {
        if (GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_ROM, &sz, &bank) && sz > 0) {
            return bank;
        }
        return 1;
    }
    if (addr < 0xA000u) {
        GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_VRAM, &sz, &bank);
        return bank;
    }
    if (addr < 0xC000u) {
        if (GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_CART_RAM, &sz, &bank) && sz > 0) {
            return bank;
        }
        return 0;
    }
    if (addr >= 0xD000u && addr < 0xE000u) {
        GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_RAM, &sz, &bank);
        return bank;
    }
    return 0;
}

/* -------------------------------------------------------------------------
 * SameBoy Callbacks
 * ------------------------------------------------------------------------- */

static uint32_t gx_rgb_encode_bgra(GB_gameboy_t *gb, uint8_t r, uint8_t g, uint8_t b)
{
    (void)gb;
    return 0xFF000000u | ((uint32_t)r << 16) | ((uint32_t)g << 8) | (uint32_t)b;
}

static char *gx_null_input_cb(GB_gameboy_t *gb)
{
    (void)gb;
    return NULL;
}

static void gx_vblank_cb(GB_gameboy_t *gb, GB_vblank_type_t type)
{
    (void)type;
    gx_gbc_t *ctx = (gx_gbc_t *)GB_get_user_data(gb);
    if (!ctx) {
        return;
    }
    ctx->vblank_seen = true;
    ctx->frame_count++;
}

static void gx_audio_wake(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->audio_sync_init) {
        return;
    }
    pthread_mutex_lock(&ctx->audio_wake_mu);
    pthread_cond_signal(&ctx->audio_wake_cv);
    pthread_mutex_unlock(&ctx->audio_wake_mu);
}

static void gx_sample_cb(GB_gameboy_t *gb, GB_sample_t *sample)
{
    gx_gbc_t *ctx = (gx_gbc_t *)GB_get_user_data(gb);
    if (!ctx || !sample) {
        return;
    }
    unsigned int w = atomic_load_explicit(&ctx->audio_write_pos, memory_order_relaxed);
    unsigned int r = atomic_load_explicit(&ctx->audio_read_pos, memory_order_acquire);
    if ((w - r) >= GX_GBC_AUDIO_RING_FRAMES) {
        /* Strict SPSC invariant: producer never mutates audio_read_pos; drop newest when full. */
        return;
    }
    unsigned int slot = (w & GX_GBC_AUDIO_RING_MASK) * 2u;
    if (atomic_load_explicit(&ctx->audio_muted, memory_order_relaxed)) {
        ctx->audio_ring[slot]      = 0;
        ctx->audio_ring[slot + 1u] = 0;
    } else {
        ctx->audio_ring[slot]      = sample->left;
        ctx->audio_ring[slot + 1u] = sample->right;
    }
    atomic_store_explicit(&ctx->audio_write_pos, w + 1u, memory_order_seq_cst);
    if (atomic_load_explicit(&ctx->audio_sleeping, memory_order_seq_cst)) {
        gx_audio_wake(ctx);
    }
}

static void gx_append_log(char *buf, size_t cap, size_t *len, const char *str)
{
    if (!buf || cap <= 1 || !str) {
        return;
    }
    size_t slen = strlen(str);
    if (slen == 0) {
        return;
    }
    size_t max_data = cap - 1;
    if (slen >= max_data) {
        memcpy(buf, str + (slen - max_data), max_data);
        *len = max_data;
        buf[max_data] = '\0';
        return;
    }
    if (*len + slen > max_data) {
        size_t drop = (*len + slen) - max_data;
        memmove(buf, buf + drop, *len - drop);
        *len -= drop;
    }
    memcpy(buf + *len, str, slen);
    *len += slen;
    buf[*len] = '\0';
}

static void gx_log_cb(GB_gameboy_t *gb, const char *string, GB_log_attributes_t attributes)
{
    (void)attributes;
    gx_gbc_t *ctx = (gx_gbc_t *)GB_get_user_data(gb);
    if (!ctx || !string) {
        return;
    }
    if (ctx->cmd_capture_buf && ctx->cmd_capture_cap > 0) {
        gx_append_log(ctx->cmd_capture_buf, ctx->cmd_capture_cap,
                      &ctx->cmd_capture_len, string);
    } else {
        gx_append_log(ctx->log_buf, sizeof(ctx->log_buf),
                      &ctx->log_len, string);
    }
}

static const uint8_t k_gx_sm83_insn_len[256] = {
    /* 0x00 */ 1,3,1,1,1,1,2,1, 3,1,1,1,1,1,2,1,
    /* 0x10 */ 2,3,1,1,1,1,2,1, 2,1,1,1,1,1,2,1,
    /* 0x20 */ 2,3,1,1,1,1,2,1, 2,1,1,1,1,1,2,1,
    /* 0x30 */ 2,3,1,1,1,1,2,1, 2,1,1,1,1,1,2,1,
    /* 0x40 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x50 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x60 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x70 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x80 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x90 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0xA0 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0xB0 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0xC0 */ 1,1,3,3,3,1,2,1, 1,1,3,2,3,3,2,1,
    /* 0xD0 */ 1,1,3,1,3,1,2,1, 1,1,3,1,3,1,2,1,
    /* 0xE0 */ 2,1,1,1,1,1,2,1, 2,1,3,1,1,1,2,1,
    /* 0xF0 */ 2,1,1,1,1,1,2,1, 2,1,3,1,1,1,2,1
};

static bool gx_boot_rom_mapped(GB_gameboy_t *gb)
{
    /* SameBoy tracks boot_rom_finished internally (never writing io_registers[0x50]);
     * GB_safe_read_memory(gb, 0xFF50) returns (0xFE | gb->boot_rom_finished). */
    return (GB_safe_read_memory(gb, 0xFF50u) & 1u) == 0u;
}

static void gx_cdl_free(gx_gbc_t *ctx)
{
    if (!ctx) {
        return;
    }
    free(ctx->cdl_flags);
    ctx->cdl_flags = NULL;
    ctx->cdl_size = 0u;
    ctx->cdl_last_exec_off = 0u;
    ctx->cdl_active = false;
    ctx->cdl_has_last_exec = false;
}

static bool gx_cdl_rom_offset(gx_gbc_t *ctx, uint16_t addr, uint32_t *out_off)
{
    if (!ctx || !ctx->gb || !ctx->cdl_flags || ctx->cdl_size == 0u || addr >= 0x8000u) {
        return false;
    }
    if (gx_boot_rom_mapped(ctx->gb) &&
        (addr < 0x0100u || (addr >= 0x0200u && addr < 0x0900u))) {
        return false;
    }
    uint16_t bank = gx_active_bank_for_addr(ctx, addr);
    uint32_t base_off = (addr < 0x4000u)
        ? (((uint32_t)bank * 0x4000u) + (uint32_t)addr)
        : (((uint32_t)bank * 0x4000u) + (uint32_t)(addr - 0x4000u));
    *out_off = base_off % ctx->cdl_size;
    return true;
}

static void gx_cdl_record_exec(gx_gbc_t *ctx, GB_gameboy_t *gb, uint16_t address, uint8_t opcode)
{
    uint32_t rom_off = 0u;
    if (!gx_cdl_rom_offset(ctx, address, &rom_off)) {
        ctx->cdl_has_last_exec = false;
        return;
    }
    ctx->cdl_last_exec_off = rom_off;
    ctx->cdl_has_last_exec = true;

    uint8_t flags = (uint8_t)GX_GBC_CDL_CODE;
    if (address == 0x0100u || address == 0x0040u || address == 0x0048u ||
        address == 0x0050u || address == 0x0058u || address == 0x0060u) {
        flags |= (uint8_t)GX_GBC_CDL_ENTRY;
    }
    ctx->cdl_flags[rom_off] |= flags;

    uint8_t insn_len = k_gx_sm83_insn_len[opcode];
    uint32_t window_end = (address < 0x4000u) ? 0x4000u : 0x8000u;
    for (uint8_t k = 1u; k < insn_len; k++) {
        uint32_t op_addr = (uint32_t)address + (uint32_t)k;
        if (op_addr < window_end) {
            uint32_t op_off = (rom_off + (uint32_t)k) % ctx->cdl_size;
            ctx->cdl_flags[op_off] |= (uint8_t)GX_GBC_CDL_CODE;
        }
    }

    /* Record branch / jump / call / RST target markers when target lies in ROM */
    if (opcode == 0xC2u || opcode == 0xC3u || opcode == 0xCAu ||
        opcode == 0xD2u || opcode == 0xDAu ||
        opcode == 0xC4u || opcode == 0xCCu || opcode == 0xCDu ||
        opcode == 0xD4u || opcode == 0xDCu) {
        uint8_t lo = GB_safe_read_memory(gb, (uint16_t)(address + 1u));
        uint8_t hi = GB_safe_read_memory(gb, (uint16_t)(address + 2u));
        uint16_t target = (uint16_t)((uint16_t)lo | ((uint16_t)hi << 8));
        uint32_t target_off = 0u;
        if (target < 0x8000u && gx_cdl_rom_offset(ctx, target, &target_off)) {
            uint8_t tflags = (uint8_t)GX_GBC_CDL_TARGET;
            if (opcode == 0xC4u || opcode == 0xCCu || opcode == 0xCDu ||
                opcode == 0xD4u || opcode == 0xDCu) {
                tflags |= (uint8_t)GX_GBC_CDL_ENTRY;
            }
            ctx->cdl_flags[target_off] |= tflags;
        }
    } else if (opcode == 0x18u || opcode == 0x20u || opcode == 0x28u ||
               opcode == 0x30u || opcode == 0x38u) {
        int32_t rel = (int32_t)(int8_t)GB_safe_read_memory(gb, (uint16_t)(address + 1u));
        uint16_t target = (uint16_t)((int32_t)address + 2 + rel);
        uint32_t target_off = 0u;
        if (target < 0x8000u && gx_cdl_rom_offset(ctx, target, &target_off)) {
            ctx->cdl_flags[target_off] |= (uint8_t)GX_GBC_CDL_TARGET;
        }
    } else if ((opcode & 0xC7u) == 0xC7u) {
        uint16_t target = (uint16_t)(opcode & 0x38u);
        uint32_t target_off = 0u;
        if (gx_cdl_rom_offset(ctx, target, &target_off)) {
            ctx->cdl_flags[target_off] |= (uint8_t)(GX_GBC_CDL_TARGET | GX_GBC_CDL_ENTRY);
        }
    }
}

static void gx_cdl_record_read(gx_gbc_t *ctx, GB_gameboy_t *gb, uint16_t addr)
{
    if (addr >= 0x8000u) {
        return;
    }
    /* SameBoy increments PC before calling read_memory_callback on opcode/operand fetches */
    const GB_registers_t *regs = GB_get_registers(gb);
    if (regs && regs->pc == (uint16_t)(addr + 1u)) {
        return;
    }
    uint32_t rom_off = 0u;
    if (gx_cdl_rom_offset(ctx, addr, &rom_off)) {
        if (!(ctx->cdl_flags[rom_off] & GX_GBC_CDL_CODE)) {
            ctx->cdl_flags[rom_off] |= (uint8_t)GX_GBC_CDL_DATA;
        }
    }
}

static void gx_cdl_record_write(gx_gbc_t *ctx, uint16_t addr)
{
    if (addr >= 0x2000u && addr < 0x4000u &&
        ctx->cdl_has_last_exec && ctx->cdl_flags &&
        ctx->cdl_last_exec_off < ctx->cdl_size) {
        ctx->cdl_flags[ctx->cdl_last_exec_off] |= (uint8_t)GX_GBC_CDL_BANK_SWITCH;
    }
}

static void gx_vram_prov_record_write(gx_gbc_t *ctx, GB_gameboy_t *gb, uint16_t addr, uint8_t data)
{
    if (!ctx || !gb || gx_boot_rom_mapped(gb)) {
        return;
    }
    if (addr >= 0x8000u && addr < 0x9800u) {
        uint16_t vbank = gx_active_bank_for_addr(ctx, 0x8000u) & 1u;
        uint16_t tidx = (uint16_t)((addr - 0x8000u) >> 4);
        uint32_t slot = (uint32_t)vbank * 384u + (uint32_t)tidx;
        if (slot < GX_GBC_VRAM_TILE_SLOTS) {
            const GB_registers_t *regs = GB_get_registers(gb);
            uint16_t pc = regs ? regs->pc : 0u;
            ctx->vram_prov[slot].pc       = pc;
            ctx->vram_prov[slot].rom_bank = gx_active_bank_for_addr(ctx, pc);
            ctx->vram_prov[slot].dma_src  = 0u;
            ctx->vram_prov[slot].kind     = (uint8_t)GX_GBC_VRAM_WRITE_CPU;
            ctx->vram_prov[slot].valid    = 1u;
        }
    } else if (addr == 0xFF55u) {
        uint8_t h1 = GB_safe_read_memory(gb, 0xFF51u);
        uint8_t h2 = GB_safe_read_memory(gb, 0xFF52u);
        uint8_t h3 = GB_safe_read_memory(gb, 0xFF53u);
        uint8_t h4 = GB_safe_read_memory(gb, 0xFF54u);
        uint16_t src = (uint16_t)(((uint16_t)h1 << 8) | (uint16_t)(h2 & 0xF0u));
        uint16_t dst = (uint16_t)(0x8000u | (((uint16_t)(h3 & 0x1Fu)) << 8) | (uint16_t)(h4 & 0xF0u));
        uint32_t blocks = (uint32_t)(data & 0x7Fu) + 1u;
        uint8_t kind = (data & 0x80u)
            ? (uint8_t)GX_GBC_VRAM_WRITE_HDMA
            : (uint8_t)GX_GBC_VRAM_WRITE_GDMA;
        uint16_t vbank = gx_active_bank_for_addr(ctx, 0x8000u) & 1u;
        const GB_registers_t *regs = GB_get_registers(gb);
        uint16_t pc = regs ? regs->pc : 0u;
        for (uint32_t b = 0; b < blocks; b++) {
            uint32_t d = (uint32_t)dst + (b << 4);
            if (d < 0x8000u || d >= 0x9800u) {
                continue;
            }
            uint16_t tidx = (uint16_t)((d - 0x8000u) >> 4);
            uint32_t slot = (uint32_t)vbank * 384u + (uint32_t)tidx;
            if (slot < GX_GBC_VRAM_TILE_SLOTS) {
                uint16_t s = (uint16_t)(src + (uint16_t)(b << 4));
                ctx->vram_prov[slot].pc       = pc;
                ctx->vram_prov[slot].rom_bank = gx_active_bank_for_addr(ctx, s);
                ctx->vram_prov[slot].dma_src  = s;
                ctx->vram_prov[slot].kind     = kind;
                ctx->vram_prov[slot].valid    = 1u;
            }
        }
    }
}

static void gx_exec_cb(GB_gameboy_t *gb, uint16_t address, uint8_t opcode)
{
    gx_gbc_t *ctx = (gx_gbc_t *)GB_get_user_data(gb);
    if (!ctx) {
        return;
    }
    if (ctx->cdl_active) {
        gx_cdl_record_exec(ctx, gb, address, opcode);
    }
    if (!ctx->stepping_active || ctx->stop_latched || ctx->bp_count == 0) {
        return;
    }
    for (uint32_t i = 0; i < GX_GBC_MAX_BREAKPOINTS; i++) {
        const gx_gbc_bp_t *bp = &ctx->breakpoints[i];
        if (!bp->active || bp->addr != address) {
            continue;
        }
        uint16_t bank = gx_active_bank_for_addr(ctx, address);
        if (bp->bank >= 0 && (uint16_t)bp->bank != bank) {
            continue;
        }
        ctx->stop_latched = true;
        ctx->stop_info.reason = GX_GBC_STOP_BREAKPOINT;
        ctx->stop_info.bp_id = bp->id;
        ctx->stop_info.pc = address;
        ctx->stop_info.addr = address;
        ctx->stop_info.bank = bank;
        ctx->stop_info.value = opcode;
        ctx->stop_info.reserved = 0;
        return;
    }
}

static uint8_t gx_read_mem_cb(GB_gameboy_t *gb, uint16_t addr, uint8_t data)
{
    gx_gbc_t *ctx = (gx_gbc_t *)GB_get_user_data(gb);
    if (!ctx) {
        return data;
    }
    if (ctx->cdl_active) {
        gx_cdl_record_read(ctx, gb, addr);
    }
    if (!ctx->stepping_active || ctx->stop_latched || ctx->wp_read_count == 0) {
        return data;
    }
    uint32_t a32 = (uint32_t)addr;
    for (uint32_t i = 0; i < GX_GBC_MAX_WATCHPOINTS; i++) {
        const gx_gbc_wp_t *wp = &ctx->watchpoints[i];
        if (!wp->active || !(wp->flags & GX_GBC_WATCH_READ)) {
            continue;
        }
        uint32_t start = (uint32_t)wp->addr;
        uint32_t end = start + (uint32_t)wp->len;
        if (a32 >= start && a32 < end) {
            const GB_registers_t *regs = GB_get_registers(gb);
            ctx->stop_latched = true;
            ctx->stop_info.reason = GX_GBC_STOP_WATCHPOINT_READ;
            ctx->stop_info.bp_id = wp->id;
            ctx->stop_info.pc = regs ? regs->pc : 0;
            ctx->stop_info.addr = addr;
            ctx->stop_info.bank = gx_active_bank_for_addr(ctx, addr);
            ctx->stop_info.value = data;
            ctx->stop_info.reserved = 0;
            break;
        }
    }
    return data;
}

static bool gx_write_mem_cb(GB_gameboy_t *gb, uint16_t addr, uint8_t data)
{
    gx_gbc_t *ctx = (gx_gbc_t *)GB_get_user_data(gb);
    if (!ctx) {
        return true;
    }
    if (ctx->cdl_active) {
        gx_cdl_record_write(ctx, addr);
    }
    if (ctx->vram_prov_active) {
        gx_vram_prov_record_write(ctx, gb, addr, data);
    }
    if (!ctx->stepping_active || ctx->stop_latched || ctx->wp_write_count == 0) {
        return true;
    }
    uint32_t a32 = (uint32_t)addr;
    for (uint32_t i = 0; i < GX_GBC_MAX_WATCHPOINTS; i++) {
        const gx_gbc_wp_t *wp = &ctx->watchpoints[i];
        if (!wp->active || !(wp->flags & GX_GBC_WATCH_WRITE)) {
            continue;
        }
        uint32_t start = (uint32_t)wp->addr;
        uint32_t end = start + (uint32_t)wp->len;
        if (a32 >= start && a32 < end) {
            const GB_registers_t *regs = GB_get_registers(gb);
            ctx->stop_latched = true;
            ctx->stop_info.reason = GX_GBC_STOP_WATCHPOINT_WRITE;
            ctx->stop_info.bp_id = wp->id;
            ctx->stop_info.pc = regs ? regs->pc : 0;
            ctx->stop_info.addr = addr;
            ctx->stop_info.bank = gx_active_bank_for_addr(ctx, addr);
            ctx->stop_info.value = data;
            ctx->stop_info.reserved = 0;
            break;
        }
    }
    return true;
}

static void gx_sync_callbacks(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->gb) {
        return;
    }
    GB_set_execution_callback(ctx->gb, (ctx->bp_count > 0 || ctx->cdl_active) ? gx_exec_cb : NULL);
    GB_set_read_memory_callback(ctx->gb, (ctx->wp_read_count > 0 || ctx->cdl_active) ? gx_read_mem_cb : NULL);
    GB_set_write_memory_callback(ctx->gb, (ctx->wp_write_count > 0 || ctx->cdl_active || ctx->vram_prov_active) ? gx_write_mem_cb : NULL);
}

static void gx_apply_layer_mask(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->gb) {
        return;
    }
    GB_set_background_rendering_disabled(ctx->gb, (ctx->layer_mask & GX_GBC_LAYER_BG) == 0u);
    GB_set_object_rendering_disabled(ctx->gb, (ctx->layer_mask & GX_GBC_LAYER_OBJ) == 0u);
}

static uint32_t gx_finalize_stop(gx_gbc_t *ctx, uint32_t default_reason,
                                 uint64_t cycles_run, gx_gbc_stop_info_t *out_stop)
{
    if (ctx->stop_latched) {
        ctx->stop_info.cycles_run = cycles_run;
        if (out_stop) {
            *out_stop = ctx->stop_info;
        }
        return ctx->stop_info.reason;
    }

    gx_gbc_stop_info_t info;
    memset(&info, 0, sizeof(info));
    const GB_registers_t *regs = GB_get_registers(ctx->gb);
    uint16_t pc = regs ? regs->pc : 0;
    info.reason = default_reason;
    info.bp_id = -1;
    info.pc = pc;
    info.addr = pc;
    info.bank = gx_active_bank_for_addr(ctx, pc);
    info.value = GB_safe_read_memory(ctx->gb, pc);
    info.cycles_run = cycles_run;
    if (out_stop) {
        *out_stop = info;
    }
    return default_reason;
}

/* -------------------------------------------------------------------------
 * ABI & Lifecycle
 * ------------------------------------------------------------------------- */

uint32_t gx_gbc_abi_version(void)
{
    return GX_GBC_SHIM_ABI_VERSION;
}

gx_gbc_t *gx_gbc_create(int32_t model)
{
    gx_gbc_t *ctx = (gx_gbc_t *)calloc(1, sizeof(*ctx));
    if (!ctx) {
        return NULL;
    }
    ctx->gb = GB_alloc();
    if (!ctx->gb) {
        free(ctx);
        return NULL;
    }

    GB_init(ctx->gb, gx_model_to_gb(model));
    GB_set_user_data(ctx->gb, ctx);

    /* Never block on stdin; keep SameBoy's interactive REPL disabled */
    GB_set_input_callback(ctx->gb, gx_null_input_cb);
    GB_set_async_input_callback(ctx->gb, NULL);
    GB_set_log_callback(ctx->gb, gx_log_cb);
    GB_debugger_set_disabled(ctx->gb, true);

    /* Configure Generix BGRA8888 pixel pipeline & deterministic stepping */
    GB_set_rgb_encode_callback(ctx->gb, gx_rgb_encode_bgra);
    GB_set_border_mode(ctx->gb, GB_BORDER_NEVER);
    GB_set_color_correction_mode(ctx->gb, GB_COLOR_CORRECTION_MODERN_BALANCED);
    GB_set_pixels_output(ctx->gb, ctx->framebuffer);
    GB_set_vblank_callback(ctx->gb, gx_vblank_cb);
    GB_set_sample_rate(ctx->gb, GX_GBC_AUDIO_RATE);
    GB_set_highpass_filter_mode(ctx->gb, GB_HIGHPASS_ACCURATE);
    GB_apu_set_sample_callback(ctx->gb, gx_sample_cb);
    GB_set_turbo_mode(ctx->gb, true, true);
    GB_set_turbo_cap(ctx->gb, 0.0);
    GB_set_emulate_joypad_bouncing(ctx->gb, false);

    atomic_init(&ctx->audio_read_pos, 0u);
    atomic_init(&ctx->audio_write_pos, 0u);
    atomic_init(&ctx->audio_muted, 0);
    atomic_init(&ctx->audio_running, 0);
    atomic_init(&ctx->audio_stop_req, 0);
    atomic_init(&ctx->audio_clear_req, 0);
    atomic_init(&ctx->audio_sleeping, 0);

    if (pthread_mutex_init(&ctx->audio_wake_mu, NULL) != 0) {
        GB_dealloc(ctx->gb);
        free(ctx);
        return NULL;
    }
    pthread_condattr_t cattr;
    bool cattr_ok = (pthread_condattr_init(&cattr) == 0);
    bool mono_ok = false;
    if (cattr_ok) {
        mono_ok = (pthread_condattr_setclock(&cattr, CLOCK_MONOTONIC) == 0);
    }
    int cv_rc = pthread_cond_init(&ctx->audio_wake_cv, cattr_ok ? &cattr : NULL);
    if (cattr_ok) {
        pthread_condattr_destroy(&cattr);
    }
    if (cv_rc != 0) {
        pthread_mutex_destroy(&ctx->audio_wake_mu);
        GB_dealloc(ctx->gb);
        free(ctx);
        return NULL;
    }
    ctx->audio_cond_monotonic = mono_ok;
    ctx->audio_sync_init = true;

    ctx->next_bp_id = 1;
    ctx->next_wp_id = 1;
    ctx->layer_mask = GX_GBC_LAYER_ALL;
    gx_apply_layer_mask(ctx);
    gx_clear_framebuffer(ctx);
    return ctx;
}

void gx_gbc_destroy(gx_gbc_t *ctx)
{
    if (!ctx) {
        return;
    }
    gx_gbc_audio_stop(ctx);
    if (ctx->audio_sync_init) {
        pthread_cond_destroy(&ctx->audio_wake_cv);
        pthread_mutex_destroy(&ctx->audio_wake_mu);
        ctx->audio_sync_init = false;
    }
    gx_cdl_free(ctx);
    if (ctx->gb) {
        GB_dealloc(ctx->gb);
        ctx->gb = NULL;
    }
    free(ctx);
}

/* -------------------------------------------------------------------------
 * Boot ROM & Cartridge ROM Loading
 * ------------------------------------------------------------------------- */

int32_t gx_gbc_load_boot_rom(gx_gbc_t *ctx, const char *path)
{
    if (!ctx || !ctx->gb || !path) {
        return -EINVAL;
    }
    return gx_normalize_err(GB_load_boot_rom(ctx->gb, path));
}

int32_t gx_gbc_load_boot_rom_buffer(gx_gbc_t *ctx, const uint8_t *buf, size_t len)
{
    if (!ctx || !ctx->gb || (!buf && len > 0)) {
        return -EINVAL;
    }
    GB_load_boot_rom_from_buffer(ctx->gb, buf, len);
    return 0;
}

int32_t gx_gbc_load_rom(gx_gbc_t *ctx, const char *path)
{
    if (!ctx || !ctx->gb || !path) {
        return -EINVAL;
    }
    int ret = GB_load_rom(ctx->gb, path);
    if (ret != 0) {
        return gx_normalize_err(ret);
    }
    GB_reset(ctx->gb);
    gx_cdl_free(ctx);
    memset(ctx->vram_prov, 0, sizeof(ctx->vram_prov));
    gx_sync_callbacks(ctx);
    gx_apply_layer_mask(ctx);
    ctx->total_cycles = 0;
    ctx->frame_count = 0;
    ctx->stop_latched = false;
    ctx->vblank_seen = false;
    gx_clear_framebuffer(ctx);
    return 0;
}

int32_t gx_gbc_load_rom_buffer(gx_gbc_t *ctx, const uint8_t *buf, size_t len)
{
    if (!ctx || !ctx->gb || !buf || len == 0) {
        return -EINVAL;
    }
    GB_load_rom_from_buffer(ctx->gb, buf, len);
    GB_reset(ctx->gb);
    gx_cdl_free(ctx);
    memset(ctx->vram_prov, 0, sizeof(ctx->vram_prov));
    gx_sync_callbacks(ctx);
    gx_apply_layer_mask(ctx);
    ctx->total_cycles = 0;
    ctx->frame_count = 0;
    ctx->stop_latched = false;
    ctx->vblank_seen = false;
    gx_clear_framebuffer(ctx);
    return 0;
}

int32_t gx_gbc_load_symbols(gx_gbc_t *ctx, const char *path)
{
    if (!ctx || !ctx->gb || !path) {
        return -EINVAL;
    }
    FILE *f = fopen(path, "rb");
    if (!f) {
        int e = errno;
        return e > 0 ? -e : -ENOENT;
    }
    fclose(f);
    GB_debugger_load_symbol_file(ctx->gb, path);
    return 0;
}

void gx_gbc_reset(gx_gbc_t *ctx, int32_t quick)
{
    if (!ctx || !ctx->gb) {
        return;
    }
    if (quick) {
        GB_quick_reset(ctx->gb);
    } else {
        GB_reset(ctx->gb);
    }
    memset(ctx->vram_prov, 0, sizeof(ctx->vram_prov));
    gx_apply_layer_mask(ctx);
    ctx->total_cycles = 0;
    ctx->frame_count = 0;
    ctx->stop_latched = false;
    ctx->vblank_seen = false;
    gx_clear_framebuffer(ctx);
}

void gx_gbc_switch_model(gx_gbc_t *ctx, int32_t model)
{
    if (!ctx || !ctx->gb) {
        return;
    }
    GB_switch_model_and_reset(ctx->gb, gx_model_to_gb(model));
    GB_set_border_mode(ctx->gb, GB_BORDER_NEVER);
    GB_set_color_correction_mode(ctx->gb, GB_COLOR_CORRECTION_MODERN_BALANCED);
    GB_set_pixels_output(ctx->gb, ctx->framebuffer);
    GB_set_rgb_encode_callback(ctx->gb, gx_rgb_encode_bgra);
    GB_set_sample_rate(ctx->gb, GX_GBC_AUDIO_RATE);
    GB_set_highpass_filter_mode(ctx->gb, GB_HIGHPASS_ACCURATE);
    GB_apu_set_sample_callback(ctx->gb, gx_sample_cb);
    gx_gbc_clear_audio(ctx);
    gx_sync_callbacks(ctx);
    gx_apply_layer_mask(ctx);
    ctx->total_cycles = 0;
    ctx->frame_count = 0;
    ctx->stop_latched = false;
    ctx->vblank_seen = false;
    gx_clear_framebuffer(ctx);
}

/* -------------------------------------------------------------------------
 * ROM Metadata
 * ------------------------------------------------------------------------- */

int32_t gx_gbc_get_rom_title(gx_gbc_t *ctx, char *out_buf, size_t cap)
{
    if (!ctx || !ctx->gb || !out_buf || cap == 0) {
        return -EINVAL;
    }
    size_t rom_size = 0;
    void *rom = GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_ROM, &rom_size, NULL);
    if (!rom || rom_size < 0x150u) {
        out_buf[0] = '\0';
        return 0;
    }
    char title[24];
    memset(title, 0, sizeof(title));
    GB_get_rom_title(ctx->gb, title);
    size_t len = strlen(title);
    if (len >= cap) {
        len = cap - 1;
    }
    memcpy(out_buf, title, len);
    out_buf[len] = '\0';
    return (int32_t)len;
}

uint32_t gx_gbc_get_rom_crc32(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->gb) {
        return 0u;
    }
    size_t rom_size = 0;
    void *rom = GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_ROM, &rom_size, NULL);
    if (!rom || rom_size == 0) {
        return 0u;
    }
    return GB_get_rom_crc32(ctx->gb);
}

int32_t gx_gbc_get_model(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->gb) {
        return GX_GBC_MODEL_CGB_E;
    }
    return gx_gb_to_model(GB_get_model(ctx->gb));
}

int32_t gx_gbc_is_cgb_mode(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->gb) {
        return 0;
    }
    return GB_is_cgb_in_cgb_mode(ctx->gb) ? 1 : 0;
}

/* -------------------------------------------------------------------------
 * Execution
 * ------------------------------------------------------------------------- */

/* GB_run() returns 8 MHz ticks even for a double-speed CGB. Bound the
 * difference to one instruction, retaining overshoot across calls. These are
 * dedicated, independent link-test cores, never the debugger's live CPU. */
static void gx_link_start(GB_gameboy_t *gb, bool bit)
{
    gx_gbc_t *self = GB_get_user_data(gb);
    self->link_bit = bit;
}

static bool gx_link_end(GB_gameboy_t *gb)
{
    gx_gbc_t *self = GB_get_user_data(gb);
    if (!self->link_peer) return true;
    GB_gameboy_t *peer = self->link_peer->gb;
    bool in = GB_serial_get_data_bit(peer);
    GB_serial_set_data_bit(peer, self->link_bit);
    self->link_bits++;
    return in;
}

uint64_t gx_gbc_link_bits(gx_gbc_t *ctx)
{
    return ctx ? ctx->link_bits : 0;
}

int32_t gx_gbc_link_step(gx_gbc_t *a, gx_gbc_t *b, uint32_t frames, int32_t connected)
{
    if (!a || !b || a == b || !a->gb || !b->gb || !frames || frames > 180)
        return -1;
    gx_gbc_t *pair[] = {a,b};
    for (int i = 0; i < 2; ++i) {
        gx_gbc_t *ctx = pair[i];
        ctx->link_peer = connected ? pair[1-i] : NULL;
        GB_set_serial_transfer_bit_start_callback(ctx->gb, gx_link_start);
        GB_set_serial_transfer_bit_end_callback(ctx->gb, gx_link_end);
        ctx->link_due += 140448ull * frames;
    }
    int32_t rc = 0;
    unsigned stalled = 0;
    while (a->total_cycles < a->link_due || b->total_cycles < b->link_due) {
        gx_gbc_t *ctx = a->total_cycles <= b->total_cycles ? a : b;
        unsigned ticks = GB_run(ctx->gb);
        ctx->total_cycles += ticks;
        if (ticks) stalled = 0;
        else if (++stalled > 1024) { rc = -2; break; }
    }
    /* No cross-core pointer can outlive a step, even on an early return. */
    for (int i = 0; i < 2; ++i) {
        pair[i]->link_peer = NULL;
        GB_disconnect_serial(pair[i]->gb);
    }
    return rc;
}

uint32_t gx_gbc_step_instruction(gx_gbc_t *ctx, gx_gbc_stop_info_t *out_stop)
{
    if (!ctx || !ctx->gb) {
        if (out_stop) {
            memset(out_stop, 0, sizeof(*out_stop));
            out_stop->reason = GX_GBC_STOP_ERROR;
            out_stop->bp_id = -1;
        }
        return GX_GBC_STOP_ERROR;
    }
    ctx->stop_latched = false;
    memset(&ctx->stop_info, 0, sizeof(ctx->stop_info));

    ctx->stepping_active = true;
    unsigned cyc = GB_run(ctx->gb);
    ctx->stepping_active = false;
    ctx->total_cycles += cyc;

    return gx_finalize_stop(ctx, GX_GBC_STOP_STEP, (uint64_t)cyc, out_stop);
}

uint32_t gx_gbc_step_frame(gx_gbc_t *ctx, gx_gbc_stop_info_t *out_stop)
{
    if (!ctx || !ctx->gb) {
        if (out_stop) {
            memset(out_stop, 0, sizeof(*out_stop));
            out_stop->reason = GX_GBC_STOP_ERROR;
            out_stop->bp_id = -1;
        }
        return GX_GBC_STOP_ERROR;
    }
    ctx->stop_latched = false;
    ctx->vblank_seen = false;
    memset(&ctx->stop_info, 0, sizeof(ctx->stop_info));

    uint64_t ran = 0;
    ctx->stepping_active = true;
    while (!ctx->vblank_seen && !ctx->stop_latched && ran < GX_GBC_MAX_FRAME_CYC) {
        unsigned cyc = GB_run(ctx->gb);
        ran += cyc;
        ctx->total_cycles += cyc;
    }
    ctx->stepping_active = false;

    uint32_t default_reason = ctx->vblank_seen ? GX_GBC_STOP_FRAME : GX_GBC_STOP_CYCLE_LIMIT;
    return gx_finalize_stop(ctx, default_reason, ran, out_stop);
}

uint32_t gx_gbc_step_frames(gx_gbc_t *ctx, uint32_t count, gx_gbc_stop_info_t *out_stop)
{
    if (!ctx || !ctx->gb) {
        if (out_stop) {
            memset(out_stop, 0, sizeof(*out_stop));
            out_stop->reason = GX_GBC_STOP_ERROR;
            out_stop->bp_id = -1;
        }
        return GX_GBC_STOP_ERROR;
    }
    if (count == 0) {
        ctx->stop_latched = false;
        return gx_finalize_stop(ctx, GX_GBC_STOP_FRAME, 0, out_stop);
    }

    uint64_t total_ran = 0;
    gx_gbc_stop_info_t last;
    memset(&last, 0, sizeof(last));
    uint32_t reason = GX_GBC_STOP_FRAME;

    for (uint32_t i = 0; i < count; i++) {
        reason = gx_gbc_step_frame(ctx, &last);
        total_ran += last.cycles_run;
        if (reason != GX_GBC_STOP_FRAME) {
            break;
        }
    }
    last.cycles_run = total_ran;
    if (out_stop) {
        *out_stop = last;
    }
    return reason;
}

uint32_t gx_gbc_step_scanline(gx_gbc_t *ctx, gx_gbc_stop_info_t *out_stop)
{
    if (!ctx || !ctx->gb) {
        if (out_stop) {
            memset(out_stop, 0, sizeof(*out_stop));
            out_stop->reason = GX_GBC_STOP_ERROR;
            out_stop->bp_id = -1;
        }
        return GX_GBC_STOP_ERROR;
    }

    uint8_t start_ly = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_LY);
    ctx->stop_latched = false;
    ctx->vblank_seen = false;
    memset(&ctx->stop_info, 0, sizeof(ctx->stop_info));

    uint64_t ran = 0;
    while (!ctx->stop_latched && ran < GX_GBC_MAX_LINE_CYC) {
        ctx->stepping_active = true;
        unsigned cyc = GB_run(ctx->gb);
        ctx->stepping_active = false;
        ran += cyc;
        ctx->total_cycles += cyc;
        if (ctx->stop_latched || ctx->vblank_seen) {
            break;
        }
        uint8_t cur_ly = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_LY);
        if (cur_ly != start_ly) {
            break;
        }
    }

    return gx_finalize_stop(ctx, GX_GBC_STOP_SCANLINE, ran, out_stop);
}

uint32_t gx_gbc_run_until_break(gx_gbc_t *ctx, uint64_t max_cycles, gx_gbc_stop_info_t *out_stop)
{
    if (!ctx || !ctx->gb) {
        if (out_stop) {
            memset(out_stop, 0, sizeof(*out_stop));
            out_stop->reason = GX_GBC_STOP_ERROR;
            out_stop->bp_id = -1;
        }
        return GX_GBC_STOP_ERROR;
    }

    if (max_cycles == 0) {
        max_cycles = GX_GBC_DEFAULT_RUN_CYC;
    }
    ctx->stop_latched = false;
    memset(&ctx->stop_info, 0, sizeof(ctx->stop_info));

    uint64_t ran = 0;
    ctx->stepping_active = true;
    while (!ctx->stop_latched && ran < max_cycles) {
        unsigned cyc = GB_run(ctx->gb);
        ran += cyc;
        ctx->total_cycles += cyc;
    }
    ctx->stepping_active = false;

    return gx_finalize_stop(ctx, GX_GBC_STOP_CYCLE_LIMIT, ran, out_stop);
}

/* -------------------------------------------------------------------------
 * Input
 * ------------------------------------------------------------------------- */

void gx_gbc_set_key_mask(gx_gbc_t *ctx, uint8_t mask)
{
    if (!ctx || !ctx->gb) {
        return;
    }
    ctx->key_mask = mask;
    GB_set_key_mask(ctx->gb, (GB_key_mask_t)mask);
}

uint8_t gx_gbc_get_key_mask(gx_gbc_t *ctx)
{
    if (!ctx) {
        return 0u;
    }
    return ctx->key_mask;
}

/* -------------------------------------------------------------------------
 * CPU & Hardware State
 * ------------------------------------------------------------------------- */

int32_t gx_gbc_get_cpu_state(gx_gbc_t *ctx, gx_gbc_cpu_state_t *out_state)
{
    if (!ctx || !ctx->gb || !out_state) {
        return -EINVAL;
    }
    memset(out_state, 0, sizeof(*out_state));

    const GB_registers_t *regs = GB_get_registers(ctx->gb);
    if (regs) {
        out_state->af = regs->af;
        out_state->bc = regs->bc;
        out_state->de = regs->de;
        out_state->hl = regs->hl;
        out_state->sp = regs->sp;
        out_state->pc = regs->pc;
    }

    /* core_state (ime, halted) sits at the fixed head of GB_gameboy_internal_s */
    const struct GB_gameboy_internal_s *igb =
        (const struct GB_gameboy_internal_s *)(const void *)ctx->gb;
    out_state->ime = igb->ime ? 1u : 0u;
    out_state->halted = igb->halted ? 1u : 0u;

    bool cgb_mode = GB_is_cgb_in_cgb_mode(ctx->gb);
    out_state->cgb_mode = cgb_mode ? 1u : 0u;

    /* Side-effect-free I/O register snapshot */
    out_state->lcdc   = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_LCDC);
    out_state->stat   = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_STAT);
    out_state->scy    = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_SCY);
    out_state->scx    = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_SCX);
    out_state->ly     = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_LY);
    out_state->wy     = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_WY);
    out_state->wx     = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_WX);
    out_state->if_reg = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_IF);
    out_state->ie_reg = GB_safe_read_memory(ctx->gb, 0xFFFFu);
    uint8_t key1      = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_KEY1);
    out_state->double_speed = (cgb_mode && (key1 & 0x80u)) ? 1u : 0u;

    /* Active memory banks */
    size_t sz = 0;
    uint16_t bank = 0;
    if (GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_ROM, &sz, &bank) && sz > 0) {
        out_state->rom_bank = bank;
    } else {
        out_state->rom_bank = 1;
    }
    if (GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_ROM0, &sz, &bank) && sz > 0) {
        out_state->rom0_bank = bank;
    } else {
        out_state->rom0_bank = 0;
    }
    bank = 0;
    GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_VRAM, &sz, &bank);
    out_state->vram_bank = (uint8_t)(bank & 0xFFu);

    bank = 0;
    GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_RAM, &sz, &bank);
    out_state->wram_bank = (uint8_t)(bank & 0xFFu);

    bank = 0;
    if (GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_CART_RAM, &sz, &bank) && sz > 0) {
        out_state->sram_bank = (uint8_t)(bank & 0xFFu);
    } else {
        out_state->sram_bank = 0;
    }

    out_state->total_cycles     = ctx->total_cycles;
    out_state->frame_count      = ctx->frame_count;
    out_state->frame_cpu_usage  = GB_debugger_get_frame_cpu_usage(ctx->gb);
    out_state->second_cpu_usage = GB_debugger_get_second_cpu_usage(ctx->gb);
    return 0;
}

/* -------------------------------------------------------------------------
 * Memory Access
 * ------------------------------------------------------------------------- */

uint8_t gx_gbc_read_u8(gx_gbc_t *ctx, uint16_t addr)
{
    if (!ctx || !ctx->gb) {
        return 0xFFu;
    }
    return GB_safe_read_memory(ctx->gb, addr);
}

void gx_gbc_write_u8(gx_gbc_t *ctx, uint16_t addr, uint8_t val)
{
    if (!ctx || !ctx->gb) {
        return;
    }
    GB_write_memory(ctx->gb, addr, val);
}

static bool gx_region_to_direct_access(int32_t region, GB_direct_access_t *out_da)
{
    switch (region) {
        case GX_GBC_REGION_ROM:      *out_da = GB_DIRECT_ACCESS_ROM;      return true;
        case GX_GBC_REGION_WRAM:     *out_da = GB_DIRECT_ACCESS_RAM;      return true;
        case GX_GBC_REGION_VRAM:     *out_da = GB_DIRECT_ACCESS_VRAM;     return true;
        case GX_GBC_REGION_OAM:      *out_da = GB_DIRECT_ACCESS_OAM;      return true;
        case GX_GBC_REGION_HRAM:     *out_da = GB_DIRECT_ACCESS_HRAM;     return true;
        case GX_GBC_REGION_IO:       *out_da = GB_DIRECT_ACCESS_IO;       return true;
        case GX_GBC_REGION_CART_RAM: *out_da = GB_DIRECT_ACCESS_CART_RAM; return true;
        case GX_GBC_REGION_BGP:      *out_da = GB_DIRECT_ACCESS_BGP;      return true;
        case GX_GBC_REGION_OBP:      *out_da = GB_DIRECT_ACCESS_OBP;      return true;
        default: return false;
    }
}

uint32_t gx_gbc_region_size(gx_gbc_t *ctx, int32_t region)
{
    if (!ctx || !ctx->gb) {
        return 0u;
    }
    if (region == GX_GBC_REGION_BUS) {
        return 0x10000u;
    }
    GB_direct_access_t da;
    if (!gx_region_to_direct_access(region, &da)) {
        return 0u;
    }
    size_t sz = 0;
    void *ptr = GB_get_direct_access(ctx->gb, da, &sz, NULL);
    if (!ptr) {
        return 0u;
    }
    return (uint32_t)sz;
}

int32_t gx_gbc_read_region(gx_gbc_t *ctx, int32_t region, uint32_t offset,
                           uint8_t *out_buf, uint32_t len)
{
    if (!ctx || !ctx->gb || (!out_buf && len > 0)) {
        return -EINVAL;
    }
    if (len == 0) {
        return 0;
    }
    if (region == GX_GBC_REGION_BUS) {
        if (offset >= 0x10000u) {
            return 0;
        }
        uint32_t avail = 0x10000u - offset;
        uint32_t n = (len < avail) ? len : avail;
        for (uint32_t i = 0; i < n; i++) {
            out_buf[i] = GB_safe_read_memory(ctx->gb, (uint16_t)(offset + i));
        }
        return (int32_t)n;
    }
    GB_direct_access_t da;
    if (!gx_region_to_direct_access(region, &da)) {
        return -EINVAL;
    }
    size_t sz = 0;
    void *ptr = GB_get_direct_access(ctx->gb, da, &sz, NULL);
    if (!ptr || offset >= sz) {
        return 0;
    }
    size_t avail = sz - (size_t)offset;
    uint32_t n = ((size_t)len < avail) ? len : (uint32_t)avail;
    memcpy(out_buf, (const uint8_t *)ptr + offset, n);
    return (int32_t)n;
}

int32_t gx_gbc_write_region(gx_gbc_t *ctx, int32_t region, uint32_t offset,
                            const uint8_t *in_buf, uint32_t len)
{
    if (!ctx || !ctx->gb || (!in_buf && len > 0)) {
        return -EINVAL;
    }
    if (len == 0) {
        return 0;
    }
    if (region == GX_GBC_REGION_BUS) {
        if (offset >= 0x10000u) {
            return 0;
        }
        uint32_t avail = 0x10000u - offset;
        uint32_t n = (len < avail) ? len : avail;
        for (uint32_t i = 0; i < n; i++) {
            GB_write_memory(ctx->gb, (uint16_t)(offset + i), in_buf[i]);
        }
        return (int32_t)n;
    }
    GB_direct_access_t da;
    if (!gx_region_to_direct_access(region, &da)) {
        return -EINVAL;
    }
    size_t sz = 0;
    void *ptr = GB_get_direct_access(ctx->gb, da, &sz, NULL);
    if (!ptr || offset >= sz) {
        return 0;
    }
    size_t avail = sz - (size_t)offset;
    uint32_t n = ((size_t)len < avail) ? len : (uint32_t)avail;
    memcpy((uint8_t *)ptr + offset, in_buf, n);
    if (region == GX_GBC_REGION_BGP || region == GX_GBC_REGION_OBP) {
        /* Refresh SameBoy's internal RGB32 palette caches */
        GB_set_rgb_encode_callback(ctx->gb, gx_rgb_encode_bgra);
    }
    return (int32_t)n;
}

/* -------------------------------------------------------------------------
 * Graphics & Debug Surfaces
 * ------------------------------------------------------------------------- */

const uint32_t *gx_gbc_framebuffer_ptr(gx_gbc_t *ctx)
{
    return ctx ? ctx->framebuffer : NULL;
}

int32_t gx_gbc_draw_tileset(gx_gbc_t *ctx, uint32_t *out_bgra,
                            int32_t palette_mode, uint8_t palette_index)
{
    if (!ctx || !ctx->gb || !out_bgra) {
        return -EINVAL;
    }
    GB_draw_tileset(ctx->gb, out_bgra, gx_map_palette_mode(palette_mode), palette_index);
    return 0;
}

int32_t gx_gbc_draw_tilemap(gx_gbc_t *ctx, uint32_t *out_bgra,
                            int32_t palette_mode, uint8_t palette_index,
                            int32_t map_select, int32_t tileset_select)
{
    if (!ctx || !ctx->gb || !out_bgra) {
        return -EINVAL;
    }
    GB_draw_tilemap(ctx->gb, out_bgra,
                    gx_map_palette_mode(palette_mode), palette_index,
                    gx_map_tilemap_select(map_select),
                    gx_map_tileset_select(tileset_select));
    return 0;
}

int32_t gx_gbc_get_oam(gx_gbc_t *ctx, gx_gbc_oam_entry_t *out_entries,
                       uint32_t max_entries, uint8_t *out_obj_height)
{
    if (!ctx || !ctx->gb || (!out_entries && max_entries > 0)) {
        return -EINVAL;
    }
    GB_oam_info_t info[GX_GBC_OAM_COUNT];
    uint8_t obj_height = 8;
    uint8_t count = GB_get_oam_info(ctx->gb, info, &obj_height);
    if (out_obj_height) {
        *out_obj_height = obj_height;
    }
    uint32_t n = (uint32_t)count;
    if (n > max_entries) {
        n = max_entries;
    }
    for (uint32_t i = 0; i < n; i++) {
        gx_gbc_oam_entry_t *e = &out_entries[i];
        uint16_t addr = info[i].oam_addr;
        uint8_t idx = (addr >= 0xFE00u && addr < 0xFEA0u)
                          ? (uint8_t)((addr - 0xFE00u) / 4u)
                          : (uint8_t)i;
        e->index     = idx;
        e->x         = info[i].x;
        e->y         = info[i].y;
        e->tile      = info[i].tile;
        e->flags     = info[i].flags;
        e->height    = obj_height;
        e->obscured  = info[i].obscured_by_line_limit ? 1u : 0u;
        e->reserved  = 0;
        e->oam_addr  = addr;
        e->reserved2 = 0;
    }
    return (int32_t)n;
}

int32_t gx_gbc_get_palettes_bgra(gx_gbc_t *ctx, uint32_t *out_bg32, uint32_t *out_obj32)
{
    if (!ctx || !ctx->gb) {
        return -EINVAL;
    }
    if (GB_is_cgb(ctx->gb)) {
        size_t sz = 0;
        if (out_bg32) {
            const uint8_t *bgp = (const uint8_t *)GB_get_direct_access(
                ctx->gb, GB_DIRECT_ACCESS_BGP, &sz, NULL);
            for (uint32_t i = 0; i < 32u; i++) {
                uint16_t rgb15 = (bgp && (i * 2u + 1u) < sz)
                                     ? (uint16_t)((uint16_t)bgp[i * 2u] |
                                                  ((uint16_t)bgp[i * 2u + 1u] << 8))
                                     : 0u;
                out_bg32[i] = GB_convert_rgb15(ctx->gb, rgb15, false);
            }
        }
        if (out_obj32) {
            const uint8_t *obp = (const uint8_t *)GB_get_direct_access(
                ctx->gb, GB_DIRECT_ACCESS_OBP, &sz, NULL);
            for (uint32_t i = 0; i < 32u; i++) {
                uint16_t rgb15 = (obp && (i * 2u + 1u) < sz)
                                     ? (uint16_t)((uint16_t)obp[i * 2u] |
                                                  ((uint16_t)obp[i * 2u + 1u] << 8))
                                     : 0u;
                out_obj32[i] = GB_convert_rgb15(ctx->gb, rgb15, false);
            }
        }
    } else {
        /* DMG/MGB: derive from DMG palette registers + active shade palette */
        const GB_palette_t *pal = GB_get_palette(ctx->gb);
        if (!pal) {
            pal = &GB_PALETTE_GREY;
        }
        uint32_t shades[4];
        for (uint32_t s = 0; s < 4u; s++) {
            const struct GB_color_s *c = &pal->colors[3u - s];
            shades[s] = gx_rgb_encode_bgra(ctx->gb, c->r, c->g, c->b);
        }
        if (out_bg32) {
            uint8_t bgp = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_BGP);
            for (uint32_t i = 0; i < 32u; i++) {
                uint32_t c = i & 3u;
                out_bg32[i] = (i < 4u) ? shades[(bgp >> (c * 2u)) & 3u] : shades[c];
            }
        }
        if (out_obj32) {
            uint8_t obp0 = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_OBP0);
            uint8_t obp1 = GB_safe_read_memory(ctx->gb, 0xFF00u + GB_IO_OBP1);
            for (uint32_t i = 0; i < 32u; i++) {
                uint32_t c = i & 3u;
                if (i < 4u) {
                    out_obj32[i] = shades[(obp0 >> (c * 2u)) & 3u];
                } else if (i < 8u) {
                    out_obj32[i] = shades[(obp1 >> (c * 2u)) & 3u];
                } else {
                    out_obj32[i] = shades[c];
                }
            }
        }
    }
    return 0;
}

void gx_gbc_blit_scaled(const uint32_t *src_bgra, int32_t src_w, int32_t src_h,
                        uint32_t *dst_bgra, int32_t dst_w, int32_t dst_h,
                        int32_t dst_x, int32_t dst_y, int32_t scale,
                        int32_t clip_x0, int32_t clip_y0, int32_t clip_x1, int32_t clip_y1)
{
    if (!src_bgra || !dst_bgra || src_w <= 0 || src_h <= 0 || dst_w <= 0 || dst_h <= 0) {
        return;
    }
    if (scale < 1) {
        scale = 1;
    }

    int32_t x0 = dst_x;
    int32_t y0 = dst_y;
    int32_t x1 = dst_x + src_w * scale;
    int32_t y1 = dst_y + src_h * scale;

    if (x0 < 0)       x0 = 0;
    if (y0 < 0)       y0 = 0;
    if (x0 < clip_x0) x0 = clip_x0;
    if (y0 < clip_y0) y0 = clip_y0;
    if (x1 > dst_w)   x1 = dst_w;
    if (y1 > dst_h)   y1 = dst_h;
    if (x1 > clip_x1) x1 = clip_x1;
    if (y1 > clip_y1) y1 = clip_y1;

    if (x0 >= x1 || y0 >= y1) {
        return;
    }

    const int32_t span = x1 - x0;

    if (scale == 1) {
        const int32_t sx0 = x0 - dst_x;
        for (int32_t py = y0; py < y1; py++) {
            const int32_t sy = py - dst_y;
            memcpy(dst_bgra + (size_t)py * (size_t)dst_w + (size_t)x0,
                   src_bgra + (size_t)sy * (size_t)src_w + (size_t)sx0,
                   (size_t)span * sizeof(uint32_t));
        }
        return;
    }

    int32_t prev_sy = -1;
    uint32_t *prev_row = NULL;
    for (int32_t py = y0; py < y1; py++) {
        int32_t sy = (py - dst_y) / scale;
        uint32_t *dst_row = dst_bgra + (size_t)py * (size_t)dst_w + (size_t)x0;
        if (sy == prev_sy && prev_row) {
            memcpy(dst_row, prev_row, (size_t)span * sizeof(uint32_t));
            continue;
        }
        const uint32_t *src_row = src_bgra + (size_t)sy * (size_t)src_w;
        int32_t px = x0;
        int32_t sx = (px - dst_x) / scale;
        int32_t rem = scale - ((px - dst_x) % scale);
        uint32_t *out = dst_row;
        while (px < x1) {
            uint32_t color = src_row[sx];
            int32_t run = rem;
            if (px + run > x1) {
                run = x1 - px;
            }
            for (int32_t k = 0; k < run; k++) {
                out[k] = color;
            }
            out += run;
            px += run;
            sx++;
            rem = scale;
        }
        prev_sy = sy;
        prev_row = dst_row;
    }
}

/* -------------------------------------------------------------------------
 * Non-Blocking Breakpoints & Watchpoints
 * ------------------------------------------------------------------------- */

int32_t gx_gbc_bp_add(gx_gbc_t *ctx, uint16_t addr, int32_t bank)
{
    if (!ctx || !ctx->gb) {
        return -EINVAL;
    }
    for (uint32_t i = 0; i < GX_GBC_MAX_BREAKPOINTS; i++) {
        if (!ctx->breakpoints[i].active) {
            int32_t id = ctx->next_bp_id++;
            if (ctx->next_bp_id <= 0) {
                ctx->next_bp_id = 1;
            }
            ctx->breakpoints[i].id = id;
            ctx->breakpoints[i].addr = addr;
            ctx->breakpoints[i].bank = bank;
            ctx->breakpoints[i].active = true;
            ctx->bp_count++;
            gx_sync_callbacks(ctx);
            return id;
        }
    }
    return -ENOSPC;
}

int32_t gx_gbc_bp_remove(gx_gbc_t *ctx, int32_t bp_id)
{
    if (!ctx || !ctx->gb) {
        return -EINVAL;
    }
    for (uint32_t i = 0; i < GX_GBC_MAX_BREAKPOINTS; i++) {
        if (ctx->breakpoints[i].active && ctx->breakpoints[i].id == bp_id) {
            ctx->breakpoints[i].active = false;
            if (ctx->bp_count > 0) {
                ctx->bp_count--;
            }
            gx_sync_callbacks(ctx);
            return 0;
        }
    }
    return -ENOENT;
}

void gx_gbc_bp_clear(gx_gbc_t *ctx)
{
    if (!ctx) {
        return;
    }
    for (uint32_t i = 0; i < GX_GBC_MAX_BREAKPOINTS; i++) {
        ctx->breakpoints[i].active = false;
    }
    ctx->bp_count = 0;
    gx_sync_callbacks(ctx);
}

int32_t gx_gbc_wp_add(gx_gbc_t *ctx, uint16_t addr, uint16_t len, uint32_t flags)
{
    if (!ctx || !ctx->gb) {
        return -EINVAL;
    }
    uint32_t masked = flags & (GX_GBC_WATCH_READ | GX_GBC_WATCH_WRITE);
    if (masked == 0) {
        return -EINVAL;
    }
    if (len == 0) {
        len = 1;
    }
    for (uint32_t i = 0; i < GX_GBC_MAX_WATCHPOINTS; i++) {
        if (!ctx->watchpoints[i].active) {
            int32_t id = ctx->next_wp_id++;
            if (ctx->next_wp_id <= 0) {
                ctx->next_wp_id = 1;
            }
            ctx->watchpoints[i].id = id;
            ctx->watchpoints[i].addr = addr;
            ctx->watchpoints[i].len = len;
            ctx->watchpoints[i].flags = masked;
            ctx->watchpoints[i].active = true;
            if (masked & GX_GBC_WATCH_READ) {
                ctx->wp_read_count++;
            }
            if (masked & GX_GBC_WATCH_WRITE) {
                ctx->wp_write_count++;
            }
            gx_sync_callbacks(ctx);
            return id;
        }
    }
    return -ENOSPC;
}

int32_t gx_gbc_wp_remove(gx_gbc_t *ctx, int32_t wp_id)
{
    if (!ctx || !ctx->gb) {
        return -EINVAL;
    }
    for (uint32_t i = 0; i < GX_GBC_MAX_WATCHPOINTS; i++) {
        if (ctx->watchpoints[i].active && ctx->watchpoints[i].id == wp_id) {
            uint32_t flags = ctx->watchpoints[i].flags;
            ctx->watchpoints[i].active = false;
            if ((flags & GX_GBC_WATCH_READ) && ctx->wp_read_count > 0) {
                ctx->wp_read_count--;
            }
            if ((flags & GX_GBC_WATCH_WRITE) && ctx->wp_write_count > 0) {
                ctx->wp_write_count--;
            }
            gx_sync_callbacks(ctx);
            return 0;
        }
    }
    return -ENOENT;
}

void gx_gbc_wp_clear(gx_gbc_t *ctx)
{
    if (!ctx) {
        return;
    }
    for (uint32_t i = 0; i < GX_GBC_MAX_WATCHPOINTS; i++) {
        ctx->watchpoints[i].active = false;
    }
    ctx->wp_read_count = 0;
    ctx->wp_write_count = 0;
    gx_sync_callbacks(ctx);
}

/* -------------------------------------------------------------------------
 * Save States
 * ------------------------------------------------------------------------- */

size_t gx_gbc_save_state_size(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->gb) {
        return 0;
    }
    return GB_get_save_state_size(ctx->gb);
}

int32_t gx_gbc_save_state_to_buffer(gx_gbc_t *ctx, uint8_t *out_buf, size_t cap)
{
    if (!ctx || !ctx->gb || !out_buf) {
        return -EINVAL;
    }
    size_t needed = GB_get_save_state_size(ctx->gb);
    if (cap < needed) {
        return -ENOSPC;
    }
    GB_save_state_to_buffer(ctx->gb, out_buf);
    return (int32_t)needed;
}

int32_t gx_gbc_load_state_from_buffer(gx_gbc_t *ctx, const uint8_t *buf, size_t len)
{
    if (!ctx || !ctx->gb || !buf || len == 0) {
        return -EINVAL;
    }
    int ret = GB_load_state_from_buffer(ctx->gb, buf, len);
    if (ret == 0) {
        ctx->stop_latched = false;
        ctx->vblank_seen = false;
    }
    return gx_normalize_err(ret);
}

int32_t gx_gbc_save_state_file(gx_gbc_t *ctx, const char *path)
{
    if (!ctx || !ctx->gb || !path) {
        return -EINVAL;
    }
    return gx_normalize_err(GB_save_state(ctx->gb, path));
}

int32_t gx_gbc_load_state_file(gx_gbc_t *ctx, const char *path)
{
    if (!ctx || !ctx->gb || !path) {
        return -EINVAL;
    }
    int ret = GB_load_state(ctx->gb, path);
    if (ret == 0) {
        ctx->stop_latched = false;
        ctx->vblank_seen = false;
    }
    return gx_normalize_err(ret);
}

/* -------------------------------------------------------------------------
 * SameBoy Built-in Debugger Command & Log Drain
 * ------------------------------------------------------------------------- */

int32_t gx_gbc_exec_debugger_cmd(gx_gbc_t *ctx, const char *cmd, char *out_buf, size_t cap)
{
    if (!ctx || !ctx->gb || !cmd) {
        return -EINVAL;
    }
    size_t cmd_len = strlen(cmd);
    char *copy = (char *)malloc(cmd_len + 1u);
    if (!copy) {
        return -ENOMEM;
    }
    memcpy(copy, cmd, cmd_len + 1u);

    if (out_buf && cap > 0) {
        out_buf[0] = '\0';
        ctx->cmd_capture_buf = out_buf;
        ctx->cmd_capture_cap = cap;
        ctx->cmd_capture_len = 0;
    }

    GB_debugger_set_disabled(ctx->gb, false);
    GB_debugger_break(ctx->gb);
    GB_debugger_execute_command(ctx->gb, copy);
    GB_debugger_set_disabled(ctx->gb, true);

    size_t captured = ctx->cmd_capture_len;
    ctx->cmd_capture_buf = NULL;
    ctx->cmd_capture_cap = 0;
    ctx->cmd_capture_len = 0;

    free(copy);
    return (int32_t)captured;
}

int32_t gx_gbc_drain_log(gx_gbc_t *ctx, char *out_buf, size_t cap)
{
    if (!ctx || !out_buf || cap == 0) {
        return -EINVAL;
    }
    size_t n = ctx->log_len;
    if (n >= cap) {
        n = cap - 1;
    }
    if (n > 0) {
        memcpy(out_buf, ctx->log_buf, n);
    }
    out_buf[n] = '\0';

    if (n < ctx->log_len) {
        size_t rem = ctx->log_len - n;
        memmove(ctx->log_buf, ctx->log_buf + n, rem);
        ctx->log_len = rem;
        ctx->log_buf[rem] = '\0';
    } else {
        ctx->log_len = 0;
        ctx->log_buf[0] = '\0';
    }
    return (int32_t)n;
}

/* -------------------------------------------------------------------------
 * Bulk Bus Read, Audio Output (dlopen libpulse-simple), APU Levels & Battery
 * ------------------------------------------------------------------------- */

int32_t gx_gbc_read_bus_slice(gx_gbc_t *ctx, uint16_t start_addr,
                              uint8_t *out_buf, uint32_t len)
{
    if (!ctx || !ctx->gb || (!out_buf && len > 0u)) {
        return -EINVAL;
    }
    for (uint32_t i = 0; i < len; i++) {
        out_buf[i] = GB_safe_read_memory(ctx->gb, (uint16_t)(start_addr + i));
    }
    return (int32_t)len;
}

typedef struct {
    int32_t  format;
    uint32_t rate;
    uint8_t  channels;
} gx_pa_sample_spec_t;

typedef struct {
    uint32_t maxlength;
    uint32_t tlength;
    uint32_t prebuf;
    uint32_t minreq;
    uint32_t fragsize;
} gx_pa_buffer_attr_t;

typedef void *(*gx_pa_simple_new_fn)(const char *server, const char *name, int32_t dir,
                                     const char *dev, const char *stream_name,
                                     const gx_pa_sample_spec_t *ss, const void *map,
                                     const gx_pa_buffer_attr_t *attr, int *error);
typedef int (*gx_pa_simple_write_fn)(void *s, const void *data, size_t bytes, int *error);
typedef void (*gx_pa_simple_free_fn)(void *s);

static pthread_mutex_t       g_pa_dl_lock = PTHREAD_MUTEX_INITIALIZER;
static int                   g_pa_dl_state = 0; /* 0=unprobed, 1=ok, -1=unavailable */
static void                 *g_pa_dl_handle = NULL;
static gx_pa_simple_new_fn   g_pa_simple_new = NULL;
static gx_pa_simple_write_fn g_pa_simple_write = NULL;
static gx_pa_simple_free_fn  g_pa_simple_free = NULL;

static bool gx_load_pulse_simple(void)
{
    pthread_mutex_lock(&g_pa_dl_lock);
    if (g_pa_dl_state == 0) {
        void *h = dlopen("libpulse-simple.so.0", RTLD_LAZY);
        if (!h) {
            h = dlopen("libpulse-simple.so", RTLD_LAZY);
        }
        if (h) {
            void *s_new   = dlsym(h, "pa_simple_new");
            void *s_write = dlsym(h, "pa_simple_write");
            void *s_free  = dlsym(h, "pa_simple_free");
            if (s_new && s_write && s_free) {
                g_pa_dl_handle    = h;
                memcpy(&g_pa_simple_new,   &s_new,   sizeof(g_pa_simple_new));
                memcpy(&g_pa_simple_write, &s_write, sizeof(g_pa_simple_write));
                memcpy(&g_pa_simple_free,  &s_free,  sizeof(g_pa_simple_free));
                g_pa_dl_state = 1;
            } else {
                dlclose(h);
                g_pa_dl_state = -1;
            }
        } else {
            g_pa_dl_state = -1;
        }
    }
    bool ok = (g_pa_dl_state == 1);
    pthread_mutex_unlock(&g_pa_dl_lock);
    return ok;
}

uint32_t gx_gbc_audio_sample_rate(gx_gbc_t *ctx)
{
    (void)ctx;
    return GX_GBC_AUDIO_RATE;
}

uint32_t gx_gbc_audio_available_frames(gx_gbc_t *ctx)
{
    if (!ctx) {
        return 0u;
    }
    unsigned int w = atomic_load_explicit(&ctx->audio_write_pos, memory_order_seq_cst);
    unsigned int r = atomic_load_explicit(&ctx->audio_read_pos, memory_order_acquire);
    unsigned int avail = w - r;
    return avail > GX_GBC_AUDIO_RING_FRAMES ? GX_GBC_AUDIO_RING_FRAMES : avail;
}

uint32_t gx_gbc_drain_audio(gx_gbc_t *ctx, int16_t *out_stereo, uint32_t max_frames)
{
    if (!ctx || !out_stereo || max_frames == 0u) {
        return 0u;
    }
    unsigned int w = atomic_load_explicit(&ctx->audio_write_pos, memory_order_acquire);
    unsigned int r = atomic_load_explicit(&ctx->audio_read_pos, memory_order_relaxed);
    unsigned int avail = w - r;
    if (avail > GX_GBC_AUDIO_RING_FRAMES) {
        r = w - GX_GBC_AUDIO_RING_FRAMES;
        avail = GX_GBC_AUDIO_RING_FRAMES;
    }
    uint32_t take = avail < max_frames ? (uint32_t)avail : max_frames;
    for (uint32_t i = 0; i < take; i++) {
        unsigned int slot = ((r + i) & GX_GBC_AUDIO_RING_MASK) * 2u;
        out_stereo[i * 2u]      = ctx->audio_ring[slot];
        out_stereo[i * 2u + 1u] = ctx->audio_ring[slot + 1u];
    }
    atomic_store_explicit(&ctx->audio_read_pos, r + take, memory_order_release);
    return take;
}

void gx_gbc_clear_audio(gx_gbc_t *ctx)
{
    if (!ctx) {
        return;
    }
    if (ctx->audio_thread_spawned) {
        atomic_store_explicit(&ctx->audio_clear_req, 1, memory_order_release);
        gx_audio_wake(ctx);
        return;
    }
    unsigned int w = atomic_load_explicit(&ctx->audio_write_pos, memory_order_acquire);
    atomic_store_explicit(&ctx->audio_read_pos, w, memory_order_release);
}

static void *gx_audio_thread_main(void *arg)
{
    gx_gbc_t *ctx = (gx_gbc_t *)arg;
    int16_t chunk[256u * 2u];
    clockid_t clk = ctx->audio_cond_monotonic ? CLOCK_MONOTONIC : CLOCK_REALTIME;

    while (!atomic_load_explicit(&ctx->audio_stop_req, memory_order_acquire)) {
        if (atomic_exchange_explicit(&ctx->audio_clear_req, 0, memory_order_acquire)) {
            unsigned int w = atomic_load_explicit(&ctx->audio_write_pos, memory_order_acquire);
            atomic_store_explicit(&ctx->audio_read_pos, w, memory_order_release);
        }
        uint32_t avail = gx_gbc_audio_available_frames(ctx);
        if (avail == 0u) {
            pthread_mutex_lock(&ctx->audio_wake_mu);
            atomic_store_explicit(&ctx->audio_sleeping, 1, memory_order_seq_cst);
            while (!atomic_load_explicit(&ctx->audio_stop_req, memory_order_acquire) &&
                   !atomic_load_explicit(&ctx->audio_clear_req, memory_order_acquire) &&
                   gx_gbc_audio_available_frames(ctx) == 0u) {
                struct timespec ts;
                if (clock_gettime(clk, &ts) == 0) {
                    ts.tv_sec += 1;
                    pthread_cond_timedwait(&ctx->audio_wake_cv, &ctx->audio_wake_mu, &ts);
                } else {
                    pthread_cond_wait(&ctx->audio_wake_cv, &ctx->audio_wake_mu);
                }
            }
            atomic_store_explicit(&ctx->audio_sleeping, 0, memory_order_relaxed);
            pthread_mutex_unlock(&ctx->audio_wake_mu);
            continue;
        }
        /* Keep playback latency tight: if ring exceeds ~100 ms, trim excess */
        if (avail > 4800u) {
            unsigned int w = atomic_load_explicit(&ctx->audio_write_pos, memory_order_acquire);
            atomic_store_explicit(&ctx->audio_read_pos, w - 1600u, memory_order_release);
        }
        uint32_t n = gx_gbc_drain_audio(ctx, chunk, 256u);
        if (n > 0u && ctx->pa_stream) {
            int pa_err = 0;
            if (g_pa_simple_write(ctx->pa_stream, chunk, (size_t)n * 4u, &pa_err) < 0) {
                break;
            }
        }
    }
    atomic_store_explicit(&ctx->audio_sleeping, 0, memory_order_relaxed);
    atomic_store_explicit(&ctx->audio_running, 0, memory_order_release);
    return NULL;
}

int32_t gx_gbc_audio_start(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->gb) {
        return -EINVAL;
    }
    if (ctx->audio_thread_spawned) {
        return 0;
    }
    if (!gx_load_pulse_simple()) {
        return -ENOENT;
    }
    gx_pa_sample_spec_t ss;
    ss.format   = 3; /* PA_SAMPLE_S16LE */
    ss.rate     = GX_GBC_AUDIO_RATE;
    ss.channels = 2u;

    gx_pa_buffer_attr_t attr;
    attr.maxlength = (uint32_t)-1;
    attr.tlength   = (GX_GBC_AUDIO_RATE * 4u * 40u) / 1000u; /* ~40 ms target buffer */
    attr.prebuf    = (uint32_t)-1;
    attr.minreq    = 256u * 4u;
    attr.fragsize  = (uint32_t)-1;

    int pa_err = 0;
    void *stream = g_pa_simple_new(NULL, "CHROMA Studio", 1 /* PA_STREAM_PLAYBACK */,
                                   NULL, "GBC Audio", &ss, NULL, &attr, &pa_err);
    if (!stream) {
        return -EIO;
    }
    gx_gbc_clear_audio(ctx);
    ctx->pa_stream = stream;
    atomic_store_explicit(&ctx->audio_clear_req, 0, memory_order_release);
    atomic_store_explicit(&ctx->audio_sleeping, 0, memory_order_release);
    atomic_store_explicit(&ctx->audio_stop_req, 0, memory_order_release);
    atomic_store_explicit(&ctx->audio_running, 1, memory_order_release);
    if (pthread_create(&ctx->audio_thread, NULL, gx_audio_thread_main, ctx) != 0) {
        g_pa_simple_free(stream);
        ctx->pa_stream = NULL;
        atomic_store_explicit(&ctx->audio_running, 0, memory_order_release);
        return -EAGAIN;
    }
    ctx->audio_thread_spawned = true;
    return 0;
}

void gx_gbc_audio_stop(gx_gbc_t *ctx)
{
    if (!ctx) {
        return;
    }
    if (ctx->audio_thread_spawned) {
        if (ctx->audio_sync_init) {
            pthread_mutex_lock(&ctx->audio_wake_mu);
            atomic_store_explicit(&ctx->audio_stop_req, 1, memory_order_release);
            pthread_cond_signal(&ctx->audio_wake_cv);
            pthread_mutex_unlock(&ctx->audio_wake_mu);
        } else {
            atomic_store_explicit(&ctx->audio_stop_req, 1, memory_order_release);
        }
        pthread_join(ctx->audio_thread, NULL);
        ctx->audio_thread_spawned = false;
    }
    atomic_store_explicit(&ctx->audio_running, 0, memory_order_release);
    if (ctx->pa_stream && g_pa_simple_free) {
        g_pa_simple_free(ctx->pa_stream);
        ctx->pa_stream = NULL;
    }
    gx_gbc_clear_audio(ctx);
}

int32_t gx_gbc_audio_running(gx_gbc_t *ctx)
{
    if (!ctx) {
        return 0;
    }
    return atomic_load_explicit(&ctx->audio_running, memory_order_acquire) ? 1 : 0;
}

void gx_gbc_set_audio_muted(gx_gbc_t *ctx, int32_t muted)
{
    if (!ctx) {
        return;
    }
    atomic_store_explicit(&ctx->audio_muted, muted ? 1 : 0, memory_order_release);
}

int32_t gx_gbc_get_audio_muted(gx_gbc_t *ctx)
{
    if (!ctx) {
        return 0;
    }
    return atomic_load_explicit(&ctx->audio_muted, memory_order_acquire) ? 1 : 0;
}

int32_t gx_gbc_get_apu_levels(gx_gbc_t *ctx, uint8_t out_levels[4])
{
    if (!ctx || !ctx->gb || !out_levels) {
        return -EINVAL;
    }
    uint8_t nr52 = GB_safe_read_memory(ctx->gb, 0xFF26u);
    bool master_on = (nr52 & 0x80u) != 0u;
    const GB_channel_t chans[4] = { GB_SQUARE_1, GB_SQUARE_2, GB_WAVE, GB_NOISE };
    for (int i = 0; i < 4; i++) {
        if (!master_on || (nr52 & (1u << i)) == 0u) {
            out_levels[i] = 0u;
        } else {
            uint8_t vol = GB_get_channel_volume(ctx->gb, chans[i]);
            uint8_t amp = GB_get_channel_amplitude(ctx->gb, chans[i]);
            uint8_t lvl = vol > amp ? vol : amp;
            if (lvl > 15u) {
                lvl = 15u;
            }
            out_levels[i] = (uint8_t)(lvl * 17u);
        }
    }
    return 0;
}

int32_t gx_gbc_battery_size(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->gb) {
        return 0;
    }
    return (int32_t)GB_save_battery_size(ctx->gb);
}

int32_t gx_gbc_load_battery(gx_gbc_t *ctx, const char *path)
{
    if (!ctx || !ctx->gb || !path) {
        return -EINVAL;
    }
    return gx_normalize_err(GB_load_battery(ctx->gb, path));
}

int32_t gx_gbc_save_battery(gx_gbc_t *ctx, const char *path)
{
    if (!ctx || !ctx->gb || !path) {
        return -EINVAL;
    }
    if (GB_save_battery_size(ctx->gb) <= 0) {
        return 0;
    }
    return gx_normalize_err(GB_save_battery(ctx->gb, path));
}

/* -------------------------------------------------------------------------
 * Code/Data Logger (CDL)
 * ------------------------------------------------------------------------- */

int32_t gx_gbc_cdl_start(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->gb) {
        return -EINVAL;
    }
    size_t rom_size = 0;
    void *rom = GB_get_direct_access(ctx->gb, GB_DIRECT_ACCESS_ROM, &rom_size, NULL);
    if (!rom || rom_size == 0u || rom_size > (size_t)UINT32_MAX) {
        return -ENOENT;
    }
    uint32_t want = (uint32_t)rom_size;
    if (!ctx->cdl_flags || ctx->cdl_size != want) {
        free(ctx->cdl_flags);
        ctx->cdl_flags = (uint8_t *)calloc(want, 1u);
        if (!ctx->cdl_flags) {
            ctx->cdl_size = 0u;
            ctx->cdl_active = false;
            ctx->cdl_has_last_exec = false;
            gx_sync_callbacks(ctx);
            return -ENOMEM;
        }
        ctx->cdl_size = want;
    }
    ctx->cdl_has_last_exec = false;
    ctx->cdl_active = true;
    gx_sync_callbacks(ctx);
    return 0;
}

void gx_gbc_cdl_stop(gx_gbc_t *ctx)
{
    if (!ctx) {
        return;
    }
    ctx->cdl_active = false;
    ctx->cdl_has_last_exec = false;
    gx_sync_callbacks(ctx);
}

void gx_gbc_cdl_reset(gx_gbc_t *ctx)
{
    if (!ctx) {
        return;
    }
    if (ctx->cdl_flags && ctx->cdl_size > 0u) {
        memset(ctx->cdl_flags, 0, ctx->cdl_size);
    }
    ctx->cdl_has_last_exec = false;
}

int32_t gx_gbc_cdl_active(gx_gbc_t *ctx)
{
    return (ctx && ctx->cdl_active) ? 1 : 0;
}

uint32_t gx_gbc_cdl_size(gx_gbc_t *ctx)
{
    return ctx ? ctx->cdl_size : 0u;
}

int32_t gx_gbc_cdl_copy(gx_gbc_t *ctx, uint8_t *out_flags, uint32_t cap)
{
    if (!ctx || !out_flags) {
        return -EINVAL;
    }
    if (!ctx->cdl_flags || ctx->cdl_size == 0u || cap == 0u) {
        return 0;
    }
    uint32_t n = (cap < ctx->cdl_size) ? cap : ctx->cdl_size;
    if (n > (uint32_t)INT32_MAX) {
        n = (uint32_t)INT32_MAX;
    }
    memcpy(out_flags, ctx->cdl_flags, n);
    return (int32_t)n;
}

void gx_gbc_seed_random(uint64_t seed)
{
    GB_random_set_enabled(true);
    GB_random_seed(seed);
}

/* -------------------------------------------------------------------------
 * PPU Layer Visibility Toggles (Additive ABI v1)
 * ------------------------------------------------------------------------- */

void gx_gbc_set_layer_mask(gx_gbc_t *ctx, uint32_t mask)
{
    if (!ctx) {
        return;
    }
    ctx->layer_mask = mask & GX_GBC_LAYER_ALL;
    gx_apply_layer_mask(ctx);
}

uint32_t gx_gbc_get_layer_mask(gx_gbc_t *ctx)
{
    if (!ctx) {
        return GX_GBC_LAYER_ALL;
    }
    return ctx->layer_mask;
}

/* -------------------------------------------------------------------------
 * VRAM Tile Write-Provenance Tracker (Additive ABI v1, Wave 7)
 * ------------------------------------------------------------------------- */

int32_t gx_gbc_vram_prov_start(gx_gbc_t *ctx)
{
    if (!ctx || !ctx->gb) {
        return -EINVAL;
    }
    ctx->vram_prov_active = true;
    gx_sync_callbacks(ctx);
    return 0;
}

void gx_gbc_vram_prov_stop(gx_gbc_t *ctx)
{
    if (!ctx) {
        return;
    }
    ctx->vram_prov_active = false;
    gx_sync_callbacks(ctx);
}

void gx_gbc_vram_prov_reset(gx_gbc_t *ctx)
{
    if (!ctx) {
        return;
    }
    memset(ctx->vram_prov, 0, sizeof(ctx->vram_prov));
}

int32_t gx_gbc_vram_prov_active(gx_gbc_t *ctx)
{
    return (ctx && ctx->vram_prov_active) ? 1 : 0;
}

int32_t gx_gbc_vram_prov_get(gx_gbc_t *ctx, uint8_t vram_bank, uint16_t tile_idx,
                             gx_gbc_vram_prov_t *out_entry)
{
    if (!ctx || !out_entry) {
        return -EINVAL;
    }
    if (vram_bank > 1u || tile_idx >= 384u) {
        return -EINVAL;
    }
    uint32_t slot = (uint32_t)vram_bank * 384u + (uint32_t)tile_idx;
    *out_entry = ctx->vram_prov[slot];
    return ctx->vram_prov[slot].valid ? 1 : 0;
}
