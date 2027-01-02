CC      ?= gcc
CFLAGS  := -std=c11 -O2 -g -fPIC -Wall -Wextra -Werror -pthread
LDFLAGS := -shared -pthread

BUILD_DIR   := build
MOCK_SO     := $(BUILD_DIR)/libhal_mock.so
WLROOTS_SRC := c/hal_wlroots.c c/hal_scene.c c/hal_outputs.c c/hal_xwayland.c c/hal_input.c c/hal_shader.c
WLROOTS_OBJ := $(patsubst c/%.c,$(BUILD_DIR)/%.o,$(WLROOTS_SRC))
WLROOTS_SO  := $(BUILD_DIR)/libhal_wlroots.so
KMS_SRC     := c/hal_kms.c c/hal_kms_gl.c c/hal_kms_input.c c/hal_kms_bridge.c
KMS_OBJ     := $(patsubst c/%.c,$(BUILD_DIR)/%.o,$(KMS_SRC))
KMS_SO      := $(BUILD_DIR)/libhal_kms.so
BRIDGE_BIN  := $(BUILD_DIR)/generix-wl-bridge
QUIC_SO     := $(BUILD_DIR)/libgenerix_quic.so
GXBR_CLI_SO := $(BUILD_DIR)/libgenerix_gxbr_client.so
STREAM_BIN  := $(BUILD_DIR)/generix-stream
QUIC_CFLAGS := $(shell pkg-config --cflags libngtcp2 libngtcp2_crypto_gnutls gnutls 2>/dev/null)
QUIC_LIBS   := $(or $(strip $(shell pkg-config --libs libngtcp2 libngtcp2_crypto_gnutls gnutls 2>/dev/null)),-lngtcp2 -lngtcp2_crypto_gnutls -lgnutls)
LZ4_CFLAGS  := $(shell pkg-config --cflags liblz4 2>/dev/null)
LZ4_LIBS    := $(or $(strip $(shell pkg-config --libs liblz4 2>/dev/null)),-llz4)
STREAM_MEDIA_CFLAGS := $(shell pkg-config --cflags libavcodec libavutil libswscale opus wayland-client xkbcommon 2>/dev/null)
STREAM_MEDIA_LIBS := $(or $(strip $(shell pkg-config --libs libavcodec libavutil libswscale opus 2>/dev/null)),-lavcodec -lavutil -lswscale -lopus) -lm -ldl
STREAM_WL_LIBS := $(or $(strip $(shell pkg-config --libs wayland-client xkbcommon 2>/dev/null)),-lwayland-client -lxkbcommon)
SHADER_SO   := $(BUILD_DIR)/libglisp_egl.so
FONT_SO     := $(BUILD_DIR)/libgenerix_font.so
PTY_SO      := $(BUILD_DIR)/libgenerix_pty.so
TERM_SO     := $(BUILD_DIR)/libgenerix_term.so
MICROBENCH_SO := $(BUILD_DIR)/libgenerix_microbench.so
SIDE2_GRID_SO := $(BUILD_DIR)/libgenerix_side2_grid.so
SIDE2_PAINTER_O := $(BUILD_DIR)/side2_term_painter.o
SIDE2_GRID_O := $(BUILD_DIR)/side2_grid_cabi.o
XDG_HDR        := $(BUILD_DIR)/xdg-shell-protocol.h
XDG_OUTPUT_HDR := $(BUILD_DIR)/xdg-output-unstable-v1-protocol.h
XDG_OUTPUT_SRC := $(BUILD_DIR)/xdg-output-unstable-v1-protocol.c

WAYLAND_PROTOCOLS := $(or $(strip $(shell pkg-config --variable=pkgdatadir wayland-protocols 2>/dev/null)),/usr/share/wayland-protocols)
WLR_CFLAGS        := $(or $(strip $(shell pkg-config --cflags wlroots-0.20 wayland-server xkbcommon pixman-1 libdrm 2>/dev/null)),-I/usr/include/wlroots-0.20 -I/usr/include/pixman-1 -I/usr/include/libdrm) -DWLR_USE_UNSTABLE -I$(BUILD_DIR)
WLR_LIBS          := $(or $(strip $(shell pkg-config --libs wlroots-0.20 wayland-server xkbcommon pixman-1 2>/dev/null)),-lwlroots-0.20 -lwayland-server -lxkbcommon -lpixman-1)
EGL_CFLAGS        := $(shell pkg-config --cflags egl glesv2 2>/dev/null)
EGL_LIBS          := $(shell pkg-config --libs egl glesv2 2>/dev/null)
KMS_CFLAGS        := $(or $(strip $(shell pkg-config --cflags libdrm gbm libseat libinput libudev xkbcommon egl glesv2 2>/dev/null)),-I/usr/include/libdrm)
KMS_LIBS          := $(or $(strip $(shell pkg-config --libs libdrm gbm libseat libinput libudev xkbcommon egl glesv2 2>/dev/null)),-ldrm -lgbm -lseat -linput -ludev -lxkbcommon -lEGL -lGLESv2)
KMS_AVAILABLE     := $(shell (pkg-config --exists libdrm gbm libseat libinput libudev xkbcommon egl glesv2 2>/dev/null || (test -f /usr/include/libseat.h && test -f /usr/include/gbm.h && test -f /usr/include/libdrm/drm.h && test -f /usr/include/libinput.h)) && echo yes)
FT_CFLAGS         := $(shell pkg-config --cflags freetype2 2>/dev/null)
FT_LIBS           := $(shell pkg-config --libs freetype2 2>/dev/null)

CXX         ?= g++
CXX_AVAILABLE := $(shell command -v $(CXX) >/dev/null 2>&1 && echo yes)
CL_SIDE2_DETECTED_DIR := $(patsubst %/cl-side2.asd,%,$(firstword $(wildcard $(CURDIR)/../cl-side2/cl-side2.asd $(HOME)/Repos/lilac/cl-side2/cl-side2.asd)))
CL_SIDE2_DIR ?= $(CL_SIDE2_DETECTED_DIR)
GLISP_DETECTED_DIR := $(patsubst %/glisp.asd,%,$(firstword $(wildcard $(CURDIR)/../glisp/glisp.asd $(HOME)/Repos/lilac/glisp/glisp.asd)))
GLISP_DIR ?= $(GLISP_DETECTED_DIR)

# Optional Game Boy Color emulator shim (libsameboy).
# Hosts without a built SameBoy checkout skip it cleanly; CHROMA Studio
# still loads with its headless mock backend.
SAMEBOY_DIR ?= $(HOME)/Repos/SameBoy
GBC_SO      := $(BUILD_DIR)/libgenerix_gbc.so
GAMEPAD_SO  := $(BUILD_DIR)/libgenerix_gamepad.so
GBC_TEST_ROM := $(BUILD_DIR)/test_rom.gbc
GBC_TEST_SYM := $(BUILD_DIR)/test_rom.sym
GBC_AVAILABLE := $(shell test -f $(SAMEBOY_DIR)/Core/gb.h && test -f $(SAMEBOY_DIR)/build/lib/libsameboy.so && echo yes)

# Optional tree-sitter syntax highlighting shim (libtree-sitter).
# Hosts without tree-sitter-devel skip it cleanly; generix.syntax falls back
# to its built-in pure Common Lisp scanners.
TS_SO        := $(BUILD_DIR)/libgenerix_ts.so
TS_CFLAGS    := $(shell pkg-config --cflags tree-sitter 2>/dev/null)
TS_LIBS      := $(shell pkg-config --libs tree-sitter 2>/dev/null)
TS_AVAILABLE := $(shell pkg-config --exists tree-sitter 2>/dev/null && echo yes)

.PHONY: all mock wlroots kms wl-bridge quic gxbr-client stream shader font install-fonts pty term microbench side2 side2-grid gbc gamepad gbc-mcp-core gbc-test-rom ts test-quic test-generix-stream test-microbench-core test-microbench-mcp test-ide test-side2 test-shader-compiler test-shader-gpu test-shader-desktop test-gpu-ui test-hal-kms test-phase-c-bridge test-gbc-shim test-gbc-symbols test-gbc-ui test-gbc-agent test-gbc-gamepad-rewind test-gbc-cdl test-gbc-stage2-cdl test-gbc-power-debug test-gbc-mcp-stdio test-gbc-studio test-chroma-asm test-chroma-linker test-chroma-assets test-chroma-audio test-chroma-studio test-chroma-exprs test-chroma-entities test-chroma-game test-chroma-semantic test-chroma-layer3 test-chroma-wave4-audio-games test-chroma-wave4-hotpatch test-chroma check-wlroots-deps check-font-deps check-quic-deps check-stream-deps build-container bazzite-build bazzite-rebuild-image bazzite-run-nested bazzite-run-standalone lem-container lem-rebuild-image lem-install test test-wlroots test-slice3 test-m1 test-m2 test-hardening test-floating test-editor test-shell-palette test-settings test-clipboard-editor test-motif-theme test-all run-nested run-standalone clean

all: mock wlroots $(if $(KMS_AVAILABLE),kms) shader font pty term microbench side2 gbc gamepad ts $(if $(shell pkg-config --exists openssl && echo yes),relay)

.PHONY: relay test-relay
relay: $(BUILD_DIR)/libgenerix_relay.so

$(BUILD_DIR)/libgenerix_relay.so: c/relay_tls.c | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@.tmp $< $$(pkg-config --cflags --libs openssl) && mv -f $@.tmp $@

test-relay: mock wlroots font relay
	$(TEST_SBCL) --load tests/test-relay.lisp
	python3 tests/test-relay-wire.py --desktop

.PHONY: folio-tls
ifneq ($(shell pkg-config --atleast-version=3.0 openssl && echo yes),)
all: folio-tls
folio-tls: $(BUILD_DIR)/folio-tls
$(BUILD_DIR)/folio-tls: c/folio_tls.c | $(BUILD_DIR)
	$(CC) $(CFLAGS) -o $@ $< $(shell pkg-config --cflags --libs openssl)
else
folio-tls:
	@echo "Skipping optional Gemini transport (OpenSSL development files unavailable)"
endif

# Optional out-of-process WPE WebKit 2.54+ browser daemon (apps/voyager/c/voyager-wpe).
# Built out-of-tree into build/voyager-*.o -> build/voyager-wpe so apps/voyager/c/ stays
# clean during desktop generation packaging; Generix core and libhal_*.so remain 100%
# WebKit/GLib/GStreamer-free.
VOYAGER_BIN       := $(BUILD_DIR)/voyager-wpe
VOYAGER_AVAILABLE := $(shell pkg-config --exists wpe-webkit-2.0 wpe-platform-2.0 2>/dev/null && echo yes)
VOYAGER_C_SRCS    := apps/voyager/c/main.c apps/voyager/c/ctrl_proto.c apps/voyager/c/engine_wpe.c apps/voyager/c/surface_wayland.c apps/voyager/c/surface_gxbr.c
VOYAGER_OBJS      := $(patsubst apps/voyager/c/%.c,$(BUILD_DIR)/voyager-%.o,$(VOYAGER_C_SRCS))
VOYAGER_HDRS      := apps/voyager/c/voyager_wpe.h c/hal_kms_bridge_proto.h
VOYAGER_PKGS      := wpe-webkit-2.0 wpe-platform-2.0 wpe-platform-headless-2.0 wpe-platform-wayland-2.0
VOYAGER_CFLAGS    := -std=c11 -O2 -Wall -Wextra -Werror -Iapps/voyager/c $(shell pkg-config --cflags $(VOYAGER_PKGS) 2>/dev/null)
VOYAGER_LIBS      := $(shell pkg-config --libs $(VOYAGER_PKGS) 2>/dev/null)

.PHONY: voyager test-voyager test-voyager-conformance
ifeq ($(VOYAGER_AVAILABLE),yes)
all: voyager
voyager: $(VOYAGER_BIN)
$(BUILD_DIR)/voyager-%.o: apps/voyager/c/%.c $(VOYAGER_HDRS) | $(BUILD_DIR)
	$(CC) $(VOYAGER_CFLAGS) -c $< -o $@.tmp && mv -f $@.tmp $@
$(VOYAGER_BIN): $(VOYAGER_OBJS) | $(BUILD_DIR)
	$(CC) -std=c11 -O2 -Wall -Wextra -Werror -rdynamic $(VOYAGER_OBJS) -o $@.tmp $(VOYAGER_LIBS) && mv -f $@.tmp $@
else
voyager:
	@echo "Skipping optional Voyager WPE daemon (wpe-webkit-2.0 / wpe-platform-2.0 unavailable)"
endif

# Optional out-of-process libmpv -> GXBR v2 video daemon (c/generix_mpv -> build/generix-mpv).
# Built out-of-tree into build/gmpv-*.o -> build/generix-mpv; Generix core and libhal_*.so
# remain 100% libmpv-free, and build/generix-mpv links ZERO Wayland/wlroots/GTK/GLib/libhal_*.
GENERIX_MPV_BIN       := $(BUILD_DIR)/generix-mpv
GENERIX_MPV_AVAILABLE := $(shell pkg-config --exists mpv 2>/dev/null && echo yes)
GENERIX_MPV_GL_AVAIL  := $(shell pkg-config --exists egl glesv2 gbm libdrm 2>/dev/null && echo yes)
GENERIX_MPV_C_SRCS    := c/generix_mpv/main.c c/generix_mpv/ctrl_proto.c c/generix_mpv/surface_gxbr.c c/generix_mpv/mpv_engine.c
GENERIX_MPV_OBJS      := $(patsubst c/generix_mpv/%.c,$(BUILD_DIR)/gmpv-%.o,$(GENERIX_MPV_C_SRCS))
GENERIX_MPV_HDRS      := c/generix_mpv/generix_mpv.h c/hal_kms_bridge_proto.h
ifeq ($(GENERIX_MPV_GL_AVAIL),yes)
GENERIX_MPV_CFLAGS    := -std=c11 -O2 -Wall -Wextra -Werror -DGMPV_HAVE_GL_DMABUF -Ic/generix_mpv $(shell pkg-config --cflags mpv egl glesv2 gbm libdrm 2>/dev/null)
GENERIX_MPV_LIBS      := $(shell pkg-config --libs mpv egl glesv2 gbm libdrm 2>/dev/null)
else
GENERIX_MPV_CFLAGS    := -std=c11 -O2 -Wall -Wextra -Werror -Ic/generix_mpv $(shell pkg-config --cflags mpv 2>/dev/null)
GENERIX_MPV_LIBS      := $(shell pkg-config --libs mpv 2>/dev/null)
endif

.PHONY: generix-mpv test-generix-mpv
ifeq ($(GENERIX_MPV_AVAILABLE),yes)
all: generix-mpv
generix-mpv: $(GENERIX_MPV_BIN)
$(BUILD_DIR)/gmpv-%.o: c/generix_mpv/%.c $(GENERIX_MPV_HDRS) | $(BUILD_DIR)
	$(CC) $(GENERIX_MPV_CFLAGS) -c $< -o $@.tmp && mv -f $@.tmp $@
$(GENERIX_MPV_BIN): $(GENERIX_MPV_OBJS) | $(BUILD_DIR)
	$(CC) -std=c11 -O2 -Wall -Wextra -Werror -rdynamic $(GENERIX_MPV_OBJS) -o $@.tmp $(GENERIX_MPV_LIBS) && mv -f $@.tmp $@
else
generix-mpv:
	@echo "Skipping optional generix-mpv GXBR video daemon (libmpv development files unavailable)"
endif

test-voyager: kms font voyager
	$(TEST_SBCL) --load tests/test-voyager.lisp

test-voyager-conformance: kms font voyager
	$(TEST_SBCL) --load tests/test-voyager-conformance.lisp

test-generix-tube: mock font
	$(TEST_SBCL) --load tests/test-generix-tube.lisp

test-generix-mpv: kms font generix-mpv
	$(TEST_SBCL) --load tests/test-generix-mpv.lisp

$(BUILD_DIR):
	mkdir -p $(BUILD_DIR)

mock: $(MOCK_SO)

$(MOCK_SO): c/hal.h c/hal_poll.h c/hal_mock.c | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@.tmp c/hal_mock.c && mv -f $@.tmp $@

check-wlroots-deps:
	@missing=""; \
	command -v wayland-scanner >/dev/null 2>&1 || missing="$$missing wayland-scanner"; \
	for pkg in wayland-protocols wlroots-0.20 wayland-server xkbcommon pixman-1 libdrm; do \
		pkg-config --exists "$$pkg" 2>/dev/null || missing="$$missing pkgconfig($$pkg)"; \
	done; \
	if [ -n "$$missing" ]; then \
		echo "ERROR: Missing Wayland/wlroots build dependencies:$$missing" >&2; \
		echo "  Install the matching -devel packages, or on immutable/atomic distros (e.g. Bazzite)" >&2; \
		echo "  build the C shims in a matching container with: make build-container" >&2; \
		exit 1; \
	fi

check-font-deps:
	@if ! pkg-config --exists freetype2 2>/dev/null; then \
		echo "ERROR: Missing FreeType2 build dependency: pkgconfig(freetype2)" >&2; \
		echo "  Install freetype-devel (or freetype2), or run: make build-container" >&2; \
		exit 1; \
	fi

check-quic-deps:
	@missing=""; \
	if command -v pkg-config >/dev/null 2>&1; then \
		for pkg in libngtcp2 libngtcp2_crypto_gnutls gnutls; do \
			pkg-config --exists "$$pkg" 2>/dev/null || missing="$$missing pkgconfig($$pkg)"; \
		done; \
	else \
		printf '#include <ngtcp2/ngtcp2.h>\nint main(void){return 0;}\n' | $(CC) -x c - -o /dev/null -lngtcp2 2>/dev/null || missing="$$missing libngtcp2"; \
		printf '#include <ngtcp2/ngtcp2_crypto_gnutls.h>\nint main(void){return 0;}\n' | $(CC) -x c - -o /dev/null -lngtcp2_crypto_gnutls -lngtcp2 -lgnutls 2>/dev/null || missing="$$missing libngtcp2_crypto_gnutls"; \
		printf '#include <gnutls/gnutls.h>\nint main(void){return 0;}\n' | $(CC) -x c - -o /dev/null -lgnutls 2>/dev/null || missing="$$missing gnutls"; \
	fi; \
	if [ -n "$$missing" ]; then \
		echo "ERROR: Missing generix-quic build dependencies:$$missing" >&2; \
		echo "  Arch:   pacman -S libngtcp2 gnutls" >&2; \
		echo "  Debian: apt-get install libngtcp2-dev libngtcp2-crypto-gnutls-dev libgnutls28-dev" >&2; \
		exit 1; \
	fi

check-stream-deps: check-quic-deps
	@missing=""; \
	command -v wayland-scanner >/dev/null 2>&1 || missing="$$missing wayland-scanner"; \
	test -f "$(WAYLAND_PROTOCOLS)/stable/xdg-shell/xdg-shell.xml" || missing="$$missing wayland-protocols(xdg-shell.xml)"; \
	if command -v pkg-config >/dev/null 2>&1; then \
		for pkg in liblz4 opus libavcodec libavutil libswscale wayland-client xkbcommon; do \
			pkg-config --exists "$$pkg" 2>/dev/null || missing="$$missing pkgconfig($$pkg)"; \
		done; \
	else \
		printf '#include <lz4.h>\nint main(void){return 0;}\n' | $(CC) -x c - -o /dev/null -llz4 2>/dev/null || missing="$$missing liblz4"; \
		printf '#include <opus/opus.h>\nint main(void){return 0;}\n' | $(CC) -x c - -o /dev/null -lopus 2>/dev/null || missing="$$missing opus"; \
		printf '#include <libavcodec/avcodec.h>\nint main(void){return 0;}\n' | $(CC) -x c - -o /dev/null -lavcodec 2>/dev/null || missing="$$missing libavcodec"; \
		printf '#include <libavutil/avutil.h>\nint main(void){return 0;}\n' | $(CC) -x c - -o /dev/null -lavutil 2>/dev/null || missing="$$missing libavutil"; \
		printf '#include <libswscale/swscale.h>\nint main(void){return 0;}\n' | $(CC) -x c - -o /dev/null -lswscale 2>/dev/null || missing="$$missing libswscale"; \
		printf '#include <wayland-client.h>\nint main(void){return 0;}\n' | $(CC) -x c - -o /dev/null -lwayland-client 2>/dev/null || missing="$$missing wayland-client"; \
		printf '#include <xkbcommon/xkbcommon.h>\nint main(void){return 0;}\n' | $(CC) -x c - -o /dev/null -lxkbcommon 2>/dev/null || missing="$$missing xkbcommon"; \
	fi; \
	if [ -n "$$missing" ]; then \
		echo "ERROR: Missing generix-stream build dependencies:$$missing" >&2; \
		echo "  Arch:   pacman -S libngtcp2 gnutls lz4 opus ffmpeg wayland wayland-protocols libxkbcommon" >&2; \
		echo "  Debian: apt-get install libngtcp2-dev libngtcp2-crypto-gnutls-dev libgnutls28-dev liblz4-dev libopus-dev libavcodec-dev libavutil-dev libswscale-dev libwayland-dev wayland-protocols libxkbcommon-dev" >&2; \
		exit 1; \
	fi

build-container:
	./scripts/build-container.sh all

# Bazzite / atomic-Fedora convenience targets (containerized native builds,
# zero host -devel layering, kmscon-safe standalone launch).
bazzite-build: build-container

bazzite-rebuild-image:
	./scripts/build-container.sh --rebuild-image all

# Native Lem editor (SDL2 Wayland + ncurses) containerized Fedora build
lem-container:
	./scripts/build-lem-container.sh

lem-rebuild-image:
	./scripts/build-lem-container.sh --rebuild-image

lem-install:
	./scripts/build-lem-container.sh --install

$(XDG_HDR): | $(BUILD_DIR)
	@$(MAKE) --no-print-directory check-wlroots-deps
	wayland-scanner server-header \
		$(WAYLAND_PROTOCOLS)/stable/xdg-shell/xdg-shell.xml $@

$(XDG_OUTPUT_HDR): | $(BUILD_DIR)
	@$(MAKE) --no-print-directory check-wlroots-deps
	wayland-scanner server-header \
		$(WAYLAND_PROTOCOLS)/unstable/xdg-output/xdg-output-unstable-v1.xml $@

$(XDG_OUTPUT_SRC): | $(BUILD_DIR)
	@$(MAKE) --no-print-directory check-wlroots-deps
	wayland-scanner private-code \
		$(WAYLAND_PROTOCOLS)/unstable/xdg-output/xdg-output-unstable-v1.xml $@

wlroots: $(WLROOTS_SO)

$(WLROOTS_OBJ): $(BUILD_DIR)/%.o: c/%.c c/hal.h c/hal_poll.h c/hal_wlroots_priv.h $(XDG_HDR) $(XDG_OUTPUT_HDR) $(XDG_OUTPUT_SRC) | $(BUILD_DIR) check-wlroots-deps
	$(CC) $(CFLAGS) $(WLR_CFLAGS) $(EGL_CFLAGS) -c -o $@.tmp $< && mv -f $@.tmp $@

$(WLROOTS_SO): $(WLROOTS_OBJ)
	$(CC) $(LDFLAGS) -o $@.tmp $^ $(WLR_LIBS) $(EGL_LIBS) && mv -f $@.tmp $@

kms: $(KMS_SO)

$(KMS_OBJ): $(BUILD_DIR)/%.o: c/%.c c/hal.h c/hal_poll.h c/hal_kms_priv.h c/hal_kms_bridge_proto.h | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(KMS_CFLAGS) -c -o $@.tmp $< && mv -f $@.tmp $@

$(KMS_SO): $(KMS_OBJ)
	$(CC) $(LDFLAGS) -o $@.tmp $^ $(KMS_LIBS) -lm -ldl && mv -f $@.tmp $@

wl-bridge: $(BRIDGE_BIN)

$(BRIDGE_BIN): c/generix_wl_bridge.c c/hal.h c/hal_kms_bridge_proto.h $(XDG_OUTPUT_HDR) $(XDG_OUTPUT_SRC) | $(BUILD_DIR)
	@test -f $(XDG_HDR) || wayland-scanner server-header $(WAYLAND_PROTOCOLS)/stable/xdg-shell/xdg-shell.xml $(XDG_HDR)
	$(CC) $(CFLAGS) $(WLR_CFLAGS) -o $@.tmp c/generix_wl_bridge.c $(WLR_LIBS) -lm && mv -f $@.tmp $@

quic: $(QUIC_SO)

$(QUIC_SO): c/generix_quic.h c/generix_quic.c | $(BUILD_DIR) check-quic-deps
	$(CC) $(CFLAGS) $(QUIC_CFLAGS) $(LDFLAGS) -o $@.tmp c/generix_quic.c $(QUIC_LIBS) && mv -f $@.tmp $@

gxbr-client: $(GXBR_CLI_SO)

$(GXBR_CLI_SO): c/gxbr_client.h c/gxbr_client.c c/hal_kms_bridge_proto.h | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@.tmp c/gxbr_client.c && mv -f $@.tmp $@

stream: $(STREAM_BIN)

$(STREAM_BIN): c/generix_stream.c c/generix_stream_wl_sink.c c/generix_stream_wl_sink.h c/generix_stream_video.c c/generix_stream_video.h c/generix_stream_audio.c c/generix_stream_audio.h c/generix_stream_gamepad.c c/generix_stream_gamepad.h c/generix_stream_wire.h c/generix_quic.h c/hal_kms_bridge_proto.h $(QUIC_SO) | $(BUILD_DIR) check-stream-deps
	@test -f $(BUILD_DIR)/xdg-shell-client-protocol.h || wayland-scanner client-header $(WAYLAND_PROTOCOLS)/stable/xdg-shell/xdg-shell.xml $(BUILD_DIR)/xdg-shell-client-protocol.h
	@test -f $(BUILD_DIR)/xdg-shell-protocol.c || wayland-scanner private-code $(WAYLAND_PROTOCOLS)/stable/xdg-shell/xdg-shell.xml $(BUILD_DIR)/xdg-shell-protocol.c
	$(CC) $(CFLAGS) $(QUIC_CFLAGS) $(LZ4_CFLAGS) $(STREAM_MEDIA_CFLAGS) -I$(BUILD_DIR) -o $@.tmp c/generix_stream.c c/generix_stream_wl_sink.c c/generix_stream_video.c c/generix_stream_audio.c c/generix_stream_gamepad.c $(BUILD_DIR)/xdg-shell-protocol.c \
		-L$(BUILD_DIR) -Wl,-rpath,'$$ORIGIN/../build:$$ORIGIN' -lgenerix_quic $(LZ4_LIBS) $(STREAM_MEDIA_LIBS) $(STREAM_WL_LIBS) && mv -f $@.tmp $@

$(BUILD_DIR)/test_generix_quic: tests/test_generix_quic.c c/generix_quic.h $(QUIC_SO) | $(BUILD_DIR)
	$(CC) $(CFLAGS) -o $@.tmp tests/test_generix_quic.c -L$(BUILD_DIR) -Wl,-rpath,'$$ORIGIN' -lgenerix_quic && mv -f $@.tmp $@

$(BUILD_DIR)/test_generix_video: tests/test_generix_video.c c/generix_stream_video.c c/generix_stream_video.h | $(BUILD_DIR)
	$(CC) $(CFLAGS) -o $@.tmp tests/test_generix_video.c c/generix_stream_video.c $(STREAM_MEDIA_LIBS) && mv -f $@.tmp $@

$(BUILD_DIR)/test_generix_audio: tests/test_generix_audio.c c/generix_stream_audio.c c/generix_stream_audio.h c/generix_quic.h $(QUIC_SO) | $(BUILD_DIR)
	$(CC) $(CFLAGS) -o $@.tmp tests/test_generix_audio.c c/generix_stream_audio.c -L$(BUILD_DIR) -Wl,-rpath,'$$ORIGIN' -lgenerix_quic $(STREAM_MEDIA_LIBS) && mv -f $@.tmp $@

test-quic: $(BUILD_DIR)/test_generix_quic
	./$(BUILD_DIR)/test_generix_quic

test-generix-stream: kms wlroots wl-bridge quic gxbr-client stream $(BUILD_DIR)/wl-bridge-client $(BUILD_DIR)/test_generix_quic $(BUILD_DIR)/test_generix_video $(BUILD_DIR)/test_generix_audio font pty term
	./$(BUILD_DIR)/test_generix_quic
	./$(BUILD_DIR)/test_generix_video
	./$(BUILD_DIR)/test_generix_audio
	$(TEST_SBCL) --load tests/test-generix-stream.lisp
	$(TEST_SBCL) --load tests/test-generix-stream-m2.lisp
	$(TEST_SBCL) --load tests/test-generix-stream-m3.lisp
	$(TEST_SBCL) --load tests/test-generix-stream-wl-sink.lisp

shader: $(SHADER_SO)

$(SHADER_SO): $(GLISP_DIR)/c/glisp_egl.h $(GLISP_DIR)/c/glisp_egl.c | $(BUILD_DIR)
	@test -r "$(GLISP_DIR)/glisp.asd" || { echo "Set GLISP_DIR to the cl-LILAC/glisp checkout" >&2; exit 1; }
	$(CC) $(CFLAGS) $(EGL_CFLAGS) $(LDFLAGS) -o $@.tmp "$(GLISP_DIR)/c/glisp_egl.c" $(EGL_LIBS) -lm && mv -f $@.tmp $@

font: $(FONT_SO)

GENERIX_FONT_REPO ?= $(firstword $(wildcard $(CURDIR)/../generix-font $(HOME)/Repos/lilac/generix-font $(HOME)/Repos/cl-lilac/generix-font))

install-fonts:
	@if [ -n "$(GENERIX_FONT_REPO)" ] && [ -f "$(GENERIX_FONT_REPO)/Makefile" ]; then \
		$(MAKE) -C "$(GENERIX_FONT_REPO)" install; \
	else \
		echo "generix-font repo not found locally. Clone and install with:" >&2; \
		echo "  git clone https://github.com/cl-LILAC/generix-font.git ../generix-font && make install-fonts" >&2; \
		exit 1; \
	fi

$(FONT_SO): c/font_ft.c | $(BUILD_DIR)
	@$(MAKE) --no-print-directory check-font-deps
	$(CC) $(CFLAGS) $(FT_CFLAGS) $(LDFLAGS) -o $@.tmp c/font_ft.c $(FT_LIBS) && mv -f $@.tmp $@

pty: $(PTY_SO)

$(PTY_SO): c/pty_helper.c | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@.tmp c/pty_helper.c -lutil && mv -f $@.tmp $@

term: $(TERM_SO)

$(TERM_SO): c/term_emu.c c/term_emu.h | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@.tmp c/term_emu.c -lutil && mv -f $@.tmp $@

microbench: $(MICROBENCH_SO)

$(MICROBENCH_SO): c/microbench_serial.c c/microbench_serial.h | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@.tmp c/microbench_serial.c -lutil && mv -f $@.tmp $@

ifeq ($(CXX_AVAILABLE),yes)
side2-grid: $(SIDE2_GRID_SO)

$(SIDE2_PAINTER_O): c/side2_term_painter.cpp c/side2_term_painter.hpp | $(BUILD_DIR)
	$(CXX) -std=c++17 -O2 -fPIC -fvisibility=hidden -Wall -Wextra -Werror -c -o $@.tmp $< && mv -f $@.tmp $@

$(SIDE2_GRID_O): c/side2_grid_cabi.cpp c/side2_grid_cabi.hpp c/side2_term_painter.hpp | $(BUILD_DIR)
	$(CXX) -std=c++17 -O2 -fPIC -pthread -fvisibility=hidden -Wall -Wextra -Werror -c -o $@.tmp $< && mv -f $@.tmp $@

$(SIDE2_GRID_SO): $(SIDE2_GRID_O) $(SIDE2_PAINTER_O)
	$(CXX) $(LDFLAGS) -o $@.tmp $^ && mv -f $@.tmp $@
else
side2-grid:
	@if [ "$${SIDE2_REQUIRE_NATIVE:-0}" = "1" ]; then \
		echo "ERROR: SIDE2_REQUIRE_NATIVE=1 set, but $(CXX) is unavailable for side2-grid." >&2; \
		exit 1; \
	fi
	@echo "side2-grid skipped: no $(CXX) available."
endif

side2: side2-grid
	@test -r "$(CL_SIDE2_DIR)/cl-side2.asd" || { echo "Set CL_SIDE2_DIR to the cl-side2 checkout" >&2; exit 1; }

ifeq ($(GBC_AVAILABLE),yes)
gbc: $(GBC_SO)

$(GBC_SO): c/gbc_sameboy_shim.h c/gbc_sameboy_shim.c $(SAMEBOY_DIR)/build/lib/libsameboy.so | $(BUILD_DIR)
	$(CC) $(CFLAGS) -I$(SAMEBOY_DIR)/Core $(LDFLAGS) -o $@.tmp c/gbc_sameboy_shim.c \
		-L$(SAMEBOY_DIR)/build/lib -Wl,-rpath,'$$ORIGIN/../lib:$(SAMEBOY_DIR)/build/lib' -lsameboy -lm -ldl && mv -f $@.tmp $@
	@if [ -d "$(SAMEBOY_DIR)/build/bin/BootROMs" ]; then \
		mkdir -p $(BUILD_DIR)/bootroms && cp -f "$(SAMEBOY_DIR)"/build/bin/BootROMs/*.bin $(BUILD_DIR)/bootroms/ 2>/dev/null || true; \
	fi
else
gbc:
	@echo "gbc shim skipped: no built SameBoy at SAMEBOY_DIR=$(SAMEBOY_DIR) (need Core/gb.h + build/lib/libsameboy.so)."
endif

gamepad: $(GAMEPAD_SO)

$(GAMEPAD_SO): c/gbc_gamepad.h c/gbc_gamepad.c | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@.tmp c/gbc_gamepad.c && mv -f $@.tmp $@

GBC_MCP_CORE := $(BUILD_DIR)/generix-gbc-mcp.core

gbc-mcp-core: gbc gamepad | $(BUILD_DIR)
	sbcl --noinform --disable-debugger --non-interactive \
		--eval '(require :asdf)' \
		--eval '(asdf:load-asd "$(CURDIR)/generix.asd")' \
		--eval '(asdf:load-system "generix/chroma")' \
		--eval '(generix.gbc-studio:build-gbc-mcp-core "$(CURDIR)/$(GBC_MCP_CORE)")'

gbc-test-rom: $(GBC_TEST_ROM)

ifeq ($(TS_AVAILABLE),yes)
ts: $(TS_SO)

$(TS_SO): c/ts_shim.c | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(TS_CFLAGS) $(LDFLAGS) -o $@.tmp c/ts_shim.c $(TS_LIBS) -ldl && mv -f $@.tmp $@
else
ts:
	@echo "ts shim skipped: pkgconfig(tree-sitter) not found. generix.syntax uses pure-Lisp scanners."
endif

test-ide: mock font ts
	$(TEST_SBCL) --load tests/test-lisp-intel.lisp
	$(TEST_SBCL) --load tests/test-lisp-structural.lisp
	$(TEST_SBCL) --load tests/test-syntax-engine.lisp
	$(TEST_SBCL) --load tests/test-lsp-client.lisp
	$(TEST_SBCL) --load tests/test-workbench-ide.lisp

test-shader-compiler:
	$(TEST_SBCL) --load tests/test-shader-compiler.lisp

test-shader-gpu: mock wlroots shader
	$(TEST_SBCL) --load tests/test-shader-gpu.lisp

test-shader-desktop: mock wlroots font pty shader
	$(TEST_SBCL) --load tests/test-shader-desktop.lisp

test-gpu-ui: mock wlroots font pty term shader
	$(TEST_SBCL) --load tests/test-gpu-ui.lisp

test-hal-kms: kms font pty term
	$(TEST_SBCL) --load tests/test-hal-kms.lisp

.PHONY: test-display-profiles test-display-profiles-bridge
test-display-profiles: kms font pty term
	$(TEST_SBCL) --load tests/test-display-profiles.lisp

test-display-profiles-bridge: export GENERIX_TEST_DISPLAY_BRIDGE = 1
test-display-profiles-bridge: kms font pty term wl-bridge $(BUILD_DIR)/wl-bridge-client
	$(TEST_SBCL) --load tests/test-display-profiles.lisp

test-phase-c-bridge: kms wl-bridge $(BUILD_DIR)/wl-bridge-client font pty term
	$(TEST_SBCL) --load tests/test-phase-c-bridge.lisp

$(BUILD_DIR)/wl-bridge-client: tests/wl-bridge-client.c | $(BUILD_DIR)
	@test -f $(BUILD_DIR)/xdg-shell-client-protocol.h || wayland-scanner client-header $(WAYLAND_PROTOCOLS)/stable/xdg-shell/xdg-shell.xml $(BUILD_DIR)/xdg-shell-client-protocol.h
	@test -f $(BUILD_DIR)/xdg-shell-protocol.c || wayland-scanner private-code $(WAYLAND_PROTOCOLS)/stable/xdg-shell/xdg-shell.xml $(BUILD_DIR)/xdg-shell-protocol.c
	@test -f $(BUILD_DIR)/xdg-decoration-client-protocol.h || wayland-scanner client-header $(WAYLAND_PROTOCOLS)/unstable/xdg-decoration/xdg-decoration-unstable-v1.xml $(BUILD_DIR)/xdg-decoration-client-protocol.h
	@test -f $(BUILD_DIR)/xdg-decoration-protocol.c || wayland-scanner private-code $(WAYLAND_PROTOCOLS)/unstable/xdg-decoration/xdg-decoration-unstable-v1.xml $(BUILD_DIR)/xdg-decoration-protocol.c
	$(CC) $(CFLAGS) -I$(BUILD_DIR) -o $@.tmp tests/wl-bridge-client.c $(BUILD_DIR)/xdg-shell-protocol.c $(BUILD_DIR)/xdg-decoration-protocol.c -lwayland-client && mv -f $@.tmp $@

$(BUILD_DIR)/x11-bridge-client: tests/x11-bridge-client.c | $(BUILD_DIR)
	$(CC) $(CFLAGS) -o $@.tmp tests/x11-bridge-client.c $$(pkg-config --cflags --libs xcb) && mv -f $@.tmp $@

$(GBC_TEST_ROM): tests/gbc-fixtures/test_rom.asm | $(BUILD_DIR)
	@if command -v rgbasm >/dev/null 2>&1 && command -v rgblink >/dev/null 2>&1 && command -v rgbfix >/dev/null 2>&1; then \
		rgbasm -o $(BUILD_DIR)/test_rom.o tests/gbc-fixtures/test_rom.asm && \
		rgblink -n $(GBC_TEST_SYM) -o $@.tmp $(BUILD_DIR)/test_rom.o && \
		rgbfix -v -p 0xFF -C $@.tmp && \
		mv -f $@.tmp $@; \
	else \
		echo "gbc-test-rom skipped: rgbds (rgbasm/rgblink/rgbfix) not installed."; \
	fi

TEST_HOME := $(CURDIR)/$(BUILD_DIR)/test-home
TEST_PREP := mkdir -p $(TEST_HOME) && rm -rf $(TEST_HOME)/.config $(TEST_HOME)/.local
TEST_ENV  := HOME=$(TEST_HOME) XDG_CONFIG_HOME=$(TEST_HOME)/.config XDG_CACHE_HOME=$(HOME)/.cache $(if $(CL_SIDE2_DIR),CL_SIDE2_DIR=$(CL_SIDE2_DIR)) $(if $(GLISP_DIR),GLISP_DIR=$(GLISP_DIR))
TEST_SBCL := $(TEST_PREP) && $(TEST_ENV) sbcl --noinform --non-interactive

test: mock
	$(TEST_SBCL) --load tests/run-tests.lisp

test-side2: mock font side2
	$(TEST_SBCL) --load tests/test-side2.lisp
	$(TEST_SBCL) --load tests/test-side2-detach.lisp
	$(TEST_SBCL) --load tests/test-side2-sort-cleanup.lisp
	$(TEST_SBCL) --load tests/test-side2-activity.lisp
	$(TEST_PREP) && $(TEST_ENV) python3 tests/side2-integration.py

.PHONY: test-side2-capture
test-side2-capture: wlroots font side2
	$(TEST_PREP) && $(TEST_ENV) GENERIX_SIDE2_CAPTURE=1 sbcl --noinform --non-interactive --load tests/test-side2.lisp

test-wlroots: wlroots font $(BUILD_DIR)/wl-bridge-client
	$(TEST_SBCL) --load tests/test-wlroots.lisp

test-slice3: wlroots font $(BUILD_DIR)/wl-bridge-client
	$(TEST_SBCL) --load tests/test-slice3.lisp

test-m1: wlroots font $(BUILD_DIR)/wl-bridge-client
	$(TEST_SBCL) --load tests/test-m1.lisp

test-m2: wlroots font $(BUILD_DIR)/wl-bridge-client
	$(TEST_SBCL) --load tests/test-m2.lisp

test-hardening: wlroots font
	$(TEST_SBCL) --load tests/test-hardening.lisp

.PHONY: test-input-fault-guard
test-input-fault-guard: mock font
	$(TEST_SBCL) --load tests/test-input-fault-guard.lisp

test-floating: wlroots font $(BUILD_DIR)/wl-bridge-client
	$(TEST_SBCL) --load tests/test-floating.lisp

test-editor: wlroots font
	$(TEST_SBCL) --load tests/test-editor.lisp

test-shell-palette: wlroots font pty
	$(TEST_SBCL) --load tests/test-shell-palette.lisp

test-settings: wlroots font
	$(TEST_SBCL) --load tests/test-settings.lisp

.PHONY: test-navigation-taps test-key-actions
test-all: test-key-actions

test-navigation-taps: $(WLROOTS_OBJ)
	$(CC) $(CFLAGS) $(WLR_CFLAGS) -Ic -Wl,--wrap=wlr_seat_keyboard_notify_key,--wrap=wlr_seat_keyboard_notify_modifiers -o $(BUILD_DIR)/test-navigation-taps tests/test-navigation-taps.c $(WLROOTS_OBJ) $(WLR_LIBS) $(EGL_LIBS) -lm
	$(BUILD_DIR)/test-navigation-taps

test-key-actions: test-navigation-taps mock font term
	$(TEST_SBCL) --load tests/test-key-actions.lisp

.PHONY: test-clipboard-selection
test-clipboard-selection: $(WLROOTS_OBJ)
	$(CC) $(CFLAGS) $(WLR_CFLAGS) -Ic -o $(BUILD_DIR)/test-clipboard-selection tests/test-clipboard-selection.c $(WLROOTS_OBJ) $(WLR_LIBS) $(EGL_LIBS) -lm
	$(BUILD_DIR)/test-clipboard-selection

test-clipboard-editor: wlroots font pty term
	$(TEST_SBCL) --load tests/test-clipboard-editor.lisp

test-motif-theme: wlroots font pty $(BUILD_DIR)/wl-bridge-client
	$(TEST_SBCL) --load tests/test-motif-theme.lisp

test-litho-theme: wlroots font pty term
	$(TEST_SBCL) --load tests/test-litho-theme.lisp
	$(TEST_PREP) && GENERIX_LITHO_CAPTURE=1 $(TEST_ENV) sbcl --noinform --non-interactive --load tests/test-litho-theme.lisp

test-dogfood-a: wlroots font pty
	$(TEST_SBCL) --load tests/test-dogfood-a.lisp

test-dogfood-b-protocols: wlroots font pty
	$(TEST_SBCL) --load tests/test-dogfood-b-protocols.lisp

test-dogfood-b-desktop: wlroots font pty
	$(TEST_SBCL) --load tests/test-dogfood-b-desktop.lisp

test-dogfood-c-qol: wlroots font pty
	$(TEST_SBCL) --load tests/test-dogfood-c-qol.lisp

test-dogfood-fixes: wlroots font pty
	$(TEST_SBCL) --load tests/test-dogfood-fixes.lisp

.PHONY: test-ui-toolkit test-ui-primitives
test-ui-primitives: font
	$(TEST_SBCL) --load tests/test-ui-primitives.lisp

test-ui-toolkit: mock wlroots font $(BUILD_DIR)/wl-bridge-client
	$(TEST_SBCL) --load tests/test-ui-toolkit.lisp
	$(TEST_PREP) && GENERIX_UI_CAPTURE=1 $(TEST_ENV) sbcl --noinform --non-interactive --load tests/test-ui-toolkit.lisp

.PHONY: test-workbench-core test-workbench test-workbench-dogfood test-workbench-juice test-workbench-settings test-workbench-palette test-workbench-mcp test-sheet
.PHONY: test-epoch test-herbarium test-world test-world-workbench test-workbench-splits
test-world:
	$(TEST_SBCL) --load tests/test-world.lisp

test-epoch: mock font
	$(TEST_SBCL) --load tests/test-epoch.lisp

test-herbarium: mock font
	$(TEST_SBCL) --load tests/test-herbarium.lisp

test-world-workbench: mock font $(if $(GENERIX_WORLD_CAPTURE),wlroots)
	$(TEST_SBCL) --load tests/test-world-workbench.lisp

test-workbench-splits: mock font pty term
	$(TEST_SBCL) --load tests/test-workbench-splits.lisp

test-workbench-core:
	$(TEST_SBCL) --load tests/test-workbench-core.lisp

test-workbench: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-workbench.lisp
	$(TEST_PREP) && GENERIX_WORKBENCH_CAPTURE=1 $(TEST_ENV) sbcl --noinform --non-interactive --load tests/test-workbench.lisp

test-workbench-dogfood: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-workbench-dogfood.lisp
	$(TEST_PREP) && GENERIX_DOGFOOD_CAPTURE=1 $(TEST_ENV) sbcl --noinform --non-interactive --load tests/test-workbench-dogfood.lisp

test-workbench-juice: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-workbench-juice.lisp
	$(TEST_PREP) && GENERIX_JUICE_CAPTURE=1 $(TEST_ENV) sbcl --noinform --non-interactive --load tests/test-workbench-juice.lisp

# Remote-shell awareness: which host a terminal tab is on, and how the Workbench
# glish tab marks it. GENERIX_REMOTE_CAPTURE=1 also writes one PNG per theme.
.PHONY: test-terminal-remote
test-all: test-terminal-remote
test-terminal-remote: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-terminal-remote.lisp

# Terminals, launched apps and Lisp Shell commands start without the desktop's own settings.
.PHONY: test-child-settings
test-all: test-child-settings
test-child-settings: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-child-settings.lisp

# Typing particles and the terminal's idle and output poll allocation gates.
.PHONY: test-terminal-juice
test-all: test-terminal-juice
test-terminal-juice: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-terminal-juice.lisp

test-workbench-settings: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-workbench-settings.lisp
	$(TEST_PREP) && GENERIX_SETTINGS_CAPTURE=1 $(TEST_ENV) sbcl --noinform --non-interactive --load tests/test-workbench-settings.lisp

.PHONY: test-workbench-meta-run
test-all: test-workbench-meta-run
test-workbench-meta-run: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-workbench-meta-run.lisp

test-workbench-palette: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-workbench-palette.lisp

test-workbench-mcp: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-workbench-mcp.lisp

test-sheet: mock font pty term
	$(TEST_SBCL) --load tests/test-sheet.lisp

.PHONY: test-fb-backend test-activities-rules test-shadow-realm test-desktop-tools test-activity-monitor test-hardware-rack test-image-studio test-screenshot-overlay test-calendar test-screensaver test-weather test-handbook test-signal test-smallweb test-folio-hn test-irc test-llm-chat test-diffusion-studio test-service-manager test-passwords test-input-power test-lispcalc test-lispamp test-afterimage test-file-browser-v2 test-wave-a-wm test-wave-b-apps test-extensible-bar test-media-controls test-wave-c1 test-wave-f1 test-wave-f2 test-nyxt-bridge test-displays test-multimon test-display-policies test-agentic test-agent-bus test-agent-bus-ui test-merge-train test-switchyard-cli-stub
test-fb-backend:
	$(TEST_SBCL) --load tests/test-fb-backend.lisp

test-shadow-realm: mock font
	$(TEST_SBCL) --load tests/test-shadow-realm.lisp

test-activities-rules: mock wlroots font
	$(TEST_SBCL) --load tests/test-activities-rules.lisp

test-desktop-tools: mock wlroots font
	$(TEST_SBCL) --load tests/test-desktop-tools.lisp

test-activity-monitor: mock wlroots font
	$(TEST_SBCL) --load tests/test-activity-monitor.lisp

test-hardware-rack: wlroots font
	$(TEST_SBCL) --load tests/test-hardware-rack.lisp

test-image-studio: mock wlroots font
	$(TEST_SBCL) --load tests/test-image-studio.lisp

test-screenshot-overlay: mock wlroots font
	$(TEST_SBCL) --load tests/test-screenshot-overlay.lisp

.PHONY: bench-screensaver test-screensaver
bench-screensaver: shader
	$(TEST_SBCL) --load tests/bench-screensaver.lisp

test-screensaver: mock wlroots font shader
	$(TEST_SBCL) --load tests/test-screensaver.lisp

.PHONY: test-garden
test-garden: wlroots font
	$(TEST_SBCL) --load tests/test-garden.lisp

.PHONY: test-mahjong
test-mahjong: wlroots font
	$(TEST_SBCL) --load tests/test-mahjong.lisp

.PHONY: test-solitaire
test-solitaire: wlroots font
	$(TEST_SBCL) --load tests/test-solitaire.lisp

test-calendar: mock wlroots font
	$(TEST_SBCL) --load tests/test-calendar.lisp

test-weather: mock wlroots font
	$(TEST_SBCL) --load tests/test-weather.lisp

test-handbook: mock wlroots font
	$(TEST_SBCL) --load tests/test-handbook.lisp

# lilac-os includes handbook/ when assembling a desktop generation.
HANDBOOK_DIR ?= ../generix-handbook
.PHONY: stage-handbook
stage-handbook:
	install -d handbook/edition/figures
	install -m644 "$(HANDBOOK_DIR)"/examples/figures/*.png handbook/edition/figures/
	install -m644 "$(HANDBOOK_DIR)/examples/handbook.json" handbook/edition/

test-signal: mock wlroots font
	$(TEST_SBCL) --load tests/test-signal.lisp

test-smallweb: mock wlroots font folio-tls
	$(TEST_SBCL) --load tests/test-smallweb.lisp
	python3 -B tests/test-folio-transports.py

.PHONY: test-folio-packages
test-folio-packages: export GENERIX_FOLIO_PACKAGES = 1
test-folio-packages: test-folio-hn

test-folio-hn: mock wlroots font
	$(TEST_SBCL) --load tests/test-folio-hn.lisp

test-irc: mock wlroots font
	$(TEST_SBCL) --load tests/test-irc.lisp

test-llm-chat: mock wlroots font
	$(TEST_SBCL) --load tests/test-llm-chat.lisp

test-microbench-core: microbench
	$(TEST_SBCL) --load tests/test-microbench-core.lisp

.PHONY: test-microbench-backends
test-microbench-backends: microbench
	$(TEST_SBCL) --load tests/test-microbench-backends.lisp

.PHONY: test-microbench-gui
test-microbench-gui: mock wlroots font microbench
	$(TEST_SBCL) --load tests/test-microbench-gui.lisp

.PHONY: test-microbench-tui
test-microbench-tui: microbench
	$(TEST_SBCL) --load tests/test-microbench-tui.lisp

.PHONY: test-microbench-mcp
test-microbench-mcp: microbench
	$(TEST_SBCL) --load tests/test-microbench-mcp.lisp

test-diffusion-studio: mock wlroots font
	$(TEST_SBCL) --load tests/test-diffusion-studio.lisp

test-service-manager: mock wlroots font
	$(TEST_SBCL) --load tests/test-service-manager.lisp

test-passwords: mock wlroots font
	$(TEST_SBCL) --load tests/test-passwords.lisp

test-git-core:
	$(TEST_SBCL) --load tests/test-git-core.lisp

test-ui-diff: mock font
	$(TEST_SBCL) --load tests/test-ui-diff.lisp

.PHONY: test-code-insight
test-all: test-code-insight
test-code-insight: mock wlroots font
	$(TEST_SBCL) --load tests/test-code-insight.lisp

test-git-workbench: mock wlroots font
	$(TEST_SBCL) --load tests/test-git-workbench.lisp

test-git-phase2: mock wlroots font
	$(TEST_SBCL) --load tests/test-git-phase2.lisp

test-input-power: mock wlroots font
	$(TEST_SBCL) --load tests/test-input-power.lisp

test-lispcalc: wlroots font
	$(TEST_SBCL) --load tests/test-lispcalc.lisp

.PHONY: test-conductor
test-all: test-conductor
test-conductor: mock wlroots shader font pty term side2 microbench
	$(TEST_SBCL) --load tests/test-conductor.lisp

test-afterimage: wlroots font
	$(TEST_SBCL) --load tests/test-afterimage.lisp

test-lispamp: wlroots font
	$(TEST_SBCL) --load tests/test-lispamp.lisp

test-file-browser-v2: mock wlroots font
	$(TEST_SBCL) --load tests/test-file-browser-v2.lisp

test-wave-a-wm: mock wlroots font
	$(TEST_SBCL) --load tests/test-wave-a-wm.lisp

test-wave-b-apps: mock wlroots font
	$(TEST_SBCL) --load tests/test-wave-b-apps.lisp

.PHONY: test-studio-reveal
test-studio-reveal: mock font
	$(TEST_SBCL) --load tests/test-studio-reveal.lisp

.PHONY: test-local-listeners
test-local-listeners: mock font
	$(TEST_SBCL) --load tests/test-local-listeners.lisp

test-all: test-studio-reveal test-local-listeners

.PHONY: test-temperature
test-all: test-temperature
test-temperature: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-temperature.lisp

test-extensible-bar: mock wlroots font
	$(TEST_SBCL) --load tests/test-extensible-bar.lisp

test-media-controls: mock wlroots font
	$(TEST_SBCL) --load tests/test-media-controls.lisp

test-wave-c1: mock wlroots font pty
	$(TEST_SBCL) --load tests/test-wave-c1.lisp

test-wave-f1: mock wlroots font
	$(TEST_SBCL) --load tests/test-wave-f1.lisp

test-wave-f2: mock wlroots font pty
	$(TEST_SBCL) --load tests/test-wave-f2.lisp

test-nyxt-bridge: mock wlroots font
	$(TEST_SBCL) --load tests/test-nyxt-bridge.lisp

test-displays: mock wlroots font
	$(TEST_SBCL) --load tests/test-displays.lisp

.PHONY: test-send-display
test-all: test-send-display
test-send-display: mock font pty term
	$(TEST_SBCL) --load tests/test-send-display.lisp

test-multimon: mock wlroots font
	$(TEST_SBCL) --load tests/test-multimon.lisp

test-display-policies: mock wlroots font
	$(TEST_SBCL) --load tests/test-display-policies.lisp

test-agent-bus: mock font
	$(TEST_SBCL) --load tests/test-agent-bus.lisp

test-merge-train:
	$(TEST_SBCL) --load tests/test-merge-train.lisp

test-agent-bus-ui: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-agent-bus-ui.lisp

test-agentic: mock wlroots font
	$(TEST_SBCL) --load tests/test-agentic.lisp

test-switchyard-cli-stub: mock font
	$(TEST_SBCL) --load tests/test-switchyard-cli-stub.lisp

.PHONY: test-plugins test-ergonomics-phase1 test-ergonomics-phase2 test-ergonomics-phase3 test-ergonomics-phase4 test-wave-g1a test-wave-g1b test-wave-g2 test-wave-g3 test-wave-g4a test-wave-g4b test-wave-j1 test-wave-j2 test-wave-j3 test-wave-j4 test-wave-k1 test-wave-k2 test-wave-k3 test-wave-k4

test-plugins: mock wlroots font pty
	$(TEST_SBCL) --load tests/test-plugins.lisp

test-ergonomics-phase1: mock wlroots font pty
	$(TEST_SBCL) --load tests/test-ergonomics-phase1.lisp

.PHONY: test-atlas
test-all: test-atlas
test-atlas: mock wlroots font pty term side2
	$(TEST_SBCL) --load tests/test-atlas.lisp
	$(TEST_SBCL) --load tests/test-atlas-index.lisp
	$(TEST_SBCL) --load tests/test-atlas-live.lisp
	$(TEST_SBCL) --load tests/test-atlas-actions.lisp

.PHONY: test-object-shelf
test-all: test-object-shelf
test-object-shelf: mock wlroots font pty term side2
	$(TEST_SBCL) --load tests/test-object-shelf.lisp

test-ergonomics-phase2: mock wlroots font pty
	$(TEST_SBCL) --load tests/test-ergonomics-phase2.lisp

test-ergonomics-phase3: mock wlroots font pty
	$(TEST_SBCL) --load tests/test-ergonomics-phase3.lisp

test-ergonomics-phase4: mock wlroots font pty
	$(TEST_SBCL) --load tests/test-ergonomics-phase4.lisp

test-wave-g1a: mock wlroots font
	$(TEST_SBCL) --load tests/test-wave-g1a.lisp

test-wave-g1b: mock font
	$(TEST_SBCL) --load tests/test-wave-g1b.lisp

test-wave-g2: wlroots font pty
	$(TEST_SBCL) --load tests/test-wave-g2.lisp

test-wave-g3: mock font
	$(TEST_SBCL) --load tests/test-wave-g3.lisp

test-wave-g4a: mock font
	$(TEST_SBCL) --load tests/test-wave-g4a.lisp

test-wave-g4b: wlroots font
	$(TEST_SBCL) --load tests/test-wave-g4b.lisp

test-wave-j1: mock font
	$(TEST_SBCL) --load tests/test-wave-j1.lisp

test-wave-j2: mock font
	$(TEST_SBCL) --load tests/test-wave-j2.lisp

test-wave-j3: wlroots font pty
	$(TEST_SBCL) --load tests/test-wave-j3.lisp

test-wave-j4: wlroots font pty
	$(TEST_SBCL) --load tests/test-wave-j4.lisp

test-wave-k1: mock wlroots font pty
	$(TEST_SBCL) --load tests/test-wave-k1.lisp

test-wave-k2: mock wlroots font pty
	$(TEST_SBCL) --load tests/test-wave-k2.lisp

test-wave-k3: mock font
	$(TEST_SBCL) --load tests/test-wave-k3.lisp

test-wave-k4: wlroots font pty
	$(TEST_SBCL) --load tests/test-wave-k4.lisp

test-gbc-shim: gbc gbc-test-rom
	$(TEST_SBCL) --load tests/test-gbc-shim.lisp

test-gbc-symbols:
	$(TEST_SBCL) --load tests/test-gbc-symbols.lisp

test-gbc-ui: mock font
	$(TEST_SBCL) --load tests/test-gbc-ui.lisp
	$(TEST_PREP) && GENERIX_GBC_CAPTURE=1 $(TEST_ENV) sbcl --noinform --non-interactive --load tests/test-gbc-ui.lisp

test-gbc-agent:
	$(TEST_SBCL) --load tests/test-gbc-agent.lisp

test-gbc-gamepad-rewind: gamepad gbc
	$(TEST_SBCL) --load tests/test-gbc-gamepad-rewind.lisp

test-gbc-cdl: gbc
	$(TEST_SBCL) --load tests/test-gbc-cdl.lisp

test-gbc-stage2-cdl: mock font gbc
	$(TEST_SBCL) --load tests/test-gbc-stage2-cdl.lisp

test-gbc-power-debug: mock font gbc
	$(TEST_SBCL) --load tests/test-gbc-power-debug.lisp

test-gbc-mcp-stdio: gbc gamepad
	$(TEST_SBCL) --load tests/test-gbc-mcp-stdio.lisp

test-gbc-mcp-hardening: mock font gbc gamepad
	$(TEST_SBCL) --load tests/test-gbc-mcp-hardening.lisp

test-gbc-studio: test-gbc-shim test-gbc-symbols test-gbc-ui test-gbc-agent test-gbc-gamepad-rewind test-gbc-cdl test-gbc-stage2-cdl test-gbc-power-debug test-gbc-mcp-stdio test-gbc-mcp-hardening

test-chroma-asm:
	$(TEST_SBCL) --load tests/test-chroma-asm.lisp

test-chroma-linker:
	$(TEST_SBCL) --load tests/test-chroma-linker.lisp

test-chroma-assets:
	$(TEST_SBCL) --load tests/test-chroma-assets.lisp

test-chroma-audio: gbc
	$(TEST_SBCL) --load tests/test-chroma-audio.lisp

test-chroma-studio: gbc
	$(TEST_SBCL) --load tests/test-chroma-studio.lisp

test-chroma-exprs: gbc
	$(TEST_SBCL) --load tests/test-chroma-exprs.lisp

test-chroma-entities: gbc
	$(TEST_SBCL) --load tests/test-chroma-entities.lisp

test-chroma-game: gbc
	$(TEST_SBCL) --load tests/test-chroma-game.lisp

test-chroma-semantic: gbc
	$(TEST_SBCL) --load tests/test-chroma-semantic.lisp

test-chroma-layer3: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-layer3.lisp

test-chroma-wave4-audio-games: gbc
	$(TEST_SBCL) --load tests/test-chroma-wave4-audio-games.lisp

test-chroma-wave4-hotpatch: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-wave4-hotpatch.lisp

test-chroma-w5-spr-map: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w5-spr-map.lisp

test-chroma-w5-sfx-uge: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w5-sfx-uge.lisp

test-chroma-w5-cart-workflow: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w5-cart-workflow.lisp

test-chroma-w5-data-inspector: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w5-data-inspector.lisp

test-chroma-w6-code-editor: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w6-code-editor.lisp

test-chroma-w6-hack-lifter: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w6-hack-lifter.lisp

test-chroma-w6-rom-patcher: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w6-rom-patcher.lisp

test-chroma-w6-lockstep-diff: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w6-lockstep-diff.lisp

test-chroma-w7-provenance: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w7-provenance.lisp

test-chroma-w7-live-roundtrip: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w7-live-roundtrip.lisp

test-chroma-w7-promotions: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w7-promotions.lisp

test-chroma-w7-session-store: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w7-session-store.lisp

test-chroma-w8-cart-outline: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w8-cart-outline.lisp

test-chroma-w8-scaffolds: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w8-scaffolds.lisp

test-chroma-w8-freespace: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w8-freespace.lisp

test-chroma-w8-state-diff: mock font gbc
	$(TEST_SBCL) --load tests/test-chroma-w8-state-diff.lisp

test-chroma: test-chroma-asm test-chroma-linker test-chroma-assets test-chroma-audio test-chroma-studio test-chroma-exprs test-chroma-entities test-chroma-game test-chroma-semantic test-chroma-layer3 test-chroma-wave4-audio-games test-chroma-wave4-hotpatch test-chroma-w5-spr-map test-chroma-w5-sfx-uge test-chroma-w5-cart-workflow test-chroma-w5-data-inspector test-chroma-w6-code-editor test-chroma-w6-hack-lifter test-chroma-w6-rom-patcher test-chroma-w6-lockstep-diff test-chroma-w7-provenance test-chroma-w7-live-roundtrip test-chroma-w7-promotions test-chroma-w7-session-store test-chroma-w8-cart-outline test-chroma-w8-scaffolds test-chroma-w8-freespace test-chroma-w8-state-diff

PERF_TESTS := \
	tests/test-perf-lifecycle.lisp \
	tests/test-perf-ui-core.lisp \
	tests/test-perf-editor.lisp \
	tests/test-perf-shell-codecs.lisp \
	tests/test-perf-compositor.lisp \
	tests/test-perf-apps.lisp \
	tests/test-perf-c-hal.lisp \
	tests/test-perf-c-shims.lisp \
	tests/test-perf-virtualize.lisp \
	tests/test-perf-multimon-hidpi.lisp \
	tests/test-perf-asdf.lisp \
	tests/test-perf-overview.lisp \
	tests/test-perf-hidpi-canvas.lisp

.PHONY: test-perf test-perf-multimon-hidpi test-perf-hidpi-canvas
test-perf-multimon-hidpi: mock wlroots font
	$(TEST_SBCL) --load tests/test-perf-multimon-hidpi.lisp

test-perf-hidpi-canvas: mock wlroots font pty term
	$(TEST_SBCL) --load tests/test-perf-hidpi-canvas.lisp

test-perf: mock wlroots font pty term side2-grid
	@set -e; for t in $(PERF_TESTS); do \
		if [ -f "$$t" ]; then \
			echo "=== Running $$t ==="; \
			$(TEST_SBCL) --load "$$t" || exit 1; \
		else \
			echo "=== Skipping $$t (not present on this branch) ==="; \
		fi; \
	done

.PHONY: test-akiba
test-akiba: mock wlroots font
	$(TEST_SBCL) --load tests/test-akiba.lisp

test-all: test-garden test-mahjong test-solitaire test-akiba test-clipboard-selection test-epoch test-herbarium test-world test-world-workbench test-wave-k1 test-wave-k2 test-wave-k3 test-wave-k4 test-wave-j1 test-wave-j2 test-wave-j3 test-wave-j4 test-gbc-studio test-chroma test-plugins test-ergonomics-phase1 test-ergonomics-phase2 test-ergonomics-phase3 test-ergonomics-phase4 test-wave-g1a test-wave-g1b test-wave-g2 test-wave-g3 test-wave-g4a test-wave-g4b test-fb-backend test-activities-rules test-shadow-realm test-desktop-tools test-activity-monitor test-hardware-rack test-microbench-gui test-image-studio test-screenshot-overlay test-calendar test-screensaver test-weather test-handbook test-signal test-smallweb test-folio-hn test-irc test-llm-chat test-diffusion-studio test-service-manager test-passwords test-input-power test-lispcalc test-lispamp test-afterimage test-file-browser-v2 test-wave-a-wm test-wave-b-apps test-extensible-bar test-media-controls test-wave-c1 test-wave-f1 test-wave-f2 test-nyxt-bridge test-displays test-multimon test-display-policies test-agentic test-agent-bus test-agent-bus-ui test-merge-train test-switchyard-cli-stub test-workbench-core test-workbench test-ui-toolkit test-side2 test test-wlroots test-slice3 test-m1 test-m2 test-hardening test-floating test-editor test-shell-palette test-settings test-clipboard-editor test-motif-theme test-dogfood-a test-dogfood-b-protocols test-dogfood-b-desktop test-dogfood-c-qol test-dogfood-fixes test-input-fault-guard

run-nested: wlroots font pty side2
	sbcl --noinform --disable-debugger --load scripts/run-nested.lisp

run-standalone:
	./scripts/generix-session.sh

bazzite-run-nested:
	@if [ ! -f $(WLROOTS_SO) ] || [ ! -f $(FONT_SO) ] || [ ! -f $(PTY_SO) ]; then \
		./scripts/build-container.sh all; \
	fi
	sbcl --noinform --disable-debugger --load scripts/run-nested.lisp

bazzite-run-standalone:
	./scripts/generix-session.sh

clean:
	rm -rf $(BUILD_DIR)
