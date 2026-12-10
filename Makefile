CC      ?= gcc
CFLAGS  := -std=c11 -O2 -g -fPIC -Wall -Wextra -Werror -pthread
LDFLAGS := -shared -pthread

BUILD_DIR   := build
MOCK_SO     := $(BUILD_DIR)/libhal_mock.so
WLROOTS_SO  := $(BUILD_DIR)/libhal_wlroots.so
XDG_HDR     := $(BUILD_DIR)/xdg-shell-protocol.h

WAYLAND_PROTOCOLS := $(shell pkg-config --variable=pkgdatadir wayland-protocols 2>/dev/null)
WLR_CFLAGS        := $(shell pkg-config --cflags wlroots-0.20 wayland-server xkbcommon pixman-1 libdrm 2>/dev/null) -DWLR_USE_UNSTABLE -I$(BUILD_DIR)
WLR_LIBS          := $(shell pkg-config --libs wlroots-0.20 wayland-server xkbcommon pixman-1 2>/dev/null)

.PHONY: all mock wlroots test test-wlroots test-slice3 run-nested clean

all: mock wlroots

$(BUILD_DIR):
	mkdir -p $(BUILD_DIR)

mock: $(MOCK_SO)

$(MOCK_SO): c/hal.h c/hal_mock.c | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@ c/hal_mock.c

$(XDG_HDR): | $(BUILD_DIR)
	wayland-scanner server-header \
		$(WAYLAND_PROTOCOLS)/stable/xdg-shell/xdg-shell.xml $@

wlroots: $(WLROOTS_SO)

$(WLROOTS_SO): c/hal.h c/hal_wlroots.c $(XDG_HDR) | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(WLR_CFLAGS) $(LDFLAGS) -o $@ c/hal_wlroots.c $(WLR_LIBS)

test: mock
	sbcl --noinform --non-interactive --load tests/run-tests.lisp

test-wlroots: wlroots
	sbcl --noinform --non-interactive --load tests/test-wlroots.lisp

test-slice3: wlroots
	sbcl --noinform --non-interactive --load tests/test-slice3.lisp

run-nested: wlroots
	sbcl --noinform --load scripts/run-nested.lisp

clean:
	rm -rf $(BUILD_DIR)
