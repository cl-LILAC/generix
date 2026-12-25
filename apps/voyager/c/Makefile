CC      ?= cc
PKG     ?= pkg-config
CFLAGS  ?= -O2 -Wall -Wextra -Werror -std=c11

WPE_DAEMON_PKGS = wpe-webkit-2.0 wpe-platform-2.0 wpe-platform-headless-2.0 wpe-platform-wayland-2.0
WPE_PROBE_PKGS  = wpe-webkit-2.0 wpe-platform-2.0 wpe-platform-headless-2.0

DAEMON_CFLAGS := $(shell $(PKG) --cflags $(WPE_DAEMON_PKGS))
DAEMON_LIBS   := $(shell $(PKG) --libs $(WPE_DAEMON_PKGS))
PROBE_CFLAGS  := $(shell $(PKG) --cflags $(WPE_PROBE_PKGS))
PROBE_LIBS    := $(shell $(PKG) --libs $(WPE_PROBE_PKGS))

DAEMON_SRCS = main.c ctrl_proto.c engine_wpe.c surface_wayland.c surface_gxbr.c
DAEMON_OBJS = $(DAEMON_SRCS:.c=.o)

all: voyager-wpe voyager-wpe-probe

%.o: %.c voyager_wpe.h
	$(CC) $(CFLAGS) $(DAEMON_CFLAGS) -c $< -o $@

voyager-wpe: $(DAEMON_OBJS)
	$(CC) $(CFLAGS) $(DAEMON_OBJS) -o $@ $(DAEMON_LIBS)

voyager-wpe-probe: voyager_wpe_probe.c
	$(CC) $(CFLAGS) $(PROBE_CFLAGS) $< -o $@ $(PROBE_LIBS)

clean:
	rm -f voyager-wpe voyager-wpe-probe $(DAEMON_OBJS)

.PHONY: all clean
