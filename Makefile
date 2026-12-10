CC      ?= gcc
CFLAGS  := -std=c11 -O2 -g -fPIC -Wall -Wextra -Werror -pthread
LDFLAGS := -shared -pthread

BUILD_DIR := build
MOCK_SO   := $(BUILD_DIR)/libhal_mock.so

.PHONY: all mock test clean

all: mock

$(BUILD_DIR):
	mkdir -p $(BUILD_DIR)

mock: $(MOCK_SO)

$(MOCK_SO): c/hal.h c/hal_mock.c | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@ c/hal_mock.c

test: mock
	sbcl --noinform --non-interactive --load tests/run-tests.lisp

clean:
	rm -rf $(BUILD_DIR)
