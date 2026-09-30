MAKEFLAGS += -j$(shell nproc 2>/dev/null || sysctl -n hw.ncpu 2>/dev/null || echo 4)
FAST_LD := $(shell command -v mold >/dev/null 2>&1 && echo -fuse-ld=mold)

CC     = gcc
MONADC_ROOT ?= ../monadc
MONADC_INCLUDE = $(MONADC_ROOT)/src/embed/include
MONADC_LIB = $(MONADC_ROOT)/build/lib
MONADC_DEP_OBJECT ?= $(MONADC_ROOT)/build/obj/debug/compiler/src/dep.o
MONADC_LLVM_FLAGS = $(shell llvm-config --ldflags --libs core orcjit native passes --system-libs 2>/dev/null)
# monad_host.c is compiled into the editor, so every link needs the Monad
# runtime — the same recipe the test-monad-host target uses.
MONADC_LINK = $(MONADC_DEP_OBJECT) \
              $(MONADC_LIB)/libmonad-compiler.a $(MONADC_LIB)/libmonad-embed.a \
              -pthread -lgmp -lclang $(MONADC_LLVM_FLAGS)
CFLAGS = -Wall -Wextra -std=c23 -g -Ofast -D_DEFAULT_SOURCE \
         -I$(ENGINE_DIR) -I$(ENGINE_DIR)/editor -I$(ENGINE_DIR)/vendor \
         -MMD -MP \
         $(shell pkg-config --cflags freetype2 guile-3.0)
# Prefer the in-tree engine build over the system install (no sudo needed);
# the rpath makes the binary run against it directly.
ENGINE_DIR ?= ../obsidian
LDFLAGS = -L$(abspath $(ENGINE_DIR)) -Wl,-rpath,$(abspath $(ENGINE_DIR)) \
          -lobsidian -lX11 -lm -lfontconfig -ltree-sitter \
          $(shell pkg-config --libs freetype2 guile-3.0) $(FAST_LD) \
          $(MONADC_LINK)

ASAN_FLAGS = -fsanitize=address,undefined -fno-omit-frame-pointer

TARGET     = glemax
ASAN_TARGET = $(TARGET)_asan
SRCS       = $(wildcard *.c)
OBJS       = $(SRCS:.c=.o)
ASAN_OBJS  = $(SRCS:.c=.asan.o)
DEPS       = $(SRCS:.c=.d) $(SRCS:.c=.asan.d)

all: $(TARGET)
asan: $(ASAN_TARGET)

# Differential test suite: runs each case under both glemax and GNU Emacs
# and diffs the results.  Requires emacs on PATH; override with EMACS_BIN.
test: $(TARGET)
	@tests/contracts.sh
	@tests/face-shader-api.sh
	@tests/describe-face.sh
	@tests/keymap-lifecycle.sh
	@tests/run.sh

test-gui: $(TARGET)
	@tests/gui-frames.sh

.PHONY: all asan clean test test-gui test-monad-host

test-monad-host:
	$(CC) -std=c23 -Wall -Wextra -Werror -g -rdynamic \
		-I$(MONADC_INCLUDE) -I. tests/monad-host.c monad_host.c \
		$(MONADC_DEP_OBJECT) \
		$(MONADC_LIB)/libmonad-compiler.a $(MONADC_LIB)/libmonad-embed.a \
		-pthread -lm -lgmp -lclang $(MONADC_LLVM_FLAGS) \
		-o tests/monad-host
	@tests/monad-host

$(TARGET): $(OBJS)
	$(CC) $(OBJS) -o $@ $(LDFLAGS)

$(ASAN_TARGET): $(ASAN_OBJS)
	$(CC) $(ASAN_FLAGS) $(ASAN_OBJS) -o $@ $(LDFLAGS)

%.o: %.c
	$(CC) $(CFLAGS) -c $< -o $@

%.asan.o: %.c
	$(CC) $(CFLAGS) $(ASAN_FLAGS) -c $< -o $@

clean:
	rm -f $(OBJS) $(ASAN_OBJS) $(DEPS) $(TARGET) $(ASAN_TARGET)

-include $(DEPS)
