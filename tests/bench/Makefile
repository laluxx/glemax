CC ?= cc
MONADC_ROOT ?= ../../../monadc
ROOT := ../..
BUILD_DIR := $(ROOT)/build/bench
FLAGS := -std=c11 -O2 -g -Wall -Wextra -Werror

.PHONY: build
build:
	mkdir -p $(BUILD_DIR)
	$(CC) $(FLAGS) -I$(ROOT)/src -I$(MONADC_ROOT)/src/embed/include \
		runtime.c $(ROOT)/src/completion.c $(ROOT)/src/monad_host.c \
		$(MONADC_ROOT)/build/obj/perf/compiler/src/dep.o \
		$(MONADC_ROOT)/build/lib/libmonad-compiler.a $(MONADC_ROOT)/build/lib/libmonad-embed.a \
		-pthread -rdynamic -lm -lgmp -lclang $$(llvm-config --ldflags --libs core orcjit native passes --system-libs) \
		-o $(BUILD_DIR)/monad
	@if pkg-config --exists guile-3.0; then \
		$(CC) $(FLAGS) -DBENCH_GUILE $$(pkg-config --cflags guile-3.0) \
		runtime.c $$(pkg-config --libs guile-3.0) -o $(BUILD_DIR)/guile; \
	else echo 'Guile development files missing (matrix will report a missing baseline)'; fi
	@python3 -c 'import json, pathlib, subprocess; available = subprocess.run(["pkg-config", "--exists", "guile-3.0"]).returncode == 0; pathlib.Path("$(BUILD_DIR)/build.json").write_text(json.dumps({"mode": "perf", "runtime_flags": "-O2 -g -fno-omit-frame-pointer -DNDEBUG", "worker_flags": "-O2 -g", "guile_available": available, "emacs": "byte-compiled benchmark functions"}) + "\n")'
