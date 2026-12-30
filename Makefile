MAKEFLAGS += -j$(shell nproc 2>/dev/null || sysctl -n hw.ncpu 2>/dev/null || echo 4)
FAST_LD := $(shell command -v mold >/dev/null 2>&1 && echo -fuse-ld=mold)

CC     = gcc
MONADC_ROOT ?= ../monadc
MONADC_INCLUDE = $(MONADC_ROOT)/src/embed/include
MONADC_LIB = $(MONADC_ROOT)/build/lib
MONADC_ARTIFACTS = $(MONADC_DEP_OBJECT) $(MONADC_LIB)/libmonad-compiler.a \
                  $(MONADC_LIB)/libmonad-embed.a $(MONADC_LIB)/libmonad-live.a \
                  $(MONADC_LIB)/libmonad.a
# The live evaluator type-checks and lowers every library form, so the editor
# links the optimized SDK.  A debug SDK makes a cold start several times slower.
MONADC_MODE ?= perf
MONADC_DEP_OBJECT ?= $(MONADC_ROOT)/build/obj/$(MONADC_MODE)/compiler/src/dep.o
MONADC_PRIVATE_CFLAGS = -iquote $(MONADC_ROOT)/src -iquote $(MONADC_ROOT)/src/tooling
MONADC_LLVM_FLAGS = $(shell llvm-config --ldflags --libs core orcjit native passes --system-libs 2>/dev/null)
# $(SRC_DIR)/monad_host.c is compiled into the editor, so every link needs the Monad
# runtime — the same recipe the test-monad-host target uses.
MONADC_ARCHIVES = $(MONADC_DEP_OBJECT) \
                  $(MONADC_LIB)/libmonad-compiler.a $(MONADC_LIB)/libmonad-embed.a \
                  $(MONADC_LIB)/libmonad-live.a $(MONADC_LIB)/libmonad.a
MONADC_SYSTEM_LIBS = -pthread -lreadline -lgmp -lclang $(MONADC_LLVM_FLAGS)
SRC_DIR := src
BUILD_DIR := build
OBJ_DIR := $(BUILD_DIR)/obj

CFLAGS = -Wall -Wextra -std=c23 -g -Ofast -fno-finite-math-only -D_DEFAULT_SOURCE \
         -Isrc -Iinclude -I$(ENGINE_DIR) -I$(ENGINE_DIR)/editor -I$(ENGINE_DIR)/vendor \
         -I$(ENGINE_DIR)/src/app -I$(ENGINE_DIR)/src/assets -I$(ENGINE_DIR)/src/audio \
         -I$(ENGINE_DIR)/src/core -I$(ENGINE_DIR)/src/editor -I$(ENGINE_DIR)/src/graphics \
         -I$(ENGINE_DIR)/src/monad -I$(ENGINE_DIR)/src/physics -I$(ENGINE_DIR)/src/platform \
         -I$(ENGINE_DIR)/src/scene \
         -I$(MONADC_INCLUDE) -iquote $(MONADC_ROOT)/src \
         -MMD -MP \
         $(shell pkg-config --cflags freetype2)
# Prefer the in-tree engine build over the system install (no sudo needed);
# the rpath makes the binary run against it directly.
ENGINE_DIR ?= ../obsidian
ENGINE_LIB = $(ENGINE_DIR)/libobsidian.so
LDFLAGS = -L$(abspath $(ENGINE_DIR)) -Wl,-rpath,$(abspath $(ENGINE_DIR)) \
          $(MONADC_ARCHIVES) \
          -lobsidian -lglfw -lX11 -lm -lfontconfig -ltree-sitter \
          $(shell pkg-config --libs freetype2) -lz $(FAST_LD) -rdynamic -Wl,--build-id \
          $(MONADC_SYSTEM_LIBS)

ASAN_FLAGS = -fsanitize=address,undefined -fno-omit-frame-pointer

TARGET     = glemax
ASAN_TARGET = $(TARGET)_asan
GLEMAX_BIN ?= ./$(TARGET)
# Monad owns evaluation, the runtime, and the object space.  Glemax only
# provides the editor host adapter and native bindings.
SRCS       = $(filter-out $(SRC_DIR)/lispeval.c,$(wildcard $(SRC_DIR)/*.c))
NAMES      = $(notdir $(SRCS:.c=))
OBJS       = $(addprefix $(OBJ_DIR)/,$(addsuffix .o,$(NAMES)))
ASAN_OBJS  = $(addprefix $(OBJ_DIR)/asan/,$(addsuffix .o,$(NAMES)))
DEPS       = $(OBJS:.o=.d) $(ASAN_OBJS:.o=.d)

# The startup image holds the compiled Lisp libraries and init file, so a
# session starts without compiling them.  An outdated image is only slower.
IMAGE      = $(TARGET).img
IMAGE_LISP = $(wildcard lisp/*.mon lisp/*.el lisp/progmodes/*.el lisp/progmodes/*.mon init.mon)

all: $(TARGET) $(IMAGE)
image: $(IMAGE)
$(IMAGE): $(TARGET) $(IMAGE_LISP)
	./$(TARGET) --dump-image=$@
asan: $(ASAN_TARGET)

# Differential test suite: runs each case under both glemax and GNU Emacs
# and diffs the results.  Requires emacs on PATH; override with EMACS_BIN.
test: $(TARGET) $(IMAGE)
	@sh tests/monad-core-fallback.sh
	@$(MAKE) test-monad-jit-cache
	@$(MAKE) -C $(ENGINE_DIR) test-renderer2d-capacity
	@$(MAKE) test-render-scheduler test-render-plan test-wrap-index test-rope-edit test-trace-json test-profile-startup test-profiler-native test-render-runner test-embed-abi-header test-face-data-fastpath test-architecture-contracts
	@$(MAKE) test-modeline-drag
	@mkdir -p $(BUILD_DIR)/tests
	@$(CC) -std=c23 -Wall -Wextra -Werror -Isrc tests/mouse-wheel-scroll.c -lm -o $(BUILD_DIR)/tests/mouse-wheel-scroll
	@$(BUILD_DIR)/tests/mouse-wheel-scroll
	@$(MAKE) test-completion-core
	@$(MAKE) test-debugger-report
	@python3 -m unittest discover -s tests/bench -p test_runner.py
	@python3 -m unittest discover -s tests -p test_lisp_compat.py
	@python3 tools/lisp_compat.py
	@sh tests/monad-sdk-relink.sh
	@tests/mon-source-purity.sh
	@tests/build-purity.sh
	@tests/runtime-purity.sh
	@$(MAKE) test-monad-source
	@$(MAKE) test-vertico-render test-vertico-directory test-vertico-unobtrusive test-vertico-flat test-vertico-reverse test-vertico-grid test-vertico-indexed test-vertico-mouse
	@tests/monad-diagnostics.sh
	@tests/contracts.sh
	@$(MAKE) test-monad-image
	@$(MAKE) test-ert
	@$(MAKE) test-ert-native
	@sh tests/output-ports.sh
	@sh tests/startup-image.sh
	@sh tests/savehist-persistence.sh
	@sh tests/diredfl.sh
	@sh tests/vulkan-validation-policy.sh
	@sh tests/modeline-hotpath.sh
	@sh tests/gui-frame-pacing.sh
	@tests/face-shader-api.sh
	@tests/keymap-lifecycle.sh
	@tests/interactive-dispatch-regressions.sh
	@tests/files-isearch-dired.sh
	@sh tests/keychord-embedding-hotpath.sh
	@sh tests/keychord-repeat-hotpath.sh
	@sh tests/keychord-hotpath.sh
	@sh tests/frame-config-hotpath.sh
	@sh tests/mx-monad.sh
	@sh tests/minibuffer-map-monad.sh
	@sh tests/eval-monad.sh
	@sh tests/theme-source-inventory.sh
	@sh tests/all-lisp-modules-monad.sh
	@tests/text-scale.sh
	@tests/text-scale-scope.sh
	@tests/show-paren.sh
	@sh tests/treesit-explorer.sh
	@tests/run.sh

test-gui: $(TARGET)
	@tests/gui-frames.sh
	@sh tests/gui-treesit-delete.sh
	@sh tests/backtrace-selection.sh
	@sh tests/mouse-wheel-scroll.sh
	@sh tests/mode-line-mouse.sh
	@sh tests/image-startup.sh
	@sh tests/which-key-ui.sh
	@sh tests/mouse-drag-profile.sh
	@sh tests/marginalia-ui.sh
	@sh tests/marginalia-function-ui.sh
	@sh tests/vertico-interaction.sh
	@sh tests/terminal-interrupt.sh
	@sh tests/helpful-ui.sh

test-vertico-render: $(TARGET)
	@$(GLEMAX_BIN) --batch --eval '(primitive-load "tests/vertico-render.mon")'

test-vertico-directory: $(TARGET)
	@$(GLEMAX_BIN) --batch --eval '(primitive-load "tests/vertico-directory.mon")'

test-vertico-unobtrusive: $(TARGET)
	@$(GLEMAX_BIN) --batch --eval '(primitive-load "tests/vertico-unobtrusive.mon")'

test-vertico-flat: $(TARGET)
	@$(GLEMAX_BIN) --batch --eval '(primitive-load "tests/vertico-flat.mon")'

test-vertico-reverse: $(TARGET)
	@$(GLEMAX_BIN) --batch --eval '(primitive-load "tests/vertico-reverse.mon")'

test-vertico-grid: $(TARGET)
	@$(GLEMAX_BIN) --batch --eval '(primitive-load "tests/vertico-grid.mon")'

test-vertico-indexed: $(TARGET)
	@$(GLEMAX_BIN) --batch --eval '(primitive-load "tests/vertico-indexed.mon")'

test-vertico-mouse: $(TARGET)
	@$(GLEMAX_BIN) --batch --eval '(primitive-load "tests/vertico-mouse.mon")'

test-help-messages-binding: $(TARGET)
	@$(GLEMAX_BIN) --batch --load tests/help-messages-binding.mon

.PHONY: test-vertico-render test-vertico-directory test-vertico-unobtrusive test-vertico-flat test-vertico-reverse test-vertico-grid test-vertico-indexed test-vertico-mouse test-help-messages-binding

test-ert: $(TARGET)
	@tests/ert/run.sh

test-ert-native:
	@tests/ert/run-native.sh

.PHONY: all image asan clean test test-gui test-ert test-ert-native test-monad-host test-monad-editor test-monad-image test-monad-jit-cache test-render-scheduler test-render-plan test-wrap-index test-rope-edit test-trace-json test-render-runner test-embed-abi-header test-architecture-contracts bench-render test-profiler-api

test-face-data-fastpath:
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -std=c23 -Wall -Wextra -Werror -I$(ENGINE_DIR)/src/graphics \
		-I$(ENGINE_DIR)/src/core -I$(ENGINE_DIR)/vendor \
		tests/face-data-fastpath.c -o $(BUILD_DIR)/tests/face-data-fastpath
	@$(BUILD_DIR)/tests/face-data-fastpath

.PHONY: test-face-data-fastpath

test-render-runner:
	@python3 tests/render/test_runner.py

.PHONY: test-render-runner


test-render-scheduler:
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -D_DEFAULT_SOURCE -std=c23 -Wall -Wextra -Werror -Isrc \
		src/render_scheduler.c tests/render-scheduler.c -lm -o $(BUILD_DIR)/tests/render-scheduler
	@$(BUILD_DIR)/tests/render-scheduler

test-render-plan:
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -std=c23 -Wall -Wextra -Werror -Isrc \
		src/render_plan.c tests/render-plan.c -o $(BUILD_DIR)/tests/render-plan
	@$(BUILD_DIR)/tests/render-plan

test-wrap-index:
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -std=c23 -Wall -Wextra -Werror -Isrc \
		src/wrap_index.c tests/wrap-index.c -o $(BUILD_DIR)/tests/wrap-index
	@$(BUILD_DIR)/tests/wrap-index

test-rope-edit:
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -std=c23 -Wall -Wextra -Werror -Wno-unused-function -Isrc \
		tests/rope-edit.c -o $(BUILD_DIR)/tests/rope-edit
	@$(BUILD_DIR)/tests/rope-edit

test-modeline-drag:
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -std=c23 -Wall -Wextra -Werror -Isrc \
		tests/modeline-drag.c -lm -o $(BUILD_DIR)/tests/modeline-drag
	@$(BUILD_DIR)/tests/modeline-drag

test-trace-json:
	@tests/trace-json.sh

test-profile-startup: $(TARGET)
	@sh tests/profile-startup.sh

.PHONY: test-monad-core-fallback
test-monad-core-fallback: $(TARGET)
	@sh tests/monad-core-fallback.sh

test-monad-jit-cache:
	@MONAD_BIN="$(abspath $(MONADC_ROOT)/build/bin/monad)" sh tests/monad-jit-cache.sh

test-profiler-native: $(TARGET)
	@GLEMAX_COMPILE=1 $(GLEMAX_BIN) --batch --load tests/profiler-native.mon

test-profiler-api: $(TARGET)
	@trap 'rm -f /tmp/glemax-profiler-api.profile /tmp/glemax-profiler-exit.profile /tmp/glemax-startup-profile-report.trace' EXIT; \
		$(GLEMAX_BIN) --batch --load tests/profiler-api.mon && \
		$(GLEMAX_BIN) --batch --no-init-file \
			--eval '(begin (setq profiler-save-file "/tmp/glemax-profiler-exit.profile") (profiler-start (quote mem)) (list 1 2 3) (kill-emacs))' >/dev/null && \
		grep -F 'profiler-profile' /tmp/glemax-profiler-exit.profile >/dev/null

test-embed-abi-header:
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -std=c23 -Wall -Wextra -Werror -Iinclude \
		tests/embed-abi-header.c -o $(BUILD_DIR)/tests/embed-abi-header
	@$(BUILD_DIR)/tests/embed-abi-header

test-architecture-contracts:
	@tests/source-layout.sh
	@tests/window-lifetime.sh
	@tests/render-hotpath-contract.sh

	@tests/monadc-private-boundary.sh

bench-render: $(TARGET)
	python3 tests/render/run.py --binary ./$(TARGET)

.PHONY: test-completion-core test-completion-sanitize test-monad-source test-modeline-drag
test-monad-source: $(TARGET)
	@"$(GLEMAX_BIN)" --batch --load tests/monad-runtime-surface.mon
	@"$(GLEMAX_BIN)" --batch --load tests/lisp-macro-compat.mon | grep -F 'ok: Emacs Lisp defun, defvar, and progn macros'
	@"$(GLEMAX_BIN)" --batch --load tests/lisp-paren-syntax.mon
	@sh tests/emacs.sh
	@"$(GLEMAX_BIN)" --batch --load tests/tutorial-buttons.el
	@"$(GLEMAX_BIN)" --batch --load tests/mapatoms.el
	@"$(GLEMAX_BIN)" --batch --load tests/helpful.el
	@"$(GLEMAX_BIN)" --batch --load tests/rx.el
	@"$(GLEMAX_BIN)" --batch --load tests/fields.el
	@"$(GLEMAX_BIN)" --batch --load tests/emacs-lisp-more.el
	@"$(GLEMAX_BIN)" --batch --load tests/eval-defvar.mon | grep -F "ok: defvar"
	@"$(GLEMAX_BIN)" --batch --load tests/isearch-invisible.el
	@"$(GLEMAX_BIN)" --batch --load tests/undo-list-published.el
	@GLEMAX_COMPILE=1 "$(GLEMAX_BIN)" --batch --load tests/compiled-division.el 2>/dev/null | grep -F "ok: compiled division"
	@"$(GLEMAX_BIN)" --batch --load tests/overlays.mon
	@"$(GLEMAX_BIN)" --batch --load tests/kill-buffer-previous.mon
	@sh tests/show-paren-dired-timer.sh
	@"$(GLEMAX_BIN)" --batch --load tests/scratch-scheme-mode.mon
	@"$(GLEMAX_BIN)" --batch --load tests/dired-jump.mon
	@"$(GLEMAX_BIN)" --batch --load tests/file-completion.mon
	@"$(GLEMAX_BIN)" --batch --eval '(primitive-load "tests/find-library.mon")'
	@"$(GLEMAX_BIN)" --batch --eval '(primitive-load "tests/marginalia-annotation.mon")'
	@"$(GLEMAX_BIN)" --batch --eval '(primitive-load "tests/find-library-interactive.mon")' < tests/find-library-interactive.input
	@"$(GLEMAX_BIN)" --batch --load tests/live-markers.mon
	@"$(GLEMAX_BIN)" --batch --load tests/marker-finalizer.mon | grep -F 'ok: marker finalizers reap safely without disturbing live markers'
	@"$(GLEMAX_BIN)" --batch --load tests/c-mode-incremental-highlighting.mon
	@"$(GLEMAX_BIN)" --batch --load tests/treesit-held-key-repeat.mon
	@"$(GLEMAX_BIN)" --batch --load tests/scroll-context-lines.mon
	@"$(GLEMAX_BIN)" --batch --load tests/hl-todo-treesit.mon
	@"$(GLEMAX_BIN)" --batch --load tests/face-remap.mon | grep -F 'ok: buffer-local symbol face remapping'
	@"$(GLEMAX_BIN)" --batch --load tests/modeline-format-visible.mon
	@"$(GLEMAX_BIN)" --batch --eval '(primitive-load "init.mon")' --load tests/blink-cursor-mode.mon
	@"$(GLEMAX_BIN)" --batch --eval '(primitive-load "init.mon")' --load tests/migrated-keymap-parity.mon
	@"$(GLEMAX_BIN)" --batch --load tests/mark-whole-buffer.mon
	@"$(GLEMAX_BIN)" --batch --load tests/default-variable-parity.mon
	@"$(GLEMAX_BIN)" --batch --load tests/closure-rest-parity.mon
	@"$(GLEMAX_BIN)" --batch --load tests/generic-predicate-parity.mon
	@"$(GLEMAX_BIN)" --batch --load tests/logical-short-circuit.mon
	@"$(GLEMAX_BIN)" --batch --load tests/keychord-monad.mon
	@"$(GLEMAX_BIN)" --batch --load tests/window-command-monad.mon
	@"$(GLEMAX_BIN)" --batch --load tests/keychord-dispatch.mon
	@"$(GLEMAX_BIN)" --batch --load tests/keychord-binding-snapshot.mon
	@"$(GLEMAX_BIN)" --batch --load tests/minibuffer-dispatch.mon
	@"$(GLEMAX_BIN)" --batch --load tests/isearch-key-dispatch.mon
	@"$(GLEMAX_BIN)" --batch --eval '(primitive-load "tests/theme-monad.mon")'
	@"$(GLEMAX_BIN)" --batch --eval '(primitive-load "tests/all-themes-monad.mon")'
	@sh tests/theme-load-path.sh
	@"$(GLEMAX_BIN)" --batch --load tests/frame-keybindings-monad.mon
	@"$(GLEMAX_BIN)" --batch --load tests/timer-identity.mon | grep -F 'ok: retained timers keep unique identity'
	@"$(GLEMAX_BIN)" --batch --load tests/timer-repeat-deadline.mon | grep -F 'ok: repeating timer advances deadlines'
	@"$(GLEMAX_BIN)" --batch --load tests/down-list.mon | grep -F 'ok: down-list moves into nested and enclosing lists'
	@"$(GLEMAX_BIN)" --batch --load tests/message-properties.mon | grep -F 'ok: message text properties'
	@"$(GLEMAX_BIN)" --batch --load tests/text-properties-kill.mon | grep -F 'ok: text properties survive kill/yank'
	@"$(GLEMAX_BIN)" --batch --load tests/messages-motion.mon | grep -F 'ok: *Messages* cursor motion survives appended messages'
	@"$(GLEMAX_BIN)" --batch --load tests/which-key.mon | grep -F 'ok: which-key popup renders bindings'
	@"$(GLEMAX_BIN)" --batch --load tests/which-key-timer.mon | grep -F 'ok: which-key timer renders once without callback recursion'
	@"$(GLEMAX_BIN)" --batch --load tests/which-key-mode-interactive.mon | grep -F 'ok: which-key-mode toggles interactively without arity errors'
	@"$(GLEMAX_BIN)" --batch --load tests/command-apropos.mon | grep -F 'ok: command apropos lists only actionable command results'
	@"$(GLEMAX_BIN)" --batch --load tests/text-scale-dispatch.mon | grep -F 'ok: text-scale commands receive interactive arguments'
	@"$(GLEMAX_BIN)" --batch --load tests/interactive-spec.mon | grep -F 'ok: interactive declarations'
	@"$(GLEMAX_BIN)" --batch --load tests/anonymous-commands.mon | grep -F 'ok: anonymous commands and newline'
	@"$(GLEMAX_BIN)" --batch --load tests/prefix-argument.mon | grep -F 'ok: prefix arguments'
	@"$(GLEMAX_BIN)" --batch --load tests/global-set-key.mon | grep -F 'ok: global-set-key'
	@"$(GLEMAX_BIN)" --batch --load tests/temp-buffers.mon | grep -F 'ok: temporary buffers'
	@"$(GLEMAX_BIN)" --batch --load tests/wrap-cache-edits.mon | grep -F 'ok: wrapped lines after edits'
	@"$(GLEMAX_BIN)" --batch --load tests/treesit-delimiter-edits.mon | grep -F 'ok: delimiter faces after edits'
	@"$(GLEMAX_BIN)" --batch --load tests/describe-mode.mon | grep -F 'ok: describe-mode displays buffer-specific major/minor docs'
	@"$(GLEMAX_BIN)" --batch --load tests/describe-keymap.mon | grep -F 'ok: describe-keymap reports map bindings and documentation'
	@"$(GLEMAX_BIN)" --batch --load tests/help-report-mode.mon | grep -F 'ok: Help reports share Help mode and heading navigation'
	@"$(GLEMAX_BIN)" --batch --eval '(primitive-load "tests/load-theme-interactive.mon")' < tests/load-theme-interactive.input | grep -F 'ok: load-theme prompts and loads without an explicit argument'
	@"$(GLEMAX_BIN)" --batch --load tests/transpose-lines.mon | grep -F 'ok: native line transposition covers adjacent lines and active regions'
	@"$(GLEMAX_BIN)" --batch --load tests/c-mode-treesit.mon | grep -F 'ok: shipped multiline C highlight query'
	@"$(GLEMAX_BIN)" --batch --load tests/file-completion.mon | grep -F 'ok: filename completion resolves relative and directory-prefixed paths'
	@"$(GLEMAX_BIN)" --batch --load tests/savehist-nullable.mon | grep -F 'ok: savehist interval preserves disabled False and numeric zero'
	@"$(GLEMAX_BIN)" --batch --load tests/show-paren-delay.mon | grep -F 'ok: show-paren delay runs on the native editor tick'
	@"$(GLEMAX_BIN)" --batch --load tests/rainbow-mode.mon | grep -F 'ok: rainbow mode colorization, cleanup, and interactive contract'
	@"$(GLEMAX_BIN)" --batch --load tests/double-click-paren.mon | grep -F 'ok: matching delimiter selection activates regions for (), [], and {}'
	@"$(GLEMAX_BIN)" --batch --load tests/mark-command.mon | grep -F 'ok: C-u C-SPC pops the local mark'
	@"$(GLEMAX_BIN)" --batch --load tests/describe-variable-value.mon < tests/describe-variable-value.input | grep -F 'ok: describe-variable reports Monad value and documentation'
	@"$(GLEMAX_BIN)" --batch --eval '(primitive-load "tests/describe-variable-cache.mon")' < tests/describe-variable-cache.input | grep -F 'ok: describe-variable cache stays warm across repeated reports'
	@"$(GLEMAX_BIN)" --batch --load tests/describe-variable-doc.mon < tests/describe-variable-doc.input | grep -F 'ok: describe-variable preserves customized documentation sections'
	@"$(GLEMAX_BIN)" --batch --load tests/describe-function.mon < tests/describe-function.input | grep -F 'ok: describe-function Help sections'
	@"$(GLEMAX_BIN)" --batch --load tests/helpful.mon < tests/helpful.input | grep -F 'ok: Helpful commands, default bindings, and heading navigation'
	@"$(GLEMAX_BIN)" --batch --load tests/describe-function-cache-warm.mon --load tests/describe-function-cache-invalidate.mon < tests/describe-function-cache.input | grep -F 'ok: describe-function cache hits and invalidation'
	@"$(GLEMAX_BIN)" --batch --load tests/describe-key.mon | grep -F 'ok: describe-key-briefly message report'
	@"$(GLEMAX_BIN)" --batch --load tests/interactive-command-surface.mon | grep -F 'ok: interactive command surface, completion inventory, and M-\'
	@"$(GLEMAX_BIN)" --batch --load tests/buttons.mon | grep -F 'ok: text button action and Unicode character positions'
	@"$(GLEMAX_BIN)" --batch --load tests/backtrace-source.mon | grep -F 'ok: debugger captures and visits compiler definition source'
	@"$(GLEMAX_BIN)" --batch --load tests/backtrace-properties.mon | grep -F 'ok: debugger properties survive repeated owned ABI reads'
	@"$(GLEMAX_BIN)" --batch --load tests/diagnostic-contract.mon | grep -F 'ok: compiler syntax contract retains output and visits source'
	@"$(GLEMAX_BIN)" --batch --load tests/special-mode-quit.mon | grep -F 'ok: special-mode q kills buffers and closes split windows'
	@"$(GLEMAX_BIN)" --batch --load tests/interactive-error.mon | grep -F 'ok: interactive command errors are reported without aborting the editor'
	@"$(GLEMAX_BIN)" --batch --load tests/describe-face.mon < tests/describe-face.input | grep -F 'ok: describe-face report and sample properties'
	@"$(GLEMAX_BIN)" --batch --load tests/face-shader-init.mon | grep -F 'ok: startup face shader assignments'
	@"$(GLEMAX_BIN)" --batch --load tests/mx-completion.mon
	@sh tests/mx-monad.sh

.PHONY: test-completion-core test-completion-sanitize
.PHONY: test-debugger-report
test-debugger-report:
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -std=c23 -Wall -Wextra -Werror -Isrc \
		$(SRC_DIR)/debugger_report.c tests/debugger-report.c -o $(BUILD_DIR)/tests/debugger-report
	@$(BUILD_DIR)/tests/debugger-report

test-completion-core:
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -std=c11 -O2 -g -Wall -Wextra -Werror -Isrc -I$(MONADC_INCLUDE) \
		tests/completion-core.c $(SRC_DIR)/completion.c $(MONADC_LIB)/libmonad-embed.a \
		-pthread -o $(BUILD_DIR)/tests/completion-core
	@$(BUILD_DIR)/tests/completion-core

test-completion-sanitize:
	@mkdir -p $(BUILD_DIR)/tests
	cd $(MONADC_ROOT) && ./make test-embed-runtime --sanitize
	$(CC) -std=c11 -O1 -g -Wall -Wextra -Werror -Isrc -I$(MONADC_INCLUDE) \
		-fsanitize=address,undefined -fno-omit-frame-pointer \
		tests/completion-core.c $(SRC_DIR)/completion.c $(MONADC_ROOT)/src/embed/build/sanitize/embed.o \
		-pthread -o $(BUILD_DIR)/tests/completion-core-asan
	@$(BUILD_DIR)/tests/completion-core-asan

.PHONY: bench bench-build bench-functions
BENCH_ARGS ?=
BENCH_REQUIRE_FASTER_THAN ?= guile
BENCH_REPEAT ?= 7
BENCH_WARMUP ?= 2
EMBED_BENCH_ITERATIONS ?= 1000000
EMBED_BENCH_CASES ?=
bench: bench-build
	python3 -m unittest discover -s tests/bench -p 'test_*.py'
	python3 tests/bench/run.py $(if $(BENCH_REQUIRE_FASTER_THAN),--require-faster-than $(BENCH_REQUIRE_FASTER_THAN)) --repeat $(BENCH_REPEAT) --warmup $(BENCH_WARMUP) $(BENCH_ARGS)
	python3 -m unittest discover -s $(MONADC_ROOT)/src/embed/bench/compare -p 'test_*.py'
	cd $(MONADC_ROOT) && ./make bench embedding $(EMBED_BENCH_CASES) --iterations $(EMBED_BENCH_ITERATIONS) --repeat $(BENCH_REPEAT) --warmup $(BENCH_WARMUP) $(if $(BENCH_REQUIRE_FASTER_THAN),--require-faster-than Guile)

# Inventory every readable .mon file and execute only functions with an
# explicit, deterministic fixture.  Unknown/effectful functions remain in
# the report as skipped instead of being called with guessed arguments.
BENCH_FUNCTION_ARGS ?=
bench-functions: $(TARGET)
	python3 tests/bench/functions.py $(BENCH_FUNCTION_ARGS)

# Build through MonadC's frontend so the runtime archive is optimized and
# thread/resource policy remains owned by its normal build system.
bench-build:
	cd $(MONADC_ROOT) && ./make perf
	$(MAKE) -C tests/bench build MONADC_ROOT=$(abspath $(MONADC_ROOT)) CC=$(CC)

test-monad-host:
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -std=c23 -Wall -Wextra -Werror -g -rdynamic \
		-I$(MONADC_INCLUDE) -Isrc tests/monad-host.c $(SRC_DIR)/monad_host.c \
		$(MONADC_DEP_OBJECT) \
		$(MONADC_LIB)/libmonad-compiler.a $(MONADC_LIB)/libmonad-embed.a \
		-pthread -lm -lgmp -lclang $(MONADC_LLVM_FLAGS) \
		-Wl,--wrap=malloc -Wl,--wrap=calloc -Wl,--wrap=realloc \
		-o $(BUILD_DIR)/tests/monad-host
	@$(BUILD_DIR)/tests/monad-host

test-monad-editor: $(BUILD_DIR)/compiler_names.h
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -std=c23 -Wall -Wextra -Werror -Wno-unused-function -g -rdynamic \
		-I$(MONADC_INCLUDE) -iquote $(MONADC_ROOT)/src \
		-iquote $(MONADC_ROOT)/src/tooling -Isrc \
		-I$(ENGINE_DIR) -I$(ENGINE_DIR)/editor -I$(BUILD_DIR) -I$(ENGINE_DIR)/vendor \
		-I$(ENGINE_DIR)/src/app -I$(ENGINE_DIR)/src/assets \
		-I$(ENGINE_DIR)/src/audio -I$(ENGINE_DIR)/src/core \
		-I$(ENGINE_DIR)/src/editor -I$(ENGINE_DIR)/src/graphics \
		-I$(ENGINE_DIR)/src/monad -I$(ENGINE_DIR)/src/physics \
		-I$(ENGINE_DIR)/src/platform -I$(ENGINE_DIR)/src/scene \
		$(shell pkg-config --cflags freetype2) \
		tests/monad-editor.c tests/monad-editor-stubs.c $(SRC_DIR)/monad_editor.c \
		$(SRC_DIR)/lispcore.c $(SRC_DIR)/lisp_compat.c $(SRC_DIR)/monad_eval.c $(SRC_DIR)/monad_host.c $(SRC_DIR)/monad_image.c $(SRC_DIR)/interpret.c $(SRC_DIR)/mode_syntax.c \
		$(MONADC_DEP_OBJECT) \
		$(MONADC_LIB)/libmonad-compiler.a $(MONADC_LIB)/libmonad-embed.a \
		$(MONADC_LIB)/libmonad-live.a $(MONADC_LIB)/libmonad.a \
		-pthread -lm -lreadline -lgmp -lclang $(MONADC_LLVM_FLAGS) \
		-o $(BUILD_DIR)/tests/monad-editor
	@$(BUILD_DIR)/tests/monad-editor

test-monad-image: $(BUILD_DIR)/compiler_names.h
	@mkdir -p $(BUILD_DIR)/tests
	$(CC) -D_DEFAULT_SOURCE -std=c23 -Wall -Wextra -Werror -g -rdynamic \
		-I$(MONADC_INCLUDE) -I$(ENGINE_DIR) -I$(ENGINE_DIR)/editor \
		-I$(BUILD_DIR) -I$(ENGINE_DIR)/vendor -I$(ENGINE_DIR)/src/app \
		-I$(ENGINE_DIR)/src/assets -I$(ENGINE_DIR)/src/audio \
		-I$(ENGINE_DIR)/src/core -I$(ENGINE_DIR)/src/editor \
		-I$(ENGINE_DIR)/src/graphics -I$(ENGINE_DIR)/src/monad \
		-I$(ENGINE_DIR)/src/physics -I$(ENGINE_DIR)/src/platform \
		-I$(ENGINE_DIR)/src/scene \
		$(shell pkg-config --cflags freetype2) \
		-iquote $(MONADC_ROOT)/src -iquote $(MONADC_ROOT)/src/tooling -Isrc \
		tests/monad-image.c tests/monad-editor-stubs.c \
		$(SRC_DIR)/lispcore.c $(SRC_DIR)/lisp_compat.c $(SRC_DIR)/monad_eval.c $(SRC_DIR)/monad_host.c $(SRC_DIR)/monad_image.c $(SRC_DIR)/interpret.c $(SRC_DIR)/mode_syntax.c \
		$(MONADC_DEP_OBJECT) \
		$(MONADC_LIB)/libmonad-compiler.a $(MONADC_LIB)/libmonad-embed.a \
		$(MONADC_LIB)/libmonad-live.a $(MONADC_LIB)/libmonad.a \
		-L$(MONADC_LIB) -Wl,-rpath,$(abspath $(MONADC_LIB)) \
		-lm -lreadline -lpthread -lgmp -lclang \
		$(MONADC_LLVM_FLAGS) \
		-o $(BUILD_DIR)/tests/monad-image
	@$(BUILD_DIR)/tests/monad-image

$(TARGET): $(OBJS) $(ENGINE_LIB) $(MONADC_ARTIFACTS)
	$(CC) $(OBJS) -o $@ $(LDFLAGS)

$(MONADC_ARTIFACTS):
	cd $(MONADC_ROOT) && ./make $(MONADC_MODE)

$(ENGINE_LIB):
	$(MAKE) -C $(ENGINE_DIR) libobsidian.so

$(ASAN_TARGET): $(ASAN_OBJS) $(MONADC_ARTIFACTS)
	$(CC) $(ASAN_FLAGS) $(ASAN_OBJS) -o $@ $(LDFLAGS)

# Only the Monad image bridge is allowed to compile against MonadC private
# compiler/runtime headers.  Every other editor translation unit sees only the
# public embed include directory.
$(OBJ_DIR)/monad_image.o: CFLAGS += $(MONADC_PRIVATE_CFLAGS)
$(OBJ_DIR)/asan/monad_image.o: CFLAGS += $(MONADC_PRIVATE_CFLAGS)

# Every name that the compiler might know by itself: whatever its sources quote,
# what the core library defines, and the macros in lisp/.  A name too many does no harm.
COMPILER_NAMES = $(BUILD_DIR)/compiler_names.h
$(COMPILER_NAMES): $(MONADC_ROOT)/src/codegen.c $(MONADC_ROOT)/src/reader.c \
                  lisp/subr.mon lisp/derived.mon
	@mkdir -p $(dir $@)
	@{ grep -ohE '"[^" \\%]+"' $(MONADC_ROOT)/src/*.c $(MONADC_ROOT)/src/tooling/repl.c \
	       $(MONADC_ROOT)/src/tooling/lisp_lowering.c | tr -d '"'; \
	   find $(MONADC_ROOT)/core -name '*.mon' -not -path '*/Compiler/*' -not -path '*/[Tt]est*' -exec grep -ohE \
	       '^ *\(?(define|def|define-syntax|data|class|type)? *\(?[^]["\\ ();]+' {} + | \
	       sed 's/.*[ (]//'; \
	   sed -n 's/^(define (\([^] []*\) .*-> Syntax).*/\1/p' lisp/*.mon; } | grep -v '["\\]' | LC_ALL=C sort -u | \
	   sed 's/.*/"&",/' > $@.new && mv $@.new $@
$(OBJ_DIR)/interpret.o $(OBJ_DIR)/asan/interpret.o: $(COMPILER_NAMES)
$(OBJ_DIR)/interpret.o $(OBJ_DIR)/asan/interpret.o: CFLAGS += -I$(BUILD_DIR)

$(OBJ_DIR)/%.o: $(SRC_DIR)/%.c
	@mkdir -p $(dir $@)
	$(CC) $(CFLAGS) -c $< -o $@

$(OBJ_DIR)/asan/%.o: $(SRC_DIR)/%.c
	@mkdir -p $(dir $@)
	$(CC) $(CFLAGS) $(ASAN_FLAGS) -c $< -o $@

clean:
	rm -rf $(BUILD_DIR) $(TARGET) $(ASAN_TARGET) $(IMAGE)
	find . -path ./.git -prune -o -type d \( -name __pycache__ -o -name .pytest_cache \) -prune -exec rm -rf {} +

-include $(DEPS)
