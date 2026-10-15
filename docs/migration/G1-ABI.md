# G1 native ABI and resource-boundary audit

Status: **blocked** for editor-owned typed handles. This audit records the
current ABI and the exact upstream gate; it does not claim that a buffer,
marker, or window can cross the native Monad boundary.

## Evidence from the current implementation

| Boundary | Observed contract | Consequence for M |
|---|---|---|
| Closed native signature | `monad_abi_type_t` is `void`, fixed-width integer, or float. `native_signature_from_scheme` rejects non-scalar parameters/results; `native_verify_emitted_abi` checks the emitted C convention and LLVM scalar widths. | `Buffer`, pointers, aggregates, unions, nullable values, and callback signatures are not available as closed native exports. |
| Source export metadata | `monad_source_native_export_t` borrows its name and parameter array from the source result; it carries the scalar signature and QTT certificate fingerprint. | Consumers must retain the source result while reading the metadata. The fingerprint is evidence identity, not a structural resource proof for a C-created handle. |
| Native call lifetime | `monad_find_i64_function` validates/resolves once and retains the import until `monad_close`; explicit native handles pin the import and make `monad_close` return `MONAD_ERROR_BUSY` until released. | A retained typed `Int -> Int` pointer is a direct C ABI call. Its resolved hot call has no `RuntimeValue` conversion or embedding dispatch. The pointer must not be used past its handle/runtime lifetime. |
| Dynamic call boundary | Dynamic procedures receive `monad_value_t *` arguments and return `monad_status_t` plus a `monad_value_t *`; errors are returned through `monad_error_t`. Interactive rest arguments are represented as a list at this boundary. | This is a boxed/editor-facing bridge, not a typed native callback ABI. C exceptions do not unwind through the Monad call trampoline. |
| Host reference | `monad_value_intern_host_ref` interns `(object space, nominal type name, raw pointer, nonzero generation)`. `monad_value_host_ref` checks the nominal name and returns the pointer/generation unchanged. | The generation is data, not a liveness check. A host reference is not a stable editor ID, stale-handle detector, or proof of ownership. |
| M editor objects | `src/monad_editor.h` currently exposes only quit/exit state; it defines no buffer, marker, or window handle. | There is no editor handle contract or typed object available for a first native edit command. |
| QTT/native publication | Native image construction requires a verified resource summary, destructor plan, and nonzero certificate fingerprint; published source results expose the fingerprint. | This validates compiler-produced scalar exports in the supported fragment. It does not certify a raw editor pointer or asynchronous resource lifetime. |

## Existing executable evidence

- Glemax `tests/monad-host.c` verifies the published `Int -> Int` signature,
  exact `I64 -> I64` shape, a nonzero QTT certificate fingerprint, direct
  native calls, a dynamic-value call yielding the same result, and rejection
  of an `F64 -> I64` expected signature.
- MonadC `src/embed/tests/surface_generic_regression.c` verifies direct generic
  scalar-handle calls and that close is rejected while a handle is live.
- MonadC `src/embed/tests/module_descriptor_regression.c` checks invalid
  signatures and unload while imported functions are live.
- MonadC `src/embed/tests/runtime_contract_regression.c` checks wrong-thread
  access. `editor_dynamic_regression.c` checks canonical host-reference
  identity and nominal type behavior. `dynamic_value_release_regression.c`
  checks retained values keep object-space destruction busy.

These tests cover scalar publication and parts of runtime ownership. They do
not test stale editor identities: the current API has no editor identity
registry to invalidate or resolve.

## Blocking upstream prerequisite

Do not add a Glemax-only pointer ABI or treat `monad_value_host_ref` as an
ownership proof. The canonical prerequisite is MonadC
`src/embed/TODO.org`, task `work-native-abi-widening-gate`: define structural
pointer/aggregate ABI descriptors; attach ownership/lifetime and QTT evidence;
verify the emitted function type; and compare object-file and ORC execution.
The QTT status in `src/qtt/README.org` additionally states that
owned-heap/foreign representations remain `unknown` in the relevant semantic
IR and that usage evidence alone does not establish ownership.

Until that gate lands, keep editor buffers behind the current host API. The
future editor handle must use the identity/generation policy in M task
`m-identity`; it must reject stale generations through an authoritative
registry rather than dereferencing a retained raw pointer.

## Smoke command

```sh
make test-monad-host
make -C ../monadc/src/embed check
```

Both commands passed in the audited workspace. `test-monad-host` checks scalar
ABI metadata, direct calls across a range, dynamic-call result parity, and
signature rejection. MonadC's embed suite passed its runtime contract,
module-descriptor, object-space, dynamic-value, allocation-failure, and
generic-surface regressions. These checks are not zero-boxing counters for
every call class, and they do not prove buffer/window/marker lifetime safety.

The Glemax probe wraps `malloc`, `calloc`, and `realloc` only in this test
executable. Across 101 resolved compiled `Int -> Int` calls, it observed zero
allocations. The measured interval excludes symbol resolution and dynamic
`monad_value_call`; this is evidence for the closed scalar call class only.
The MonadC embed suite also passed under both `make -C src/embed sanitize`
(ASan/UBSan) and `make -C src/embed thread-sanitize` (TSan).
