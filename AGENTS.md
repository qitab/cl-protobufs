# cl-protobufs Agent Guidelines

`cl-protobufs` is tested in GitHub Actions CI across **SBCL**, **CCL**, and
**ABCL** via `(asdf:test-system :cl-protobufs)`.

## Portability & Test Guidelines

- **Avoid overly large `deftest` functions (ABCL JVM bytecode limit)**: ABCL
  compiles each Lisp function into a JVM method with 16-bit signed branch
  offsets (`[-32768, 32767]`), and each `clunit` `assert-*` macro expands into
  ~1 KiB of bytecode. Prefer small `deftest` forms (~20 assertions or fewer) or
  helper `defun`s; if a large test is impractical to split, guard it with
  `#-abcl`.
- **No literal hash tables in FASLs**: ABCL's FASL compiler rejects literal
  `hash-table` constants in macro expansions. Build constant lookup hash tables
  inside `(load-time-value ... t)` from a quoted alist instead.
- **32-bit fixnums on ABCL**: Do not use fixnum-typed operators (`i=`, `i+`,
  etc.) on 64-bit values under `(safety 0)`; use standard `eql`/`=`/`+` on
  64-bit integers.
- **UTF-16 characters on ABCL**: ABCL has `char-code-limit = #x10000` (UTF-16
  code units). Gate `char-code-limit` branches at read time with
  `#.(if (>= char-code-limit #x110000) ...)` and use `string-to-utf8-octets` /
  `utf8-octets-to-string` from `utilities.lisp`.
- **Portable NaN and type-error assertions**: Use `float-features:float-nan-p`
  rather than `(eql ... float-features:*-float-nan)`. Only SBCL (non-opt)
  treats `(declare (type ...))` as a runtime assertion; guard tests relying on
  that with `#-(or opt abcl ccl)`.
- **SBCL-specific internals**: Guard `sb-kernel`, `sb-int`, `sb-ext`, and
  `sb-sys` with `#+sbcl` and provide portable `#-sbcl` fallbacks.
- **Keep `cl-protobufs.asd` in sync**: When adding test files, test `.proto`
  files, or `.proto` imports, update `cl-protobufs.asd` (including `:depends-on`
  and `:proto-search-path` for `proto2-descriptor-extensions.proto`).
