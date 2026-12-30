# Differences met in stage 1

Measured 2026-12-28 with NeLisp `8fb9a7c0a` against GNU Emacs 31.1.

- Its `seq` library has no `seq-copy` and no `seq-doseq`, so qrencode.el signals `void-function`.
  `nl-qr` defines both when missing. The unwrapped `nelisp-line-qr.el` cannot make a QR code on this runtime.
- `insert-file-contents-literally` ignores BEG and END for `/dev/urandom` and ends in `memory exhausted`.
  `nl-crypto` reads it through `od`.
- `gnutls-symmetric-encrypt` and `gnutls-hash-mac` do not exist.

In GNU Emacs 31.1, `rfc2104-hash` replaces a long key by the hex text of its hash (RFC 4231 cases 6 and 7 fail).

# Differences met in nl-canvas

Measured 2026-12-31 with NeLisp `8fb9a7c0a` against GNU Emacs 31.1.

- `float-pi` is void. `nl-canvas` defines its own constant.
- `-l NAME` does not search the load path (`file-missing`); a file name is needed.
- `write-region` into a missing directory signals plain `error` ("wrf returned -2"), not `file-error`.
  The worker turns any write failure into `io`.
- `byte-compile-file` fails (`void-variable last-coding-system-used`, then `void-function coding-system-type`).
  `byte-compile` of a function works, after about 4 s to load the compiler once; `.elc` files made by GNU Emacs load.
- `aset` on a unibyte string is slow: 1,000,000 read and write steps take 2.9 s interpreted and 1.6 s compiled,
  against 1.3 s and 0.05 s on a vector. `fillarray` on a 1.9 MB string takes 1.3 s (Emacs: 4 ms).
  `nl-canvas` keeps pixels in a vector, one integer each.
- No CRC-32, Adler-32 or zlib functions (Emacs has only zlib decompression). `nl-canvas` computes them.
- The old Windows build (NeLisp v1.5.0-2273) has no `atan`, `tan`, `acos`, `asin`, `byte-compile` or
  `cl-remove-if-not`, and its `sqrt` takes about 550 us (`round` 40 us, float arithmetic 10-14 us; most other
  operations about 1 us on Linux). There a 200x200 gradient took 4.7-6.8 s and the demo over 50 s.
  `nl-canvas` keeps its own arc tangent and compile guard for such builds.
- The newer build (r195) closes these: `sqrt` about 1.2 us, `round` 4 us, float arithmetic 0.5-2 us, and the
  functions above exist. In the r195 installation tried on Windows, `(require 'bytecomp)` still fails
  (`file-missing`), so `nl-canvas-compile` does nothing there. Its `ert.el` has no `skip-unless` or
  `ert-select-tests`.
