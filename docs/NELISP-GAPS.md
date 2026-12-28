# Differences met in stage 1

Measured 2026-12-28 with NeLisp `8fb9a7c0a` against GNU Emacs 31.1.

- Its `seq` library has no `seq-copy` and no `seq-doseq`, so qrencode.el signals `void-function`.
  `nl-qr` defines both when missing. The unwrapped `nelisp-line-qr.el` cannot make a QR code on this runtime.
- `insert-file-contents-literally` ignores BEG and END for `/dev/urandom` and ends in `memory exhausted`.
  `nl-crypto` reads it through `od`.
- `gnutls-symmetric-encrypt` and `gnutls-hash-mac` do not exist.

In GNU Emacs 31.1, `rfc2104-hash` replaces a long key by the hex text of its hash (RFC 4231 cases 6 and 7 fail).
