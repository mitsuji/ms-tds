# Changelog for ms-tds

## 0.4.1.0

Maintenance release: bug fixes, TLS 1.2 and GHC 9.2 - 9.12. The API is
unchanged except for the additions below.

### Fixes
- money: the low 32 bits are unsigned (values like 214748.3648 were decoded
  as negative).
- tinyint is 0 - 255 (255 was decoded as -1).
- Names longer than 127 characters and messages longer than 32767
  characters are decoded correctly (the length overflowed).
- RPC procedure / parameter name lengths are counted in UTF-16 code units.
- PRELOGIN: unknown option tokens are skipped; an empty option list is
  accepted.
- An unknown TYPE_INFO or a missing COLMETADATA fails in `Get` instead of
  a pattern match error.
- LOGIN7: the client MAC address is padded to 6 bytes (with the default,
  empty address the fields after it were misplaced).
- PRELOGIN: THREADID without a value is encoded with the length 0.
- Integers out of the range of the SQL type (tinyint, smallint, int,
  bigint) raise an error instead of being wrapped.

### TLS
- TLS 1.2 (TLS 1.0 was the only version, which current servers reject and
  tls >= 2.0 does not implement). A TLS record may span several packets.
- `contextNew` keeps its behaviour (no certificate validation). New:
  `contextNewWith`, `contextNewStrict`, `clientParamsValidating`,
  `clientParamsTrustServerCertificate`.
- The TLS handshake may come in TABULAR RESULT packets (0x04) from older
  servers as well as in PRELOGIN packets. `newWrappedBackend` (the TLS
  backend of `contextNewWith`) is exported.

### Build
- GHC 9.2 - 9.12 (base >= 4.16).
- A cabal file instead of package.yaml; the flag `crypton` selects
  tls >= 1.7 with crypton-x509-* or an older tls with x509-*.
