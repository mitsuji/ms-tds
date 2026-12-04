# Changelog for ms-tds

## 0.5.0.0 (unreleased)

### Breaking changes
- Wider types: `MCDUserType` and `RVUserType` are `Word32`, `DoneRowCount` is
  `Int64`, `InfoLineNumber` is `Int32` (TDS 7.2 sizes).
- New constructors in `TypeInfo`, `TokenStream` and `ClientMessage`.
- `Login7` has a new field (`l7FeatureExt`).

### Other
- `RpcReqBatchTvp`, `TvpTypeName`: table-valued parameters of RPC requests.
- `Money` is a number (`Eq`, `Ord`, `Num`, `Fractional`, `Real`, `RealFrac`).

### Streaming
- `getPacket`, `TokenParserState`, `tokenParserState`, `getTokenStream`: read
  a response packet by packet and token by token.

### Cancellation
- `CMAttention`: the ATTENTION message (cancel the request in progress).
- `getServerTokenStreams` reads every token stream of a message, including
  an attention acknowledgment that follows the final DONE.

### TDS 7.2 - 7.4
- `getServerTokenStreams` / `getTokenStreamsWith` parse responses of a given
  TDS version (the version in LOGINACK is followed automatically).
- LOGIN7 layout of TDS 7.2+ and FeatureExt (TDS 7.4), FEDAUTH feature
  (security token), FEDAUTH_TOKEN message.
- ALL_HEADERS (`CMSqlBatchH`, `CMRpcRequestH`) with the transaction descriptor.
- RPC batch separator of TDS 7.2+.
- Tokens: NBCROW (returned as `TSRow`), FEATUREEXTACK, FEDAUTHINFO,
  SESSIONSTATE; ENVCHANGE parsed by type (including routing, `routingInfo`).
- Data types: PLP (`varchar(max)`, `nvarchar(max)`, `varbinary(max)`), `xml`,
  UDT, `sql_variant` (`unwrapVariant`), `date`, `time`, `datetime2`,
  `datetimeoffset` (`Day`, `TimeOfDay`, `LocalTime`, `ZonedTime`, `UTCTime`).
- `TDS` version constants `tdsVersion71` .. `tdsVersion74`.

### Fixes
- money: wrong value when the low 32 bits have the top bit set.
- tinyint was read as signed.
- Lengths of column names, error messages and ENVCHANGE values over 127 characters.
- RPC procedure / parameter name lengths with surrogate pairs.
- PRELOGIN: unknown options are skipped; malformed input is a decode error.
- Unsupported TYPE_INFO is a decode error instead of a crash.
- NULL is convertible to every `Maybe a`.

### TLS
- TLS 1.2 (TLS 1.0 / 1.1 are no longer offered).
- `contextNewWith`, `clientParamsValidating`, `clientParamsTrustServerCertificate`
  (certificate validation), `contextNewStrict` (TDS 8.0).
- Supports tls 1.5 - 2.1 (GHC 9.2 - 9.12).

### Build
- Cabal file instead of package.yaml, test suite, CI.
