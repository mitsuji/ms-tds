# Changelog for ms-tds

## 0.6.0.0

Faster conversion of rows. This version changes the API (see "Migration").

- `RawBytes` is `Maybe Data.ByteString.ByteString` (strict) instead of
  `Maybe Data.ByteString.Lazy.ByteString`. A value is a slice of the
  received packet, not a copy. PLP values (the `(max)` types) are joined
  into one strict `ByteString`.
- `Data` has a new method, `fromRawBytesEither :: TypeInfo -> RawBytes ->
  Either String a`: `fromRawBytes` that returns the reason instead of
  throwing it when the value is not convertible (a type that does not
  match, NULL into a type that is not `Maybe`, a value of a wrong length,
  invalid UTF-16 ...). `Int`, `Integer`, `Bool`, `Double`, `Float`,
  `Text`, strict `ByteString` and `Day` convert without catching an
  exception; the other types catch the exception of `fromRawBytes` (the
  default of the method), as before.
- `Text` of `nvarchar` / `nchar` / `ntext`: invalid UTF-16 (an odd length,
  a surrogate without its pair) is reported as "invalid UTF-16".
- The readers of the columns of a ROW / NBCROW are made once for each
  COLMETADATA, instead of looking at the type of each column for every row.

Reading 300,024 rows of 6 columns with mssql-simple 0.8 went from about
340 ms to about 210 ms (with mssql-simple 0.7.6.1 and ms-tds 0.5.3.0 on the
same machine; see the benchmarks of mssql-simple).

### Migration

- Code that builds or reads `RawBytes` (a `Data` instance of your own,
  `RowColumnData`, `ReturnValue`, `BulkLoad` rows ...): use
  `Data.ByteString` instead of `Data.ByteString.Lazy` (`LB.toStrict` /
  `LB.fromStrict` where a lazy `ByteString` is still wanted).
- A `Data` instance of your own needs no change for `fromRawBytesEither`
  (its default catches the exceptions of `fromRawBytes`). Define it to
  convert without exceptions.
- `fromRawBytes` of lazy `ByteString` and lazy `Text` (`Data` instances of
  `Data.ByteString.Lazy.ByteString` and `Data.Text.Lazy.Text`) still exist.

## 0.5.3.0

Faster decoding of rows. The API is unchanged except for the addition below.

- The bytes of a value are taken from the input with `getByteString`
  instead of `getLazyByteString` (the same bytes, without the bookkeeping
  of lazy chunks).
- `int`, `bigint`, `smallint`, `tinyint`, `bit` and `date` values are read
  from their bytes without a `Get` when converted (`fromRawBytes` of `Int`,
  `Integer`, `Day`), and `date` is computed on an `Int` instead of an
  `Integer`.
- `dateOfDays` (`Database.Tds.Primitives.DateTime`): the date of a number of
  days since 0001-01-01.

Reading 300,024 rows of 6 columns with mssql-simple went from about 990 ms
to about 410 ms (with mssql-simple 0.7.6.1; see the benchmarks of
mssql-simple).

## 0.5.2.0

Bulk load. The API is unchanged except for the additions below.

- `BulkLoad`, `BulkColumn`, `putBulkLoadMessage`: the bulk load message
  (packet type 0x07) sent after an `INSERT BULK` statement: COLMETADATA,
  ROW and DONE tokens. PLP values are sent with an unknown total length, as
  SQL Server requires in a bulk load; text / ntext / image values with a
  text pointer and a timestamp. The type and the flags of each
  `BulkColumn` must be those of the column of the table (as a
  `SELECT TOP 0` gives them), or the server rejects the load (error 4816).
- `encodeCodePage` (`Database.Tds.Primitives.CodePage`): encode text in the
  code page of a collation; `Nothing` when a character is not in it.

## 0.5.1.0

Non-Unicode strings (`char`, `varchar`, `text`) as text. The API is
unchanged except for the additions below.

- `char`, `varchar` and `text` columns can be read as `Text`, lazy `Text`
  and `String` (and their `Maybe`), decoded in the code page of the
  collation of the column (the SQL sort order, the UTF-8 flag, or the
  locale of a Windows collation). Before, only the Unicode types (`nchar`,
  `nvarchar`, `ntext`) could be read as text; the others were rejected.
  `ByteString` still gives the raw bytes. Writing text still sends the
  Unicode types.
- New module `Database.Tds.Primitives.CodePage` (`collationCodePage`,
  `decodeCodePage`). It is not exported from `Database.Tds.Message`, so
  that modules importing that one whole with their own functions of these
  names (HDBC-mssql 0.1, persistent-mssql 0.1) still build.
- The code pages are made by GHC (iconv on POSIX systems). A non-ASCII
  value in a code page that is not available on the system is an error.
- Depends on `containers`.
- Tested with GHC 9.14.

## 0.5.0.0

Revision 1 on Hackage (also 0.4.1.0): allow template-haskell 2.24 (GHC 9.14).
Revision 2 on Hackage: allow tls 2.2 - 2.6 and crypton-x509-store /
crypton-x509-system 1.7 - 1.10.

TDS 7.2 - 7.4 (SQL Server 2008 - 2022, Azure SQL), TDS 8.0 strict
encryption, Microsoft Entra ID tokens, cancellation and streaming.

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
- Lengths of ENVCHANGE values over 127 characters.
- NULL is convertible to every `Maybe a`.

### TLS
- `clientParamsValidatingWithCA`: trust additional CA certificates.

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
