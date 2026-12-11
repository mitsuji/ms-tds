# ms-tds: TDS Protocol implemented in Haskell

This library is a Haskell implementation of the Tabular Data Stream (TDS) protocol
used by Microsoft SQL Server and Azure SQL.

It is the protocol layer of [mssql-simple](https://github.com/mitsuji/mssql-simple).
Most applications should use mssql-simple (or HDBC-mssql / persistent-mssql) instead;
use ms-tds directly when you need the messages themselves
(a custom client, a proxy, a protocol tool or tests).

**Documentation:** <https://mitsuji.github.io/mssql-simple/ms-tds.html>
([日本語](https://mitsuji.github.io/mssql-simple/ja/ms-tds.html))


## Features

* ODBC independent, implemented only in Haskell

* Message types compatible with the
  [binary](https://hackage.haskell.org/package/binary) package
  (`Data.Binary.Put` / `Data.Binary.Get`)

* TDS 7.1 - 7.4 (SQL Server 2000 SP1 and later, Azure SQL);
  mssql-simple requests TDS 7.4 (SQL Server 2012 and later) by default

* TLS for the login only, for the whole connection, and TDS 8.0 strict encryption
  (`Database.Tds.Transport`)

* LOGIN7 with FeatureExt, FEDAUTH (Microsoft Entra ID access tokens)

* SQL batch and RPC requests (ALL_HEADERS, table-valued parameters), ATTENTION (cancellation),
  bulk load (`INSERT BULK`)

* Token streams of responses, read whole or packet by packet / token by token (streaming)

* Data types including PLP (`varchar(max)` etc.), `xml`, `sql_variant`,
  `date` / `time` / `datetime2` / `datetimeoffset`, `money`, `decimal`;
  non-Unicode strings decoded in the code page of the collation

* Tested with SQL Server 2022 and Azure SQL Database (through the CI of mssql-simple)


## Not implemented

* Decoding of client messages: `getLogin7`, `getSqlBatch`, `getRpcRequest`
  (a server implementation would need these)

* Encoding of token streams: `putTokenStreams`

* ALTMETADATA / ALTROW tokens (`COMPUTE BY`, removed from SQL Server 2012)

* MARS, SSPI (Windows integrated authentication), distributed transactions


## Related projects

* [mssql-simple](https://github.com/mitsuji/mssql-simple)
  : SQL Server client library implemented in Haskell

* [mssql-simple-entra](https://github.com/mitsuji/mssql-simple/tree/master/mssql-simple-entra)
  : Microsoft Entra ID authentication for mssql-simple

* [HDBC-mssql](https://github.com/mitsuji/HDBC-mssql)
  : HDBC driver (also used by HRR)

* [persistent-mssql](https://github.com/mitsuji/persistent-mssql)
  : persistent backend

* [mssql-simple-example](https://github.com/mitsuji/mssql-simple-example)
  : Usage example of mssql-simple
