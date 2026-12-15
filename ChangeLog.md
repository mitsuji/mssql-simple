# Changelog for mssql-simple

## 0.8.0.0

Faster conversion of rows, with ms-tds 0.6. This version changes the API
(see "Migration").

- Requires ms-tds 0.6: `RawBytes` (the values of `FromField`, `Column`,
  `nextRow`, `ParamValue` ...) is `Maybe Data.ByteString.ByteString`
  (strict) instead of a lazy `ByteString`.
- The conversion of the columns of `Data` types (`Int`, `Text`, `Double`,
  `Day`, `ByteString` ...) uses `fromRawBytesEither` of ms-tds: no
  exception is thrown and caught for each value. A value that is not
  convertible is still a `ConversionError`, with the reason of ms-tds
  (for example "invalid UTF-16" for an `nvarchar` value that is not valid
  UTF-16; before, the message of the exception of `text`).
- `RowParser`: its instances and `field` are inlined, and the columns of a
  row are joined with their metadata in one pass.

Reading 300,024 rows of 6 columns with one thread went from 314 ms to 253 ms
without TLS, and from 778 ms to 631 ms with the whole session encrypted
(see `benchmark/`).

### Migration

- A `FromField` instance of your own: its `RawBytes` is a strict
  `ByteString` (`LB.fromStrict` where a lazy one is wanted).
- `ToParam` / `ParamValue` / raw results (`nextRow`, `Column`): the same.
- Code that uses only `query`, `execute`, `FromRow`, `ToRow`, ... with the
  instances of this package needs no change.

## 0.7.6.1

- Faster conversion of rows (`query`, `fold`, `FromRow`): the conversion of
  a column no longer goes through `unsafePerformIO` (its protection against
  duplicated evaluation is not needed for a pure conversion), which was
  most of its cost. With ms-tds 0.5.3, which decodes the values faster,
  reading 300,024 rows of 6 columns went from about 990 ms to about 410 ms
  (see `benchmark/`).

## 0.7.6.0

- Bulk load: `bulkInsert` / `bulkInsertWith` insert rows (`ToRow`, as for
  `tvp`) with the bulk load protocol (`INSERT BULK`, as `bcp` and
  `SqlBulkCopy`), much faster than INSERT statements. The types of the
  columns are read from the table and the values converted to them (an
  integer to any integer, decimal or floating point column, `Text` to
  `nvarchar` or to `varchar` in the code page of the column, ...); a value
  that does not fit is a `BulkError` and nothing is sent. `BulkOptions`:
  `TABLOCK`, `CHECK_CONSTRAINTS`, `FIRE_TRIGGERS`, `KEEP_NULLS`,
  `ROWS_PER_BATCH`, `ORDER`.
- Column types: the integers, `bit`, `real` / `float`, `decimal` /
  `numeric`, `money` / `smallmoney`, the strings and binaries (including
  `(max)` and `text` / `ntext` / `image`), `uniqueidentifier` and the date
  and time types. Other types (`sql_variant`, `xml`, CLR types) are a
  `BulkError`.
  `char` / `varchar` / `text` values are declared with the collation of the
  column (`COLLATE`).
- A server error (a missing table, a constraint) is a `SqlError`, a
  command timeout cancels the load; the connection stays usable. Inside a
  transaction, the load is rolled back with it.
- Requires ms-tds >= 0.5.2.

## 0.7.5.0

- Columns by name: `fieldNamed` (case-insensitive; the first column of the
  name), which can be mixed with `field` (by position), and
  `genericFromRowByName` / `genericFromRowByNameWith` for records (the
  names of their fields). A row read with `fieldNamed` need not use every
  column. Columns without a name (e.g. `SELECT COUNT(*)`) are read only
  with `field`.

## 0.7.4.0

- `resultsOutputs`: the output parameters and the return status of a
  request read with `queryMultiple` (e.g. with the raw results).

## 0.7.3.0

- `varchar`, `char` and `text` columns read as `Text`, lazy `Text` and
  `String` (and `Maybe` of them), decoded in the code page of the collation
  of the column (ms-tds >= 0.5.1). Before, only `nvarchar`, `nchar` and
  `ntext` could be read as text.
- Allows tls 2.2 - 2.6.
- Tested with GHC 9.14.

## 0.7.2.0

Revision on Hackage: allow tls 2.2 - 2.6.

- Raw results of `queryMultiple` (results of any shape, e.g. for a driver of
  a generic database interface): `nextResultSet` (the columns of the next
  result set), `nextRow` (the values of a row) and `rowsAffected`.

## 0.7.1.1

- Fix: the tokens of a response were kept in memory until its end, however
  it was consumed (since 0.7.0.0); `fold` and `foldResult` now run in
  bounded memory.
- Allow template-haskell 2.24 (GHC 9.14).

## 0.7.1.0

The query API (additions only).

- Query API: `query` / `query_`, `execute` / `execute_` (rows affected),
  `fold` / `fold_`, `queryMultiple` / `nextResult` / `foldResult`; named
  parameters (`"@id" =: x`, `ToParam`) sent with sp_executesql, declarations
  derived from the types; rows via `FromRow` (tuples, `Only`, records with
  Generic deriving) and `FromField`; `SqlError` (every error of the request),
  `ConversionError`; `withTransactionLevel`.
- Stored procedures and output parameters: `callProc` / `callProc_`,
  `executeWithOutputs`, `output`, `Outputs` (`outputValue`, `returnStatus`).
- Table-valued parameters: `tvp` with rows of tuples, `Only` or records
  (`ToRow`, Generic deriving).
- The query API works on `connectWith` connections (TDS 7.4) and also on
  `connect` (TDS 7.1) as long as no TDS 7.2+ type is used (date / time
  types, `(max)` values longer than 4000 characters / 8000 bytes).

Note: `Database.MSSQLServer.Query` exports new names (`query`, `execute`,
`fold`, `output`, `tvp`, ...). Code that defines the same names and imports
the module unqualified may need a qualified or explicit import.

## 0.7.0.0

SQL Server 2022 / Azure SQL support with TDS 7.4 (requires ms-tds 0.5).

### New
- `connectWith` / `ConnectSettings`: secure by default (the whole session is
  encrypted with TLS 1.2, the server certificate is validated), TDS 7.4,
  TDS 8.0 strict encryption (`EncryptStrict`), Microsoft Entra ID access
  tokens (`AccessToken`), Azure SQL redirects, read-only application intent,
  connect / command timeouts.
- TDS 7.3 / 7.4 data types: `date`, `time`, `datetime2`, `datetimeoffset`,
  `(max)` types, `xml`, `sql_variant`; `varcharMaxVal`, `nvarcharMaxVal`,
  `varbinaryMaxVal` parameters.
- `connectionTdsVersion`, `isBroken`, `isTransientError`; `connectWith`
  retries transient errors (`csConnectRetryCount`).
- `csCAFile`: trust a private CA.
- `csHostNameInCertificate`: the server name for TLS (SNI and the name in
  the certificate), e.g. to validate the certificate when connecting with an
  IP address or through a tunnel. It applies to `csHost` only: after a
  redirect the certificate is checked against the new host. SNI is not sent
  for an IP address.
- INFO messages (`PRINT`, ...) of the server: `setMessageHandler`, `csOnMessage`.
- `foldSql` / `foldRpc`: process the rows of a large result as they arrive
  (bounded memory). Responses are now read packet by packet for every
  request.
- mssql-simple-entra (new package in this repository): managed identity,
  workload identity, service principal and Azure CLI tokens.

### Behaviour of connectWith
- The session uses the ANSI defaults like ODBC / SqlClient (LOGIN7 fODBC):
  ANSI_NULLS, ANSI_WARNINGS, QUOTED_IDENTIFIER ... ON, TEXTSIZE unlimited.
  For example `SELECT 1 / 0` is an error instead of NULL.

### Changed
- `Connection` is abstract (the constructor is hidden). A connection can be
  shared between threads: requests are serialized.
- An interrupted request (command timeout, or an asynchronous exception such
  as `System.Timeout.timeout`) is cancelled with an ATTENTION and the
  connection stays usable; it is marked broken only when the cancellation
  fails.
- `connect` (deprecated in favour of `connectWith`) keeps its behaviour, but
  a server that requires encryption now gets a fully encrypted session, and
  `connectEncryption` accepts 0x01 (ENCRYPT_ON).
- `connect` tries every resolved address.
- `withTransaction` rolls back on asynchronous exceptions too.

### Fixes
- Server disconnects and broken responses raise `ProtocolError`.
- A parameter that cannot be encoded (too long, out of range) raises an
  error without making the connection unusable.

### Build
- Requires ms-tds 0.5.

## 0.6.1.0

Maintenance release: bug fixes, TLS 1.2 (ms-tds 0.4.1) and GHC 9.2 - 9.12.
The API is unchanged.

- RPC parameters: the length of nvarchar / nchar values is their UTF-16
  length (surrogate pairs); values longer than 8000 bytes are rejected
  instead of wrapping the length; the decimal scale is computed exactly.
- An error followed by more results (the rest of a batch, or the next RPC
  of a request) raises QueryError / returns RpcResponseError instead of
  failing with "failed to parse token streams".
- Encrypted logins use TLS 1.2 (ms-tds 0.4.1), so current servers accept
  them.
- GHC 9.2 - 9.12 (base >= 4.16); a cabal file instead of package.yaml;
  unit and integration tests (SQL Server 2017 / 2019 / 2022).
