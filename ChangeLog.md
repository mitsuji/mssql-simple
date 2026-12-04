# Changelog for mssql-simple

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
