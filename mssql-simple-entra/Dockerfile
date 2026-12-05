# Build context: the root of this repository (ms-tds comes from Hackage)
#   docker build -f mssql-simple-entra/Dockerfile .
FROM haskell:9.6.7-slim AS build
WORKDIR /src

# Dependencies first, from the .cabal files only, so that this layer stays
# cached while the sources change.
COPY cabal.project mssql-simple.cabal ./
COPY mssql-simple-entra/mssql-simple-entra.cabal mssql-simple-entra/
RUN cabal update && cabal build --constraint='mssql-simple-entra +check' --only-dependencies --disable-tests all

COPY . .
RUN cabal build --constraint='mssql-simple-entra +check' --disable-tests exe:mssql-simple-entra-check \
 && cp "$(cabal list-bin --constraint='mssql-simple-entra +check' --disable-tests exe:mssql-simple-entra-check)" /mssql-simple-entra-check

FROM debian:bookworm-slim
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates libgmp10 netbase \
 && rm -rf /var/lib/apt/lists/*
COPY --from=build /mssql-simple-entra-check /usr/local/bin/mssql-simple-entra-check
ENTRYPOINT ["/usr/local/bin/mssql-simple-entra-check"]
