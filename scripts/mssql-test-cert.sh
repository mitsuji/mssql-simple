#!/usr/bin/env bash
# Issue a server certificate from a throw-away CA and install it into a
# SQL Server (Linux) docker container, then restart it.
#   usage: scripts/mssql-test-cert.sh <container> <output dir>
# Afterwards set MSSQL_CA_FILE=<output dir>/ca.pem for the integration tests.
set -euo pipefail
container=$1
out=$2
mkdir -p "$out"
cd "$out"
hn=$(docker exec "$container" hostname)
openssl req -x509 -newkey rsa:2048 -nodes -keyout ca.key -out ca.pem -days 30 -subj "/CN=mssql-simple test CA" \
  -addext "basicConstraints=critical,CA:TRUE" -addext "keyUsage=critical,keyCertSign,cRLSign"
openssl req -newkey rsa:2048 -nodes -keyout server.key -out server.csr -subj "/CN=$hn"
printf "subjectAltName=DNS:%s,DNS:localhost\nextendedKeyUsage=serverAuth\nkeyUsage=critical,digitalSignature,keyEncipherment\n" "$hn" > ext.cnf
openssl x509 -req -in server.csr -CA ca.pem -CAkey ca.key -CAcreateserial -out server.pem -days 30 -extfile ext.cnf
docker exec -u root "$container" mkdir -p /var/opt/mssql/certs
docker cp server.pem "$container":/var/opt/mssql/certs/server.pem
docker cp server.key "$container":/var/opt/mssql/certs/server.key
# The 2017 image runs SQL Server as root and has no mssql user.
docker exec -u root "$container" bash -c 'chmod 600 /var/opt/mssql/certs/server.key &&
  printf "[network]\ntlscert = /var/opt/mssql/certs/server.pem\ntlskey = /var/opt/mssql/certs/server.key\ntlsprotocols = 1.2\nforceencryption = 0\n" > /var/opt/mssql/mssql.conf &&
  if id mssql > /dev/null 2>&1; then chown -R mssql /var/opt/mssql/certs /var/opt/mssql/mssql.conf; fi'
docker restart "$container" > /dev/null
# Wait until a real login succeeds: the errorlog line can come from the old
# log, and logins fail for a while after "ready for client connections".
sleep 5
for i in $(seq 1 90); do
  if docker exec "$container" bash -c '
      pw="${MSSQL_SA_PASSWORD:-$SA_PASSWORD}"
      for s in /opt/mssql-tools18/bin/sqlcmd /opt/mssql-tools/bin/sqlcmd; do
        [ -x "$s" ] || continue
        "$s" -S localhost -U sa -P "$pw" -C -l 5 -Q "SELECT 1" > /dev/null 2>&1 && exit 0
        "$s" -S localhost -U sa -P "$pw" -l 5 -Q "SELECT 1" > /dev/null 2>&1 && exit 0
      done
      exit 1' 2>/dev/null; then
    sleep 2; exit 0
  fi
  sleep 2
done
echo "SQL Server did not restart" >&2
docker logs --tail 50 "$container" >&2
exit 1
