/* The FreeTDS benchmarks, in C with db-lib (its own API, without ODBC).
 *
 *   freetds select  N   read dbo.employees on N connections at once
 *   freetds insert  N   insert 1000 rows on each, one statement a row (db-lib
 *                       has no statement parameters: the values are written
 *                       into the SQL text)
 *   freetds bulk    N   the 1000 rows with the bulk copy API (bcp_sendrow)
 *
 * The inserts run in a transaction and commit at the end. */
#include <sybfront.h>
#include <sybdb.h>

#include "bench.h"

static int err_handler(DBPROCESS *dbproc, int severity, int dberr, int oserr,
                       char *dberrstr, char *oserrstr) {
  (void) dbproc; (void) severity; (void) oserr; (void) oserrstr;
  fprintf(stderr, "db-lib error %d: %s\n", dberr, dberrstr);
  exit(1);
}

static int msg_handler(DBPROCESS *dbproc, DBINT msgno, int msgstate, int severity,
                       char *msgtext, char *srvname, char *procname, int line) {
  (void) dbproc; (void) msgstate; (void) srvname; (void) procname; (void) line;
  if (severity > 10) {
    fprintf(stderr, "server error %d: %s\n", (int) msgno, msgtext);
    exit(1);
  }
  return 0;
}

static int bulk;
static char server[256];

static void connect_thread(bench_thread *t) {
  LOGINREC *login = dblogin();
  DBSETLUSER(login, bench_user());
  DBSETLPWD(login, bench_password());
  DBSETLCHARSET(login, "UTF-8");
  DBSETLDBNAME(login, "bench");
  dbsetlversion(login, DBVERSION_74);
  DBSETLENCRYPT(login, bench_tls()); /* TRUE: require, FALSE: off */
  if (bulk) BCP_SETL(login, TRUE);
  DBPROCESS *db = dbopen(login, server);
  dbloginfree(login);
  if (!db) die("connect");
  t->state = db;
}

static void disconnect_thread(bench_thread *t) {
  dbclose(t->state);
}

static void run(DBPROCESS *db, const char *sql) {
  if (dbcmd(db, sql) == FAIL || dbsqlexec(db) == FAIL) die(sql);
  while (dbresults(db) != NO_MORE_RESULTS)
    while (dbnextrow(db) != NO_MORE_ROWS);
}

/* select: every column of every row is converted to a C value. */
static void select_work(bench_thread *t) {
  DBPROCESS *db = t->state;
  DBINT emp_no;
  DBDATETIME birth, hire;
  char first[15 * 3 + 1], last[17 * 3 + 1], gender[4];
  long rows = 0;
  if (dbcmd(db, "SELECT * FROM dbo.employees") == FAIL || dbsqlexec(db) == FAIL) die("select");
  while (dbresults(db) != NO_MORE_RESULTS) {
    dbbind(db, 1, INTBIND, 0, (BYTE *) &emp_no);
    dbbind(db, 2, DATETIMEBIND, 0, (BYTE *) &birth);
    dbbind(db, 3, NTBSTRINGBIND, sizeof first, (BYTE *) first);
    dbbind(db, 4, NTBSTRINGBIND, sizeof last, (BYTE *) last);
    dbbind(db, 5, NTBSTRINGBIND, sizeof gender, (BYTE *) gender);
    dbbind(db, 6, DATETIMEBIND, 0, (BYTE *) &hire);
    while (dbnextrow(db) != NO_MORE_ROWS) rows++;
  }
  if (rows != 300024) die("select: wrong number of rows");
}

static void insert_work(bench_thread *t) {
  DBPROCESS *db = t->state;
  char sql[1024], c08[64], c12[16];
  run(db, "BEGIN TRANSACTION");
  for (int i = 0; i < INSERT_ROWS; i++) {
    int y, m, d;
    date_plus_days(i, &y, &m, &d);
    if (i % 3 == 0) strcpy(c08, "NULL"); else snprintf(c08, sizeof c08, "N'コメント %d'", i);
    if (i % 2) strcpy(c12, "NULL"); else snprintf(c12, sizeof c12, "%d", i * 2);
    snprintf(sql, sizeof sql,
             "INSERT INTO dbo.inserts (c01, c02, c03, c04, c05, c06, c07, c08, c09, c10, c11, c12) "
             "VALUES (%d, %lld, %d, %d, %.1f, %d.2500, N'name-%d', %s, 'code-%d', '%04d-%02d-%02d', "
             "'2020-01-01T%02d:%02d:%02d', %s)",
             i, (long long) t->index * 1000000 + i, i % 1000, i % 2, i * 0.5, i, i, c08, i,
             y, m, d, i / 3600, i / 60 % 60, i % 60, c12);
    run(db, sql);
  }
  run(db, "COMMIT");
}

/* UTF-16LE of a UTF-8 text of the BMP: the bulk copy of FreeTDS sends the
 * bytes of a character column as they are, so those of an nvarchar column
 * have to be UTF-16 already. Returns the length in bytes. */
static int utf16(char *dst, const char *src) {
  const unsigned char *p = (const unsigned char *) src;
  int n = 0;
  while (*p) {
    unsigned c;
    if (*p < 0x80) c = *p++;
    else if (*p < 0xE0) { c = (p[0] & 0x1F) << 6 | (p[1] & 0x3F); p += 2; }
    else { c = (p[0] & 0x0F) << 12 | (p[1] & 0x3F) << 6 | (p[2] & 0x3F); p += 3; }
    dst[n++] = c & 0xFF;
    dst[n++] = c >> 8;
  }
  return n;
}

/* bulk: the values are bound in their C types where db-lib has one, and as
 * text for decimal, date and datetime2. */
static void bulk_work(bench_thread *t) {
  DBPROCESS *db = t->state;
  DBINT c01, c12;
  DBBIGINT c02;
  DBSMALLINT c03;
  DBBIT c04;
  DBFLT8 c05;
  char c06[24], c07[128], c08[128], c09[64], c10[16], c11[32], text[64];
  run(db, "BEGIN TRANSACTION");
  if (bcp_init(db, "dbo.inserts", NULL, NULL, DB_IN) == FAIL) die("bcp_init");
  bcp_bind(db, (BYTE *) &c01, 0, -1, NULL, 0, SYBINT4, 1);
  bcp_bind(db, (BYTE *) &c02, 0, -1, NULL, 0, SYBINT8, 2);
  bcp_bind(db, (BYTE *) &c03, 0, -1, NULL, 0, SYBINT2, 3);
  bcp_bind(db, (BYTE *) &c04, 0, -1, NULL, 0, SYBBIT, 4);
  bcp_bind(db, (BYTE *) &c05, 0, -1, NULL, 0, SYBFLT8, 5);
  bcp_bind(db, (BYTE *) c06, 0, 0, NULL, 0, SYBCHAR, 6);
  bcp_bind(db, (BYTE *) c07, 0, 0, NULL, 0, SYBCHAR, 7);
  bcp_bind(db, (BYTE *) c08, 0, 0, NULL, 0, SYBCHAR, 8);
  bcp_bind(db, (BYTE *) c09, 0, 0, NULL, 0, SYBCHAR, 9);
  bcp_bind(db, (BYTE *) c10, 0, 0, NULL, 0, SYBCHAR, 10);
  bcp_bind(db, (BYTE *) c11, 0, 0, NULL, 0, SYBCHAR, 11);
  bcp_bind(db, (BYTE *) &c12, 0, -1, NULL, 0, SYBINT4, 12);
  for (int i = 0; i < INSERT_ROWS; i++) {
    int y, m, d;
    date_plus_days(i, &y, &m, &d);
    c01 = i;
    c02 = (DBBIGINT) t->index * 1000000 + i;
    c03 = i % 1000;
    c04 = i % 2;
    c05 = i * 0.5;
    bcp_collen(db, snprintf(c06, sizeof c06, "%d.2500", i), 6);
    snprintf(text, sizeof text, "name-%d", i);
    bcp_collen(db, utf16(c07, text), 7);
    if (i % 3 == 0) bcp_collen(db, 0, 8);
    else {
      snprintf(text, sizeof text, "コメント %d", i);
      bcp_collen(db, utf16(c08, text), 8);
    }
    bcp_collen(db, snprintf(c09, sizeof c09, "code-%d", i), 9);
    bcp_collen(db, snprintf(c10, sizeof c10, "%04d-%02d-%02d", y, m, d), 10);
    bcp_collen(db, snprintf(c11, sizeof c11, "2020-01-01 %02d:%02d:%02d", i / 3600, i / 60 % 60, i % 60), 11);
    if (i % 2) bcp_collen(db, 0, 12);
    else { bcp_collen(db, sizeof c12, 12); c12 = i * 2; }
    if (bcp_sendrow(db) == FAIL) die("bcp_sendrow");
  }
  if (bcp_done(db) != INSERT_ROWS) die("bcp_done");
  run(db, "COMMIT");
}

int main(int argc, char **argv) {
  if (argc != 3) die("usage: freetds select|insert|bulk THREADS");
  snprintf(server, sizeof server, "%s:%s", bench_host(), bench_port());
  if (dbinit() == FAIL) die("dbinit");
  dberrhandle(err_handler);
  dbmsghandle(msg_handler);
  int n = atoi(argv[2]);
  bench_ops ops = {connect_thread, NULL, disconnect_thread};
  if (strcmp(argv[1], "select") == 0) ops.work = select_work;
  else if (strcmp(argv[1], "insert") == 0) ops.work = insert_work;
  else if (strcmp(argv[1], "bulk") == 0) { ops.work = bulk_work; bulk = 1; }
  else die("unknown benchmark");
  bench_run(n, &ops);
  dbexit();
  return 0;
}
