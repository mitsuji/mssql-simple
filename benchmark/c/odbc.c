/* The ODBC benchmarks, in C: the reference for the Microsoft ODBC Driver for
 * SQL Server (and the ODBC driver of FreeTDS with BENCH_ODBC_DRIVER=FreeTDS).
 *
 *   odbc select           N   read dbo.employees on N connections at once
 *   odbc insert           N   insert 1000 rows on each, one statement a row
 *                             (SQLExecDirect with parameters: sp_executesql)
 *   odbc insert-prepared  N   the same with SQLPrepare once and SQLExecute
 *                             a row (sp_prepare / sp_execute)
 *   odbc insert-array     N   the 1000 rows in one SQLExecute, as an array
 *                             of parameters (SQL_ATTR_PARAMSET_SIZE)
 *
 * The inserts run in a transaction (auto-commit off) and commit at the end. */
#include <sql.h>
#include <sqlext.h>

#include "bench.h"

static char conn_str[1024];

static void check(SQLRETURN r, SQLSMALLINT type, SQLHANDLE h, const char *what) {
  if (SQL_SUCCEEDED(r) || r == SQL_NO_DATA) return;
  SQLCHAR state[6], msg[1024];
  SQLINTEGER native;
  SQLSMALLINT len;
  fprintf(stderr, "%s failed\n", what);
  for (SQLSMALLINT i = 1;
       SQLGetDiagRec(type, h, i, state, &native, msg, sizeof msg, &len) == SQL_SUCCESS; i++)
    fprintf(stderr, "  %s %d %s\n", state, (int) native, msg);
  exit(1);
}

typedef struct {
  SQLHENV env;
  SQLHDBC dbc;
  SQLHSTMT stmt;
} odbc_state;

static void connect_thread(bench_thread *t) {
  odbc_state *s = calloc(1, sizeof *s);
  SQLAllocHandle(SQL_HANDLE_ENV, SQL_NULL_HANDLE, &s->env);
  SQLSetEnvAttr(s->env, SQL_ATTR_ODBC_VERSION, (SQLPOINTER) SQL_OV_ODBC3, 0);
  SQLAllocHandle(SQL_HANDLE_DBC, s->env, &s->dbc);
  check(SQLDriverConnect(s->dbc, NULL, (SQLCHAR *) conn_str, SQL_NTS, NULL, 0, NULL,
                         SQL_DRIVER_NOPROMPT), SQL_HANDLE_DBC, s->dbc, "connect");
  check(SQLAllocHandle(SQL_HANDLE_STMT, s->dbc, &s->stmt), SQL_HANDLE_DBC, s->dbc, "statement");
  t->state = s;
}

static void disconnect_thread(bench_thread *t) {
  odbc_state *s = t->state;
  SQLFreeHandle(SQL_HANDLE_STMT, s->stmt);
  SQLDisconnect(s->dbc);
  SQLFreeHandle(SQL_HANDLE_DBC, s->dbc);
  SQLFreeHandle(SQL_HANDLE_ENV, s->env);
  free(s);
}

/* select: every column of every row is converted to a C value. */
static void select_work(bench_thread *t) {
  odbc_state *s = t->state;
  SQLHSTMT st = s->stmt;
  SQLINTEGER emp_no;
  SQL_DATE_STRUCT birth, hire;
  SQLWCHAR first[15], last[17], gender[2];
  SQLLEN ind[6];
  check(SQLExecDirect(st, (SQLCHAR *) "SELECT * FROM dbo.employees", SQL_NTS),
        SQL_HANDLE_STMT, st, "select");
  SQLBindCol(st, 1, SQL_C_SLONG, &emp_no, 0, &ind[0]);
  SQLBindCol(st, 2, SQL_C_TYPE_DATE, &birth, 0, &ind[1]);
  SQLBindCol(st, 3, SQL_C_WCHAR, first, sizeof first, &ind[2]);
  SQLBindCol(st, 4, SQL_C_WCHAR, last, sizeof last, &ind[3]);
  SQLBindCol(st, 5, SQL_C_WCHAR, gender, sizeof gender, &ind[4]);
  SQLBindCol(st, 6, SQL_C_TYPE_DATE, &hire, 0, &ind[5]);
  long rows = 0;
  SQLRETURN r;
  while ((r = SQLFetch(st)) != SQL_NO_DATA) {
    check(r, SQL_HANDLE_STMT, st, "fetch");
    rows++;
  }
  SQLCloseCursor(st);
  if (rows != 300024) die("select: wrong number of rows");
}

/* The parameters of one row, bound row-wise. */
typedef struct {
  SQLINTEGER c01;           SQLLEN i01;
  SQLBIGINT c02;            SQLLEN i02;
  SQLSMALLINT c03;          SQLLEN i03;
  unsigned char c04;        SQLLEN i04;
  double c05;               SQLLEN i05;
  SQLCHAR c06[24];          SQLLEN i06;
  SQLWCHAR c07[51];         SQLLEN i07;
  SQLWCHAR c08[201];        SQLLEN i08;
  SQLCHAR c09[51];          SQLLEN i09;
  SQL_DATE_STRUCT c10;      SQLLEN i10;
  SQL_TIMESTAMP_STRUCT c11; SQLLEN i11;
  SQLINTEGER c12;           SQLLEN i12;
} row;

static SQLLEN put_wide(SQLWCHAR *dst, const SQLWCHAR *prefix, int nprefix, const char *ascii) {
  int n = 0;
  for (int k = 0; k < nprefix; k++) dst[n++] = prefix[k];
  for (const char *p = ascii; *p; p++) dst[n++] = (SQLWCHAR) *p;
  dst[n] = 0;
  return n * sizeof(SQLWCHAR);
}

static void fill_row(row *r, int t, int i) {
  static const SQLWCHAR comment[] = {0x30B3, 0x30E1, 0x30F3, 0x30C8, ' '}; /* "コメント " */
  char buf[32];
  r->c01 = i;                             r->i01 = 0;
  r->c02 = (SQLBIGINT) t * 1000000 + i;   r->i02 = 0;
  r->c03 = i % 1000;                      r->i03 = 0;
  r->c04 = i % 2;                         r->i04 = 0;
  r->c05 = i * 0.5;                       r->i05 = 0;
  r->i06 = snprintf((char *) r->c06, sizeof r->c06, "%d.2500", i);
  snprintf(buf, sizeof buf, "name-%d", i);
  r->i07 = put_wide(r->c07, NULL, 0, buf);
  if (i % 3 == 0) r->i08 = SQL_NULL_DATA;
  else { snprintf(buf, sizeof buf, "%d", i); r->i08 = put_wide(r->c08, comment, 5, buf); }
  r->i09 = snprintf((char *) r->c09, sizeof r->c09, "code-%d", i);
  int y, m, d;
  date_plus_days(i, &y, &m, &d);
  r->c10.year = y; r->c10.month = m; r->c10.day = d; r->i10 = 0;
  r->c11.year = 2020; r->c11.month = 1; r->c11.day = 1;
  r->c11.hour = i / 3600; r->c11.minute = i / 60 % 60; r->c11.second = i % 60;
  r->c11.fraction = 0;                    r->i11 = 0;
  if (i % 2) r->i12 = SQL_NULL_DATA; else { r->c12 = i * 2; r->i12 = 0; }
}

static const char *insert_sql =
  "INSERT INTO dbo.inserts (c01, c02, c03, c04, c05, c06, c07, c08, c09, c10, c11, c12) "
  "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)";

static void bind_row(SQLHSTMT st, row *r) {
#define BIND(n, ctype, sqltype, size, digits, field) \
  check(SQLBindParameter(st, n, SQL_PARAM_INPUT, ctype, sqltype, size, digits, \
                         &r->c##field, sizeof r->c##field, &r->i##field), SQL_HANDLE_STMT, st, "bind")
  BIND(1, SQL_C_SLONG, SQL_INTEGER, 0, 0, 01);
  BIND(2, SQL_C_SBIGINT, SQL_BIGINT, 0, 0, 02);
  BIND(3, SQL_C_SSHORT, SQL_SMALLINT, 0, 0, 03);
  BIND(4, SQL_C_BIT, SQL_BIT, 0, 0, 04);
  BIND(5, SQL_C_DOUBLE, SQL_DOUBLE, 0, 0, 05);
  BIND(6, SQL_C_CHAR, SQL_DECIMAL, 18, 4, 06);
  BIND(7, SQL_C_WCHAR, SQL_WVARCHAR, 50, 0, 07);
  BIND(8, SQL_C_WCHAR, SQL_WVARCHAR, 200, 0, 08);
  BIND(9, SQL_C_CHAR, SQL_VARCHAR, 50, 0, 09);
  BIND(10, SQL_C_TYPE_DATE, SQL_TYPE_DATE, 10, 0, 10);
  BIND(11, SQL_C_TYPE_TIMESTAMP, SQL_TYPE_TIMESTAMP, 23, 3, 11);
  BIND(12, SQL_C_SLONG, SQL_INTEGER, 0, 0, 12);
#undef BIND
}

static void begin(odbc_state *s) {
  check(SQLSetConnectAttr(s->dbc, SQL_ATTR_AUTOCOMMIT, (SQLPOINTER) SQL_AUTOCOMMIT_OFF, 0),
        SQL_HANDLE_DBC, s->dbc, "auto-commit off");
}

static void commit(odbc_state *s) {
  check(SQLEndTran(SQL_HANDLE_DBC, s->dbc, SQL_COMMIT), SQL_HANDLE_DBC, s->dbc, "commit");
}

static void insert_work(bench_thread *t) {
  odbc_state *s = t->state;
  row r;
  begin(s);
  bind_row(s->stmt, &r);
  for (int i = 0; i < INSERT_ROWS; i++) {
    fill_row(&r, t->index, i);
    check(SQLExecDirect(s->stmt, (SQLCHAR *) insert_sql, SQL_NTS), SQL_HANDLE_STMT, s->stmt, "insert");
  }
  commit(s);
}

static void insert_prepared_work(bench_thread *t) {
  odbc_state *s = t->state;
  row r;
  begin(s);
  check(SQLPrepare(s->stmt, (SQLCHAR *) insert_sql, SQL_NTS), SQL_HANDLE_STMT, s->stmt, "prepare");
  bind_row(s->stmt, &r);
  for (int i = 0; i < INSERT_ROWS; i++) {
    fill_row(&r, t->index, i);
    check(SQLExecute(s->stmt), SQL_HANDLE_STMT, s->stmt, "insert");
  }
  commit(s);
}

static void insert_array_work(bench_thread *t) {
  odbc_state *s = t->state;
  row *rs = calloc(INSERT_ROWS, sizeof *rs);
  begin(s);
  for (int i = 0; i < INSERT_ROWS; i++) fill_row(&rs[i], t->index, i);
  SQLSetStmtAttr(s->stmt, SQL_ATTR_PARAM_BIND_TYPE, (SQLPOINTER) sizeof(row), 0);
  SQLSetStmtAttr(s->stmt, SQL_ATTR_PARAMSET_SIZE, (SQLPOINTER) INSERT_ROWS, 0);
  check(SQLPrepare(s->stmt, (SQLCHAR *) insert_sql, SQL_NTS), SQL_HANDLE_STMT, s->stmt, "prepare");
  bind_row(s->stmt, &rs[0]);
  check(SQLExecute(s->stmt), SQL_HANDLE_STMT, s->stmt, "insert");
  commit(s);
  free(rs);
}

int main(int argc, char **argv) {
  if (argc != 3) die("usage: odbc select|insert|insert-prepared|insert-array THREADS");
  const char *driver = env_or("BENCH_ODBC_DRIVER", "ODBC Driver 18 for SQL Server");
  int freetds = strcmp(driver, "FreeTDS") == 0;
  if (freetds)
    snprintf(conn_str, sizeof conn_str,
             "Driver={%s};Server=%s;Port=%s;Database=bench;UID=%s;PWD=%s;TDS_Version=7.4;"
             "ClientCharset=UTF-8;Encryption=%s",
             driver, bench_host(), bench_port(), bench_user(), bench_password(),
             bench_tls() ? "require" : "off");
  else
    snprintf(conn_str, sizeof conn_str,
             "Driver={%s};Server=%s,%s;Database=bench;UID=%s;PWD=%s;Encrypt=%s;"
             "TrustServerCertificate=yes",
             driver, bench_host(), bench_port(), bench_user(), bench_password(),
             bench_tls() ? "yes" : "no");
  int n = atoi(argv[2]);
  bench_ops ops = {connect_thread, NULL, disconnect_thread};
  if (strcmp(argv[1], "select") == 0) ops.work = select_work;
  else if (strcmp(argv[1], "insert") == 0) ops.work = insert_work;
  else if (strcmp(argv[1], "insert-prepared") == 0) ops.work = insert_prepared_work;
  else if (strcmp(argv[1], "insert-array") == 0) ops.work = insert_array_work;
  else die("unknown benchmark");
  bench_run(n, &ops);
  return 0;
}
