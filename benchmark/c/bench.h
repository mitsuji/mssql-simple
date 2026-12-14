/* What the C benchmarks share: the settings of the environment, the threads
 * and the clock, and the values of the rows the insert benchmarks write.
 *
 * Every benchmark connects one connection per thread first, then starts the
 * clock, lets all threads do their work at once, and stops the clock when the
 * last one is done. It prints the wall time in milliseconds. */
#ifndef BENCH_H
#define BENCH_H

#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#define INSERT_ROWS 1000

static const char *env_or(const char *name, const char *dflt) {
  const char *v = getenv(name);
  return (v && *v) ? v : dflt;
}

static const char *bench_host(void)     { return env_or("MSSQL_HOST", "localhost"); }
static const char *bench_port(void)     { return env_or("MSSQL_PORT", "1433"); }
static const char *bench_user(void)     { return env_or("MSSQL_USER", "sa"); }
static const char *bench_password(void) { return env_or("MSSQL_PASSWORD", ""); }
/* BENCH_TLS=1: the whole session is encrypted; otherwise only the login. */
static int bench_tls(void)              { return strcmp(env_or("BENCH_TLS", "0"), "1") == 0; }

static double now_ms(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return ts.tv_sec * 1000.0 + ts.tv_nsec / 1e6;
}

static void die(const char *what) {
  fprintf(stderr, "%s\n", what);
  exit(1);
}

/* The values of row i (0 .. INSERT_ROWS-1) of thread t, the same in every
 * benchmark:
 *   c01 int            i
 *   c02 bigint         t * 1000000 + i
 *   c03 smallint       i % 1000
 *   c04 bit            i % 2
 *   c05 float          i * 0.5
 *   c06 decimal(18,4)  i + 0.25
 *   c07 nvarchar(50)   "name-<i>"
 *   c08 nvarchar(200)  NULL when i % 3 == 0, otherwise "コメント <i>"
 *   c09 varchar(50)    "code-<i>"
 *   c10 date           2000-01-01 + i days
 *   c11 datetime2(3)   2020-01-01 00:00:00 + i seconds
 *   c12 int            NULL when i is odd, otherwise i * 2 */

/* Days from 2000-01-01 to a calendar date (for the date columns). */
static void date_plus_days(int days, int *y, int *m, int *d) {
  static const int mdays[] = {31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31};
  *y = 2000; *m = 1; *d = 1;
  while (days > 0) {
    int leap = (*y % 4 == 0 && *y % 100 != 0) || *y % 400 == 0;
    int dim = mdays[*m - 1] + (*m == 2 && leap);
    if (*d + days <= dim) { *d += days; return; }
    days -= dim - *d + 1;
    *d = 1;
    if (++*m > 12) { *m = 1; ++*y; }
  }
}

/* The threads: setup runs on each thread before the clock starts (connect),
 * work runs after, teardown after the clock stops. */
typedef struct {
  int index;
  void *state;
} bench_thread;

typedef struct {
  void (*setup)(bench_thread *);
  void (*work)(bench_thread *);
  void (*teardown)(bench_thread *);
} bench_ops;

typedef struct {
  bench_thread thread;
  const bench_ops *ops;
  pthread_barrier_t *ready, *go, *done;
} bench_arg;

static void *bench_main(void *p) {
  bench_arg *a = p;
  a->ops->setup(&a->thread);
  pthread_barrier_wait(a->ready);
  pthread_barrier_wait(a->go);
  a->ops->work(&a->thread);
  pthread_barrier_wait(a->done);
  if (a->ops->teardown) a->ops->teardown(&a->thread);
  return NULL;
}

/* Run n threads and print the wall time of their work. */
static void bench_run(int n, const bench_ops *ops) {
  pthread_barrier_t ready, go, done;
  pthread_barrier_init(&ready, NULL, n + 1);
  pthread_barrier_init(&go, NULL, n + 1);
  pthread_barrier_init(&done, NULL, n + 1);
  pthread_t *ts = calloc(n, sizeof *ts);
  bench_arg *as = calloc(n, sizeof *as);
  for (int i = 0; i < n; i++) {
    as[i].thread.index = i;
    as[i].ops = ops;
    as[i].ready = &ready; as[i].go = &go; as[i].done = &done;
    pthread_create(&ts[i], NULL, bench_main, &as[i]);
  }
  pthread_barrier_wait(&ready);
  double t0 = now_ms();
  pthread_barrier_wait(&go);
  pthread_barrier_wait(&done);
  double t1 = now_ms();
  for (int i = 0; i < n; i++) pthread_join(ts[i], NULL);
  printf("%.0f\n", t1 - t0);
}

#endif
