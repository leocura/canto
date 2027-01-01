/*
 * CANTO Phase B Multi-Core Polyphony Runtime (Canon & Fugue)
 * Persistent pthread worker pool with deterministic chunk partitioning
 * and barline (cadence) synchronization. Linked only when a TU uses
 * `#pragma canto canon` or `#pragma canto fugue`.
 */
#define _POSIX_C_SOURCE 200809L
#include <pthread.h>
#include <stdatomic.h>
#include <stdlib.h>
#include <stdint.h>
#include <unistd.h>

typedef void (*canto_canon_fn_t)(void *env, long lo, long hi);
typedef void (*canto_voice_fn_t)(void *env);

#define CANTO_MAX_VOICES 64

typedef struct {
    int              kind; /* 0 = canon, 1 = fugue */
    canto_canon_fn_t canon_fn;
    canto_voice_fn_t *fugue_fns;
    void            *env;
    long             total;
    int              active_voices;
} canto_job_t;

static pthread_t        g_workers[CANTO_MAX_VOICES];
static int              g_pool_voices = 1;
static pthread_once_t   g_pool_once = PTHREAD_ONCE_INIT;

static pthread_mutex_t  g_job_mtx = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t   g_job_cv  = PTHREAD_COND_INITIALIZER;
static pthread_mutex_t  g_dispatch_mtx = PTHREAD_MUTEX_INITIALIZER;

static canto_job_t      g_job;
static uint64_t         g_epoch = 0;
static atomic_int       g_pending = 0;
static pthread_mutex_t  g_done_mtx = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t   g_done_cv  = PTHREAD_COND_INITIALIZER;

static void run_voice_slice(const canto_job_t *job, int vid) {
    if (job->kind == 0) {
        long n = job->total;
        long p = (long)job->active_voices;
        long base = n / p;
        long rem  = n % p;
        long lo   = (long)vid * base + ((long)vid < rem ? (long)vid : rem);
        long hi   = lo + base + ((long)vid < rem ? 1 : 0);
        if (lo < hi) {
            job->canon_fn(job->env, lo, hi);
        }
    } else {
        if ((long)vid < job->total && job->fugue_fns[vid]) {
            job->fugue_fns[vid](job->env);
        }
    }
}

static void *worker_main(void *arg) {
    int vid = (int)(intptr_t)arg;
    uint64_t seen_epoch = 0;
    for (;;) {
        canto_job_t local_job;
        pthread_mutex_lock(&g_job_mtx);
        while (g_epoch == seen_epoch) {
            pthread_cond_wait(&g_job_cv, &g_job_mtx);
        }
        seen_epoch = g_epoch;
        local_job = g_job;
        pthread_mutex_unlock(&g_job_mtx);

        if (vid < local_job.active_voices) {
            run_voice_slice(&local_job, vid);
            if (atomic_fetch_sub_explicit(&g_pending, 1, memory_order_acq_rel) == 1) {
                pthread_mutex_lock(&g_done_mtx);
                pthread_cond_signal(&g_done_cv);
                pthread_mutex_unlock(&g_done_mtx);
            }
        }
    }
    return NULL;
}

static void init_pool(void) {
    int n = 0;
    const char *env_v = getenv("CANTO_VOICES");
    if (env_v && env_v[0]) {
        n = atoi(env_v);
    }
    if (n <= 0) {
        long online = sysconf(_SC_NPROCESSORS_ONLN);
        n = (online > 0) ? (int)online : 1;
    }
    if (n < 1) n = 1;
    if (n > CANTO_MAX_VOICES) n = CANTO_MAX_VOICES;
    g_pool_voices = n;
    for (int i = 1; i < g_pool_voices; i++) {
        pthread_create(&g_workers[i], NULL, worker_main, (void *)(intptr_t)i);
    }
}

void __canto_canon_run(canto_canon_fn_t fn, void *env, long total, long min_grain) {
    if (!fn || total <= 0) return;
    pthread_once(&g_pool_once, init_pool);
    if (min_grain < 2) min_grain = 2;
    if (g_pool_voices <= 1 || total < min_grain) {
        fn(env, 0, total);
        return;
    }
    int active = (total < (long)g_pool_voices) ? (int)total : g_pool_voices;
    if (active <= 1) {
        fn(env, 0, total);
        return;
    }

    /* Nested parallel dispatch guard: run sequentially if pool is already busy */
    if (pthread_mutex_trylock(&g_dispatch_mtx) != 0) {
        fn(env, 0, total);
        return;
    }
    canto_job_t job;
    job.kind = 0;
    job.canon_fn = fn;
    job.fugue_fns = NULL;
    job.env = env;
    job.total = total;
    job.active_voices = active;

    atomic_store_explicit(&g_pending, active - 1, memory_order_release);
    pthread_mutex_lock(&g_job_mtx);
    g_job = job;
    g_epoch++;
    pthread_cond_broadcast(&g_job_cv);
    pthread_mutex_unlock(&g_job_mtx);

    /* Main thread plays Voice 0 (Subject) */
    run_voice_slice(&job, 0);

    /* Closing cadence: wait for all other voices to finish */
    if (atomic_load_explicit(&g_pending, memory_order_acquire) > 0) {
        pthread_mutex_lock(&g_done_mtx);
        while (atomic_load_explicit(&g_pending, memory_order_acquire) > 0) {
            pthread_cond_wait(&g_done_cv, &g_done_mtx);
        }
        pthread_mutex_unlock(&g_done_mtx);
    }
    pthread_mutex_unlock(&g_dispatch_mtx);
}

void __canto_fugue_run(canto_voice_fn_t *fns, void *env, long count) {
    if (!fns || count <= 0) return;
    pthread_once(&g_pool_once, init_pool);
    if (g_pool_voices <= 1 || count == 1) {
        for (long i = 0; i < count; i++) {
            if (fns[i]) fns[i](env);
        }
        return;
    }
    int active = (count < (long)g_pool_voices) ? (int)count : g_pool_voices;
    if (pthread_mutex_trylock(&g_dispatch_mtx) != 0) {
        for (long i = 0; i < count; i++) {
            if (fns[i]) fns[i](env);
        }
        return;
    }
    canto_job_t job;
    job.kind = 1;
    job.canon_fn = NULL;
    job.fugue_fns = fns;
    job.env = env;
    job.total = count;
    job.active_voices = active;

    atomic_store_explicit(&g_pending, active - 1, memory_order_release);
    pthread_mutex_lock(&g_job_mtx);
    g_job = job;
    g_epoch++;
    pthread_cond_broadcast(&g_job_cv);
    pthread_mutex_unlock(&g_job_mtx);

    /* Voice 0 on main thread, plus any overflow voices if count > pool */
    run_voice_slice(&job, 0);
    for (long i = (long)active; i < count; i++) {
        if (fns[i]) fns[i](env);
    }

    if (atomic_load_explicit(&g_pending, memory_order_acquire) > 0) {
        pthread_mutex_lock(&g_done_mtx);
        while (atomic_load_explicit(&g_pending, memory_order_acquire) > 0) {
            pthread_cond_wait(&g_done_cv, &g_done_mtx);
        }
        pthread_mutex_unlock(&g_done_mtx);
    }
    pthread_mutex_unlock(&g_dispatch_mtx);
}
