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
#include <string.h>
#include <unistd.h>

typedef void (*canto_canon_fn_t)(void *env, long lo, long hi);
typedef void (*canto_voice_fn_t)(void *env);
typedef void (*canto_dswp_prod_fn_t)(void *env, void *q);
typedef void (*canto_dswp_cons_fn_t)(void *env, void *items, long count, long vid);

#define CANTO_MAX_VOICES 64
#define CANTO_DSWP_SLOTS 64
#define CANTO_DSWP_BATCH 64

typedef struct {
    unsigned char       *buf;        /* CANTO_DSWP_SLOTS * CANTO_DSWP_BATCH * item_size */
    long                 counts[CANTO_DSWP_SLOTS];
    long                 item_size;
    int                  head;
    int                  tail;
    int                  used;
    int                  done;
    unsigned char       *cur_batch;  /* producer-private staging batch */
    long                 cur_count;
    int                  inline_mode;
    canto_dswp_cons_fn_t cons_fn;
    void                *env;
    pthread_mutex_t      mtx;
    pthread_cond_t       not_empty;
    pthread_cond_t       not_full;
} canto_dswp_queue_t;

typedef struct {
    int                   kind; /* 0 = canon, 1 = fugue, 2 = dswp */
    canto_canon_fn_t      canon_fn;
    canto_voice_fn_t     *fugue_fns;
    canto_dswp_cons_fn_t  dswp_cons_fn;
    canto_dswp_queue_t   *dswp_q;
    void                 *env;
    long                  total;
    int                   active_voices;
} canto_job_t;

static pthread_t        g_workers[CANTO_MAX_VOICES];
static int              g_pool_voices = 1;
static pthread_once_t   g_pool_once = PTHREAD_ONCE_INIT;
static pthread_once_t   g_atfork_once = PTHREAD_ONCE_INIT;

static pthread_mutex_t  g_job_mtx = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t   g_job_cv  = PTHREAD_COND_INITIALIZER;
static pthread_mutex_t  g_dispatch_mtx = PTHREAD_MUTEX_INITIALIZER;

static canto_job_t      g_job;
static uint64_t         g_epoch = 0;
static atomic_int       g_pending = 0;
static pthread_mutex_t  g_done_mtx = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t   g_done_cv  = PTHREAD_COND_INITIALIZER;

static void dswp_consume_loop(canto_dswp_queue_t *q, canto_dswp_cons_fn_t cons_fn, void *env, int vid) {
    long batch_bytes = CANTO_DSWP_BATCH * q->item_size;
    unsigned char stack_buf[CANTO_DSWP_BATCH * 64];
    unsigned char *local = (batch_bytes <= (long)sizeof(stack_buf))
                               ? stack_buf
                               : (unsigned char *)malloc((size_t)batch_bytes);
    for (;;) {
        long count = 0;
        pthread_mutex_lock(&q->mtx);
        while (q->used == 0 && !q->done) {
            pthread_cond_wait(&q->not_empty, &q->mtx);
        }
        if (q->used == 0 && q->done) {
            pthread_mutex_unlock(&q->mtx);
            break;
        }
        int slot = q->head;
        count = q->counts[slot];
        unsigned char *slot_ptr = q->buf + (size_t)slot * (size_t)batch_bytes;
        if (local) {
            memcpy(local, slot_ptr, (size_t)(count * q->item_size));
            q->head = (slot + 1) % CANTO_DSWP_SLOTS;
            q->used--;
            pthread_cond_signal(&q->not_full);
            pthread_mutex_unlock(&q->mtx);

            if (count > 0) {
                cons_fn(env, local, count, (long)vid);
            }
        } else {
            /* OOM fallback: consume in-place under lock so the producer can never deadlock. */
            if (count > 0) {
                cons_fn(env, slot_ptr, count, (long)vid);
            }
            q->head = (slot + 1) % CANTO_DSWP_SLOTS;
            q->used--;
            pthread_cond_signal(&q->not_full);
            pthread_mutex_unlock(&q->mtx);
        }
    }
    if (local && local != stack_buf) {
        free(local);
    }
}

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
    } else if (job->kind == 1) {
        if ((long)vid < job->total && job->fugue_fns[vid]) {
            job->fugue_fns[vid](job->env);
        }
    } else if (job->kind == 2) {
        if (job->dswp_q && job->dswp_cons_fn) {
            dswp_consume_loop(job->dswp_q, job->dswp_cons_fn, job->env, vid);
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

static void reset_pool_after_fork(void) {
    g_pool_once = (pthread_once_t)PTHREAD_ONCE_INIT;
    g_pool_voices = 1;
    g_epoch = 0;
    atomic_store_explicit(&g_pending, 0, memory_order_relaxed);
    pthread_mutex_init(&g_job_mtx, NULL);
    pthread_cond_init(&g_job_cv, NULL);
    pthread_mutex_init(&g_dispatch_mtx, NULL);
    pthread_mutex_init(&g_done_mtx, NULL);
    pthread_cond_init(&g_done_cv, NULL);
}

static void register_atfork(void) {
    pthread_atfork(NULL, NULL, reset_pool_after_fork);
}

static void init_pool(void) {
    pthread_once(&g_atfork_once, register_atfork);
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
    int created = 1;
    for (int i = 1; i < n; i++) {
        if (pthread_create(&g_workers[i], NULL, worker_main, (void *)(intptr_t)i) != 0) {
            break;
        }
        pthread_detach(g_workers[i]);
        created++;
    }
    g_pool_voices = created;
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
    memset(&job, 0, sizeof(job));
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
    memset(&job, 0, sizeof(job));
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

static void dswp_flush_batch(canto_dswp_queue_t *q) {
    if (q->cur_count <= 0) return;
    if (q->inline_mode) {
        q->cons_fn(q->env, q->cur_batch, q->cur_count, 0);
        q->cur_count = 0;
        return;
    }
    long batch_bytes = CANTO_DSWP_BATCH * q->item_size;
    pthread_mutex_lock(&q->mtx);
    while (q->used == CANTO_DSWP_SLOTS) {
        pthread_cond_wait(&q->not_full, &q->mtx);
    }
    int slot = q->tail;
    memcpy(q->buf + (size_t)slot * (size_t)batch_bytes,
           q->cur_batch,
           (size_t)(q->cur_count * q->item_size));
    q->counts[slot] = q->cur_count;
    q->tail = (slot + 1) % CANTO_DSWP_SLOTS;
    q->used++;
    pthread_cond_signal(&q->not_empty);
    pthread_mutex_unlock(&q->mtx);
    q->cur_count = 0;
}

void __canto_dswp_push(void *q_raw, const void *item) {
    canto_dswp_queue_t *q = (canto_dswp_queue_t *)q_raw;
    memcpy(q->cur_batch + (size_t)(q->cur_count * q->item_size), item, (size_t)q->item_size);
    q->cur_count++;
    if (q->cur_count == CANTO_DSWP_BATCH) {
        dswp_flush_batch(q);
    }
}

void __canto_dswp_run(canto_dswp_prod_fn_t prod_fn,
                      canto_dswp_cons_fn_t cons_fn,
                      void *env,
                      long item_size,
                      long parallel_consumer) {
    if (!prod_fn || !cons_fn || item_size <= 0) return;
    pthread_once(&g_pool_once, init_pool);

    canto_dswp_queue_t q;
    memset(&q, 0, sizeof(q));
    q.item_size = item_size;
    q.cons_fn = cons_fn;
    q.env = env;

    long batch_bytes = CANTO_DSWP_BATCH * item_size;
    unsigned char cur_stack[CANTO_DSWP_BATCH * 64];
    q.cur_batch = (batch_bytes <= (long)sizeof(cur_stack))
                      ? cur_stack
                      : (unsigned char *)malloc((size_t)batch_bytes);
    if (!q.cur_batch) return;

    int can_parallel = (g_pool_voices > 1) && (pthread_mutex_trylock(&g_dispatch_mtx) == 0);
    if (!can_parallel) {
        q.inline_mode = 1;
        prod_fn(env, &q);
        dswp_flush_batch(&q);
        if (q.cur_batch != cur_stack) free(q.cur_batch);
        return;
    }

    q.buf = (unsigned char *)malloc((size_t)(CANTO_DSWP_SLOTS * batch_bytes));
    if (!q.buf) {
        pthread_mutex_unlock(&g_dispatch_mtx);
        q.inline_mode = 1;
        prod_fn(env, &q);
        dswp_flush_batch(&q);
        if (q.cur_batch != cur_stack) free(q.cur_batch);
        return;
    }
    pthread_mutex_init(&q.mtx, NULL);
    pthread_cond_init(&q.not_empty, NULL);
    pthread_cond_init(&q.not_full, NULL);

    int active = parallel_consumer ? g_pool_voices : 2;
    if (active > g_pool_voices) active = g_pool_voices;

    canto_job_t job;
    memset(&job, 0, sizeof(job));
    job.kind = 2;
    job.dswp_cons_fn = cons_fn;
    job.dswp_q = &q;
    job.env = env;
    job.active_voices = active;

    atomic_store_explicit(&g_pending, active - 1, memory_order_release);
    pthread_mutex_lock(&g_job_mtx);
    g_job = job;
    g_epoch++;
    pthread_cond_broadcast(&g_job_cv);
    pthread_mutex_unlock(&g_job_mtx);

    /* Voice 0 (main thread) runs the sequential Producer spine */
    prod_fn(env, &q);
    dswp_flush_batch(&q);

    pthread_mutex_lock(&q.mtx);
    q.done = 1;
    pthread_cond_broadcast(&q.not_empty);
    pthread_mutex_unlock(&q.mtx);

    /* In PS-DSWP mode, Voice 0 helps drain any remaining queued batches */
    if (parallel_consumer) {
        dswp_consume_loop(&q, cons_fn, env, 0);
    }

    if (atomic_load_explicit(&g_pending, memory_order_acquire) > 0) {
        pthread_mutex_lock(&g_done_mtx);
        while (atomic_load_explicit(&g_pending, memory_order_acquire) > 0) {
            pthread_cond_wait(&g_done_cv, &g_done_mtx);
        }
        pthread_mutex_unlock(&g_done_mtx);
    }

    pthread_mutex_destroy(&q.mtx);
    pthread_cond_destroy(&q.not_empty);
    pthread_cond_destroy(&q.not_full);
    free(q.buf);
    if (q.cur_batch != cur_stack) free(q.cur_batch);
    pthread_mutex_unlock(&g_dispatch_mtx);
}
