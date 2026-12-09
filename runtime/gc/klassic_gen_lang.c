/* Language builtins for canonical emitter output: thread launches, sleep,
 * assert and the argument count. Threads are runtime-owned mutators started
 * through kg_thread_start; the bootstrap mutator joins them before shutdown. */
#include "klassic_gen_lang.h"
#include <errno.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

static int64_t kg_lang_argc;
static pthread_mutex_t kg_lang_lock = PTHREAD_MUTEX_INITIALIZER;
static KgMutatorThread **kg_lang_threads;
static size_t kg_lang_thread_count, kg_lang_thread_capacity;

static _Noreturn void kg_lang_fail(const char *message, const char *prefix, uint64_t length) {
    kg_native_enter();
    if (prefix && length) fwrite(prefix, 1, (size_t)length, stderr);
    else fputs("klassic: ", stderr);
    fprintf(stderr, "%s\n", message);
    fflush(stderr);
    _Exit(EXIT_FAILURE);
}
void kg_lang_set_args(int argc) { kg_lang_argc = argc > 0 ? argc - 1 : 0; }
int64_t kg_lang_arg_count(void) { return kg_lang_argc; }
void kg_lang_spawn(KgManagedCallback body, const RootCell *environment) {
    KgMutatorThread *thread = kg_thread_start(body, environment, NULL);
    if (!thread) kg_lang_fail("thread start after shutdown", NULL, 0);
    pthread_mutex_lock(&kg_lang_lock);
    if (kg_lang_thread_count == kg_lang_thread_capacity) {
        size_t capacity = kg_lang_thread_capacity ? kg_lang_thread_capacity * 2 : 8;
        KgMutatorThread **grown = realloc(kg_lang_threads, capacity * sizeof *grown);
        if (!grown) {
            pthread_mutex_unlock(&kg_lang_lock);
            kg_lang_fail("out of thread handles", NULL, 0);
        }
        kg_lang_threads = grown;
        kg_lang_thread_capacity = capacity;
    }
    kg_lang_threads[kg_lang_thread_count++] = thread;
    pthread_mutex_unlock(&kg_lang_lock);
}
void kg_lang_join_threads(void) {
    for (;;) {
        pthread_mutex_lock(&kg_lang_lock);
        if (!kg_lang_thread_count) {
            free(kg_lang_threads);
            kg_lang_threads = NULL;
            kg_lang_thread_capacity = 0;
            pthread_mutex_unlock(&kg_lang_lock);
            return;
        }
        KgMutatorThread *thread = kg_lang_threads[--kg_lang_thread_count];
        pthread_mutex_unlock(&kg_lang_lock);
        (void)kg_thread_join(thread);
    }
}
void kg_lang_sleep_ms(int64_t milliseconds, const char *prefix, uint64_t length) {
    if (milliseconds < 0) kg_lang_fail("sleep expects a non-negative integer index", prefix, length);
    kg_native_enter();
    struct timespec rest = {(time_t)(milliseconds / 1000), (long)(milliseconds % 1000) * 1000000L};
    while (nanosleep(&rest, &rest) == -1 && errno == EINTR) {}
    kg_native_exit();
}
void kg_lang_assert(int64_t ok, const char *prefix, uint64_t length) {
    if (!ok) kg_lang_fail("assertion failed", prefix, length);
}
