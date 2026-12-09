/* Language builtins shared by canonical C and LLVM emitter output. */
#ifndef KLASSIC_GEN_LANG_H
#define KLASSIC_GEN_LANG_H
#include <stdint.h>
#include "klassic_gen_thread.h"
#ifdef __cplusplus
extern "C" {
#endif
/* Record the process arguments before the first statement runs. */
void kg_lang_set_args(int argc);
/* CommandLine#args() length: arguments after the program name. */
int64_t kg_lang_arg_count(void);
/* Launch a managed OS mutator; `main` joins every launch before shutdown. */
void kg_lang_spawn(KgManagedCallback body, const RootCell *environment);
void kg_lang_join_threads(void);
/* Prefix is immutable native diagnostic bytes for the call site. */
void kg_lang_sleep_ms(int64_t milliseconds, const char *prefix, uint64_t length);
void kg_lang_assert(int64_t ok, const char *prefix, uint64_t length);
#ifdef __cplusplus
}
#endif
#endif
