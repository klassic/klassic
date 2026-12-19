/* Immutable UTF-8 strings in canonical RAW_BYTES objects. Only stable rooted
 * handles cross these calls; no managed payload pointer is returned. */
#ifndef KLASSIC_GEN_STRING_H
#define KLASSIC_GEN_STRING_H
#include "klassic_gen_runtime.h"
#include <stdbool.h>
/* Internal string construction: read immutable bytes or write a private
 * string through one bounded guard. Only the native buffer escapes it. */
#define KG_STRING_COPY_BYTES 4096u
void kg_string_copy_raw_chunk(const RootCell *,uint64_t,void *,uint64_t,bool);
void kg_string_from_utf8(const unsigned char *,uint64_t,RootCell *);
void kg_string_concat(const RootCell *,const RootCell *,RootCell *);
uint64_t kg_string_length(const RootCell *);
int64_t kg_string_compare(const RootCell *,const RootCell *);
void kg_string_println(const RootCell *);
void kg_args_install(int,char **);
void kg_args_into(RootCell *);
uint64_t kg_args_size(const RootCell *);
#endif
