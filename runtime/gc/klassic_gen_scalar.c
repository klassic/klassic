#ifndef _WIN32
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif
#endif
#include "klassic_gen_scalar.h"
#include "klassic_gen_runtime.h"
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#ifdef _WIN32
#include <windows.h>
#else
#include <errno.h>
#include <time.h>
#endif
/* Language errors are diagnosed before any undefined signed operation. The
 * generated program is initialized, guard-free and retains all managed inputs
 * in roots. Publish its actual Native boundary before diagnostic I/O. This is
 * fail-stop language termination, not a successful GC disposal receipt. */
static _Noreturn void kg_language_error(const char *message,const char *prefix,uint64_t length){
    kg_native_enter();
    if(prefix&&length)fwrite(prefix,1,(size_t)length,stderr);else fputs("klassic: ",stderr);
    fprintf(stderr,"%s\n",message);fflush(stderr);_Exit(EXIT_FAILURE);
}
void kg_assert_at(int64_t condition,const char *prefix,uint64_t length){
    if(!condition)kg_language_error("assertion failed",prefix,length);
}
void kg_sleep_at(int64_t millis,const char *prefix,uint64_t length){
    if(millis<0)kg_language_error("sleep expects a non-negative integer index",prefix,length);
    kg_native_enter();
#ifdef _WIN32
    while(millis>UINT32_MAX-1){Sleep(UINT32_MAX-1);millis-=UINT32_MAX-1;}
    Sleep((DWORD)millis);
#else
    struct timespec remaining={(time_t)(millis/1000),(long)(millis%1000)*1000000L};
    int status;
    do{status=nanosleep(&remaining,&remaining);}while(status&&errno==EINTR);
#endif
    kg_native_exit();
#ifndef _WIN32
    if(status)kg_language_error("sleep failed",prefix,length);
#endif
}
void kg_match_fail_at(const char *prefix,uint64_t length){
    kg_language_error("no `match` arm matched the value",prefix,length);
}
int64_t kg_i64_add_at(int64_t a,int64_t b,const char *prefix,uint64_t length){
    if((b>0&&a>INT64_MAX-b)||(b<0&&a<INT64_MIN-b))kg_language_error("integer overflow",prefix,length);
    return a+b;
}
int64_t kg_i64_sub_at(int64_t a,int64_t b,const char *prefix,uint64_t length){
    if((b>0&&a<INT64_MIN+b)||(b<0&&a>INT64_MAX+b))kg_language_error("integer overflow",prefix,length);
    return a-b;
}
int64_t kg_i64_mul_at(int64_t a,int64_t b,const char *prefix,uint64_t length){
    if(!a||!b)return 0;
    if((a==-1&&b==INT64_MIN)||(b==-1&&a==INT64_MIN))kg_language_error("integer overflow",prefix,length);
    if(a>0){if((b>0&&a>INT64_MAX/b)||(b<0&&b<INT64_MIN/a))kg_language_error("integer overflow",prefix,length);}
    else if((b>0&&a<INT64_MIN/b)||(b<0&&a<INT64_MAX/b))kg_language_error("integer overflow",prefix,length);
    return a*b;
}
int64_t kg_i64_div_at(int64_t a,int64_t b,const char *prefix,uint64_t length){
    if(!b)kg_language_error("division by zero",prefix,length);
    if(a==INT64_MIN&&b==-1)kg_language_error("integer overflow",prefix,length);
    return a/b;
}
int64_t kg_i64_neg_at(int64_t a,const char *prefix,uint64_t length){
    if(a==INT64_MIN)kg_language_error("integer overflow in unary negation",prefix,length);return -a;
}

int64_t kg_i64_add(int64_t a,int64_t b){return kg_i64_add_at(a,b,NULL,0);}

int64_t kg_i64_sub(int64_t a,int64_t b){return kg_i64_sub_at(a,b,NULL,0);}

int64_t kg_i64_mul(int64_t a,int64_t b){return kg_i64_mul_at(a,b,NULL,0);}

int64_t kg_i64_div(int64_t a,int64_t b){return kg_i64_div_at(a,b,NULL,0);}
int64_t kg_i64_neg(int64_t a){return kg_i64_neg_at(a,NULL,0);}
