#ifndef VMAR_LSS_RELEVANCIA_H
#define VMAR_LSS_RELEVANCIA_H
#include <stddef.h>
#include <stdint.h>
#include "vmar_lss_expansion/expansion.h"
#ifdef __cplusplus
extern "C" {
#endif
#define LSS_REL_DIM 4
#define LSS_REL_SCHEMA "lss.relevancia.relacional.v1"
#define LSS_REL_MAX_TRAIN 512
typedef enum { LSS_REL_OK=0,LSS_REL_ARGUMENT=1,LSS_REL_DATA=2,
 LSS_REL_MEMORY=3,LSS_REL_MODEL=4,LSS_REL_SPLIT=5 } lss_rel_status;
typedef enum { LSS_REL_RULE=0,LSS_REL_PROTO=1,LSS_REL_MLP=2 } lss_rel_method;
typedef enum { LSS_REL_ABSTAIN=0,LSS_REL_RELEVANT=1,LSS_REL_IRRELEVANT=2 } lss_rel_decision;
/* f: evidence coverage, query alignment, contextual agreement, scope support.
   All in [0,1]. Offsets are UTF-8 byte offsets in the identified document.
   Strings are borrowed for the duration of the call. */
typedef struct {
 const char *id,*document;
 size_t start,end;
 int evidence,scope_ok,conflict;
 double f[LSS_REL_DIM];
} lss_rel_item;
typedef struct {lss_rel_item item; uint32_t label;} lss_rel_labeled;
typedef struct {double score; lss_rel_decision decision; const char *reason;} lss_rel_result;
typedef struct lss_rel_model lss_rel_model;
/* Adapt an H08 candidate using explicit context supplied by the caller.
   question_terms counts distinct content terms in the question. agreement and
   scope_strength are external observations in [0,1]; scope/conflict must come
   from the caller's H15/H16 assessment. No automatic semantic equivalence.
   source is the exact UTF-8 text analyzed; id and document remain borrowed. */
lss_rel_status lss_rel_from_candidate(const lss_exp_candidate *,const char *source,
 const char *id,const char *document,size_t question_terms,double agreement,
 double scope_strength,int scope_ok,int conflict,lss_rel_item *);
/* Binary labels 0=irrelevant, 1=relevant. Train only on annotated training
   documents. Model owns its state, never updates source dictionaries. */
lss_rel_status lss_rel_fit(const lss_rel_labeled *,size_t,uint64_t,lss_rel_model **);
void lss_rel_free(lss_rel_model *);
lss_rel_status lss_rel_predict(const lss_rel_model *,lss_rel_method,
                               const lss_rel_item *,lss_rel_result *);
lss_rel_status lss_rel_rule(const lss_rel_item *,lss_rel_result *);
#ifdef __cplusplus
}
#endif
#endif
