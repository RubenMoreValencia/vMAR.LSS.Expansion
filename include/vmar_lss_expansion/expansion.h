#ifndef VMAR_LSS_EXPANSION_H
#define VMAR_LSS_EXPANSION_H
#include "vmar_lss_adtr_textual/adtr_textual.h"
#ifdef __cplusplus
extern "C" {
#endif
#define LSS_EXP_VERSION "0.1.0-h08"
typedef enum {LSS_EXP_OK=0,LSS_EXP_ARGUMENT=1,LSS_EXP_UTF8=2,LSS_EXP_MEMORY=3} lss_exp_status;
typedef enum {LSS_EXP_VALIDATED,LSS_EXP_REVIEW,LSS_EXP_REJECTED} lss_exp_validation;
typedef struct {
 const char *term,*category;size_t frequency;int recognized,weak;
} lss_exp_term;
typedef struct {
 const char *raw_origin,*raw_destination,*origin,*operator_name,*destination,*type,*quality;
 size_t sentence,start,end,focus_count,coverage;
 double relevance,weight,coupling;
 int origin_present,destination_present,operator_present,selected; /* 1 core, 2 support */
 lss_exp_validation validation;
} lss_exp_candidate;
typedef struct {const char *operator_name,*type;size_t evidence_count;int locally_validated;} lss_exp_rule;
/* Rule template is X operator Y. Rules remain proposals. */
 
typedef struct lss_exp_engine lss_exp_engine;
typedef struct lss_exp_result lss_exp_result;
/* Bundle is copied into the engine vocabulary; NULL uses the R base vocabulary. */
lss_exp_status lss_exp_create(const lss_es_bundle *,lss_exp_engine **);
void lss_exp_free(lss_exp_engine *);
/* Optional approved pipeline context is observational only. Result owns strings.
   Selection is exploratory and never updates a dictionary. */
lss_exp_status lss_exp_analyze(const lss_exp_engine *,const char *source,const char *question,
 const lss_pln_analysis *,const lss_atx_unit *,lss_exp_result **);
void lss_exp_result_free(lss_exp_result *);
size_t lss_exp_rule_count(const lss_exp_result *);
const lss_exp_rule *lss_exp_rule_at(const lss_exp_result *,size_t);
size_t lss_exp_term_count(const lss_exp_result *);
const lss_exp_term *lss_exp_term_at(const lss_exp_result *,size_t);
size_t lss_exp_candidate_count(const lss_exp_result *);
const lss_exp_candidate *lss_exp_candidate_at(const lss_exp_result *,size_t);
typedef enum {LSS_EXP_PENDING,LSS_EXP_ACCEPT,LSS_EXP_DECLINE} lss_exp_review_state;
typedef struct {lss_exp_review_state state;const char *reviewer,*reason;} lss_exp_review_record;
/* Explicit local review only. No dictionary or source files are modified.
   Reviewer and reason are copied; borrowed records last until next review or free. */
lss_exp_status lss_exp_review(lss_exp_result *,size_t,lss_exp_review_state,const char *reviewer,const char *reason);
const lss_exp_review_record *lss_exp_review_at(const lss_exp_result *,size_t);
size_t lss_exp_pipeline_transformations(const lss_exp_result *);
#ifdef __cplusplus
}
#endif
#endif
