#ifndef VMAR_LSS_CURACION_H
#define VMAR_LSS_CURACION_H
#include "vmar_lss_expansion/relevancia.h"
#ifdef __cplusplus
extern "C" {
#endif
#define LSS_CUR_MAX_ITEMS 256
#define LSS_CUR_MAX_EVENTS 2048
#define LSS_CUR_TEXT 96
typedef enum { LSS_CUR_OK=0,LSS_CUR_ARGUMENT=1,LSS_CUR_DATA=2,LSS_CUR_CAPACITY=3,
 LSS_CUR_STALE=4,LSS_CUR_STATE=5,LSS_CUR_MEMORY=6 } lss_cur_status;
typedef enum { LSS_CUR_PENDING=0,LSS_CUR_RESERVED=1,LSS_CUR_ACCEPTED=2,
 LSS_CUR_REJECTED=3,LSS_CUR_DEFERRED=4 } lss_cur_state;
typedef enum { LSS_CUR_ACTIVE=0,LSS_CUR_FIFO=1 } lss_cur_policy;
typedef enum { LSS_CUR_SELECT=0,LSS_CUR_REVIEW=1,LSS_CUR_REOPEN=2 } lss_cur_kind;
/* All strings and features are copied. Source revision identifies the exact
   document version. Costs are integer annotation units, declared by caller. */
typedef struct {
 const char *id,*document,*model,*partition; /* only "acquisition" is allowed */
 uint64_t source_revision;
 size_t start,end;
 int evidence,scope_ok,conflict;
 double score,f[LSS_REL_DIM];
 uint32_t estimated_cost;
} lss_cur_item;
typedef struct {
 size_t sequence;
 char id[LSS_CUR_TEXT],document[LSS_CUR_TEXT],model[LSS_CUR_TEXT];
 uint64_t source_revision,revision,actual_cost;
 size_t start,end;
 uint32_t estimated_cost;
 lss_cur_kind kind;
 lss_cur_state state;
 int label; /* -1 until accepted; 0/1 are human labels */
 double uncertainty,diversity,priority;
 char actor[LSS_CUR_TEXT],reason[LSS_CUR_TEXT];
} lss_cur_event;
typedef struct lss_cur_queue lss_cur_queue;
lss_cur_status lss_cur_create(const lss_cur_item *,size_t,lss_cur_queue **);
void lss_cur_free(lss_cur_queue *);
/* Selects affordable items, reserves them and appends events. Costs are
   estimated units. Each call has an independent budget. FIFO uses input order.
   ACTIVE ranks by (0.7*uncertainty+0.3*diversity)/cost, ties by id. */
lss_cur_status lss_cur_select(lss_cur_queue *,lss_cur_policy,uint64_t budget,
                               size_t limit,size_t *selected,uint64_t *spent);
/* Human decision requires the current revision of a reserved item. Actual
   costs are recorded separately from estimates. Rejected/deferred labels=-1. */
lss_cur_status lss_cur_review(lss_cur_queue *,const char *id,uint64_t revision,
 lss_cur_state decision,int label,uint64_t actual_cost,const char *actor,const char *reason);
lss_cur_status lss_cur_reopen(lss_cur_queue *,const char *id,uint64_t revision,
                              const char *actor,const char *reason);
size_t lss_cur_event_count(const lss_cur_queue *);
const lss_cur_event *lss_cur_event_at(const lss_cur_queue *,size_t);
/* Exports only currently accepted human labels. Strings borrow queue storage.
   With out=NULL, returns required count in needed. No partial output on error. */
lss_cur_status lss_cur_export(const lss_cur_queue *,lss_rel_labeled *out,size_t capacity,size_t *needed);
#ifdef __cplusplus
}
#endif
#endif
