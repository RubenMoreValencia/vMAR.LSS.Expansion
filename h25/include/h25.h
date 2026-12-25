#ifndef VMAR_LSS_H25_H
#define VMAR_LSS_H25_H
#include <stddef.h>
#include <stdint.h>
#define H25_ID 96
#define H25_CAP 256
typedef enum { H25_OK, H25_ARG, H25_FULL, H25_STATE, H25_DUP, H25_NOT_FOUND } h25_status;
typedef enum { H25_PROPOSED, H25_EVALUATED, H25_SELECTED, H25_DISCARDED,
 H25_PENDING, H25_CURATED, H25_INTEGRATED } h25_state;
typedef struct {
 char id[H25_ID], document[H25_ID], key[H25_ID];
 uint32_t revision;
 size_t start,end; /* original UTF-8 byte interval [start,end), caller verifies source */
 double activation, inflow, outflow, decay;
 uint64_t tick;
} h25_stock;
typedef struct {
 char id[H25_ID], document[H25_ID], origin[H25_ID], op[H25_ID], destination[H25_ID];
 uint32_t revision;
 size_t start,end,depth;
 double score;
 int evidence, conflict;
 h25_state state;
} h25_candidate;
typedef struct {
 uint64_t sequence;
 char id[H25_ID], actor[H25_ID], reason[H25_ID];
 h25_state from,to;
} h25_event;
typedef struct h25_store h25_store;
h25_status h25_create(h25_store **out);
void h25_free(h25_store *s);
/* IDs and strings must be nonempty and fit including NUL. */
h25_status h25_add_stock(h25_store *,const h25_stock *);
h25_status h25_step(h25_store *,const char *id,uint64_t next_tick,double inflow,double outflow,double decay);
const h25_stock *h25_stock_at(const h25_store *,size_t);
h25_status h25_propose(h25_store *,const h25_candidate *,size_t max_depth);
/* Review is explicit. Integration records a decision only; no dictionary writes. */
/* Explicit evidence/conflict review before selection or curation. */
h25_status h25_assess(h25_store *,const char *id,int evidence,int conflict,
                      const char *actor,const char *reason);
h25_status h25_transition(h25_store *,const char *id,h25_state to,const char *actor,const char *reason);
const h25_candidate *h25_candidate_at(const h25_store *,size_t);
const h25_event *h25_event_at(const h25_store *,size_t);
/* Directed matrix over caller-supplied unique node labels. Rows are origins.
   Entries sum scores of selected/curated/integrated candidates.
   Requires n*n writable doubles, and rejects unknown endpoints. */
h25_status h25_matrix(const h25_store *,const char *const *nodes,size_t n,double *matrix,size_t capacity);
/* Verify a caller-specified path in a single document revision, in textual order. */
h25_status h25_path(const h25_store *,const size_t *indices,size_t count,double *score_sum);
size_t h25_stock_count(const h25_store *);
size_t h25_candidate_count(const h25_store *);
size_t h25_event_count(const h25_store *);
#endif
