#include "h25_adapter.h"
#include <string.h>
static int copy(char dst[H25_ID],const char *src) {
 if(!src||!src[0]||strlen(src)>=H25_ID) return 0;
 strcpy(dst,src); return 1;
}
h25_status h25_memory_stock(h25_store *s,const lss_memory *m,size_t i,
 const char *id,const char *key,double activation) {
 lss_mem_view v;
 if(!m||lss_memory_at(m,i,&v)!=LSS_MEM_OK||!v.active) return H25_ARG;
 h25_stock x={0};
 if(!copy(x.id,id)||!copy(x.key,key)||!copy(x.document,v.document_id)) return H25_ARG;
 x.revision=v.revision; x.start=v.observation.start; x.end=v.observation.end;
 x.activation=activation; return h25_add_stock(s,&x);
}
h25_status h25_exp_candidate(h25_store *s,const lss_exp_result *r,size_t i,
 const char *id,const char *doc,uint32_t rev,size_t depth,size_t max_depth) {
 const lss_exp_candidate *c=lss_exp_candidate_at(r,i);
 if(!c) return H25_ARG;
 h25_candidate x={0};
 if(!copy(x.id,id)||!copy(x.document,doc)||!copy(x.origin,c->origin)||
 !copy(x.op,c->operator_name)||!copy(x.destination,c->destination)) return H25_ARG;
 x.revision=rev; x.start=c->start; x.end=c->end; x.depth=depth;
 /* Historical score is not assumed to be a probability. This adapter uses
    the caller-facing bounded coupling score as a ranking score only. */
 x.score=c->coupling; x.evidence=c->origin_present&&c->destination_present&&c->operator_present;
 /* No automatic contradiction detector: require review before selection. */
 x.conflict=1;
 return h25_propose(s,&x,max_depth);
}
h25_status h25_atx_metrics(const lss_atx_unit *u,lss_atx_metrics *out) {
 if(!out) return H25_ARG;
 const lss_atx_metrics *p=lss_atx_get_metrics(u);
 if(!p) return H25_ARG;
 *out=*p; /* dominant_regime is borrowed from u */
 return H25_OK;
}

h25_status h25_atx_transform(const lss_atx_unit *u,size_t i,h25_transform_view *out) {
 if(!u||!out) return H25_ARG;
 const lss_atx_transform *t=lss_atx_transform_at(u,i);
 if(!t) return H25_NOT_FOUND;
 out->relation_index=t->relation_index;
 out->classification=t->classification;
 return H25_OK;
}
