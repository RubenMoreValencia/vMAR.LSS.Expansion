#include "h25.h"
#include <stdlib.h>
#include <string.h>
#include <math.h>
struct h25_store {
 h25_stock stocks[H25_CAP];
 h25_candidate candidates[H25_CAP];
 h25_event events[H25_CAP*8];
 size_t ns,nc,ne;
};
static int valid(const char *s) {
 if(!s || !*s) return 0;
 for(size_t i=0;i<H25_ID;i++) if(!s[i]) return 1;
 return 0;
}
static int field(const char s[H25_ID]) { return memchr(s,0,H25_ID)!=NULL && s[0]!=0; }
static int unit(double x) { return isfinite(x) && x>=0 && x<=1; }
static int nonneg(double x) { return isfinite(x) && x>=0; }
h25_status h25_create(h25_store **out) {
 if(!out) return H25_ARG;
 *out=calloc(1,sizeof(h25_store)); return *out?H25_OK:H25_FULL;
}
void h25_free(h25_store *s) { free(s); }
size_t h25_stock_count(const h25_store *s){return s?s->ns:0;}
size_t h25_candidate_count(const h25_store *s){return s?s->nc:0;}
size_t h25_event_count(const h25_store *s){return s?s->ne:0;}
const h25_stock *h25_stock_at(const h25_store *s,size_t i){return s&&i<s->ns?&s->stocks[i]:NULL;}
const h25_candidate *h25_candidate_at(const h25_store *s,size_t i){return s&&i<s->nc?&s->candidates[i]:NULL;}
const h25_event *h25_event_at(const h25_store *s,size_t i){return s&&i<s->ne?&s->events[i]:NULL;}
h25_status h25_add_stock(h25_store *s,const h25_stock *v) {
 if(!s||!v||!field(v->id)||!field(v->document)||!field(v->key)||!v->revision||
 v->start>=v->end||!nonneg(v->activation)||!nonneg(v->inflow)||!nonneg(v->outflow)||!unit(v->decay)) return H25_ARG;
 for(size_t i=0;i<s->ns;i++) if(!strcmp(s->stocks[i].id,v->id)) return H25_DUP;
 if(s->ns==H25_CAP) return H25_FULL;
 s->stocks[s->ns++]=*v; return H25_OK;
}
/* S(t+1)=(1-decay) S(t)+inflow-outflow. Reject negative/overflow results. */
h25_status h25_step(h25_store *s,const char *id,uint64_t tick,double in,double out,double decay) {
 if(!s||!valid(id)||!nonneg(in)||!nonneg(out)||!unit(decay)) return H25_ARG;
 for(size_t i=0;i<s->ns;i++) {
  h25_stock *v=&s->stocks[i];
  if(strcmp(v->id,id)) continue;
  if(v->tick==UINT64_MAX||tick!=v->tick+1) return H25_STATE;
  double next=(1-decay)*v->activation+in-out;
  if(!nonneg(next)) return H25_ARG;
  v->activation=next; v->inflow=in; v->outflow=out; v->decay=decay; v->tick=tick; return H25_OK;
 }
 return H25_NOT_FOUND;
}
h25_status h25_propose(h25_store *s,const h25_candidate *v,size_t max_depth) {
 if(!s||!v||!field(v->id)||!field(v->document)||!field(v->origin)||!field(v->op)||
 !field(v->destination)||!v->revision||v->start>=v->end||!v->depth||v->depth>max_depth||
 !unit(v->score)||(v->evidence!=0&&v->evidence!=1)||(v->conflict!=0&&v->conflict!=1)) return H25_ARG;
 for(size_t i=0;i<s->nc;i++) {
  const h25_candidate *c=&s->candidates[i];
  if(!strcmp(c->id,v->id)||(!strcmp(c->document,v->document)&&c->revision==v->revision&&
   !strcmp(c->origin,v->origin)&&!strcmp(c->op,v->op)&&!strcmp(c->destination,v->destination)&&
   c->start==v->start&&c->end==v->end)) return H25_DUP;
 }
 if(s->nc==H25_CAP) return H25_FULL;
 s->candidates[s->nc]=*v; s->candidates[s->nc++].state=H25_PROPOSED; return H25_OK;
}
static int allowed(const h25_candidate *c,h25_state to) {
 switch(c->state) {
 case H25_PROPOSED: return to==H25_EVALUATED;
 case H25_EVALUATED: return to==H25_DISCARDED||to==H25_PENDING||
   (to==H25_SELECTED&&c->evidence&&!c->conflict);
 case H25_SELECTED: return to==H25_PENDING||to==H25_DISCARDED||
   (to==H25_CURATED&&c->evidence&&!c->conflict);
 case H25_PENDING: return (to==H25_SELECTED&&c->evidence&&!c->conflict)||to==H25_DISCARDED||
   (to==H25_CURATED&&c->evidence&&!c->conflict);
 case H25_CURATED: return to==H25_INTEGRATED&&c->evidence&&!c->conflict;
 default: return 0;
 }
}
h25_status h25_transition(h25_store *s,const char *id,h25_state to,const char *actor,const char *reason) {
 if(!s||!valid(id)||!valid(actor)||!valid(reason)) return H25_ARG;
 for(size_t i=0;i<s->nc;i++) {
  h25_candidate *c=&s->candidates[i];
  if(strcmp(c->id,id)) continue;
  if(!allowed(c,to)) return H25_STATE;
  if(s->ne==H25_CAP*8) return H25_FULL;
  h25_event *e=&s->events[s->ne++];
  e->sequence=s->ne; strcpy(e->id,id); strcpy(e->actor,actor); strcpy(e->reason,reason);
  e->from=c->state; e->to=to; c->state=to; return H25_OK;
 }
 return H25_NOT_FOUND;
}

h25_status h25_assess(h25_store *s,const char *id,int evidence,int conflict,const char *actor,const char *reason) {
 if(!s||!valid(id)||!valid(actor)||!valid(reason)||(evidence!=0&&evidence!=1)||
 (conflict!=0&&conflict!=1)) return H25_ARG;
 for(size_t i=0;i<s->nc;i++) {
  h25_candidate *c=&s->candidates[i];
  if(strcmp(c->id,id)) continue;
  if(c->state!=H25_PROPOSED&&c->state!=H25_EVALUATED&&c->state!=H25_PENDING) return H25_STATE;
  if(s->ne==H25_CAP*8) return H25_FULL;
  h25_event *e=&s->events[s->ne++];
  e->sequence=s->ne; strcpy(e->id,id); strcpy(e->actor,actor); strcpy(e->reason,reason);
  e->from=c->state; e->to=c->state; c->evidence=evidence; c->conflict=conflict;
  return H25_OK;
 }
 return H25_NOT_FOUND;
}
static int active(h25_state s) {
 return s==H25_SELECTED||s==H25_CURATED||s==H25_INTEGRATED;
}
h25_status h25_matrix(const h25_store *s,const char *const *nodes,size_t n,double *m,size_t cap) {
 if(!s||!nodes||!m||!n||n>H25_CAP||cap<n*n) return H25_ARG;
 for(size_t i=0;i<n;i++) {
  if(!valid(nodes[i])) return H25_ARG;
  for(size_t j=0;j<i;j++) if(!strcmp(nodes[i],nodes[j])) return H25_DUP;
 }
 double tmp[H25_CAP*H25_CAP]={0};
 for(size_t k=0;k<s->nc;k++) {
  const h25_candidate *c=&s->candidates[k]; if(!active(c->state)) continue;
  size_t i=0,j=0;
  while(i<n&&strcmp(nodes[i],c->origin)) i++;
  while(j<n&&strcmp(nodes[j],c->destination)) j++;
  if(i==n||j==n) return H25_NOT_FOUND;
  tmp[i*n+j]+=c->score;
 }
 memcpy(m,tmp,n*n*sizeof(*m)); return H25_OK;
}
h25_status h25_path(const h25_store *s,const size_t *indices,size_t count,double *sum) {
 if(!s||!indices||!sum||!count||count>H25_CAP) return H25_ARG;
 double total=0; const h25_candidate *prev=NULL;
 for(size_t i=0;i<count;i++) {
  const h25_candidate *c=h25_candidate_at(s,indices[i]);
  if(!c||!active(c->state)) return H25_STATE;
  if(prev&&(strcmp(prev->document,c->document)||prev->revision!=c->revision||
     strcmp(prev->destination,c->origin)||prev->end>c->start)) return H25_STATE;
  total+=c->score; prev=c;
 }
 *sum=total; return H25_OK;
}
