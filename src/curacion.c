#include "vmar_lss_expansion/curacion.h"
#include <math.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
 char id[LSS_CUR_TEXT],doc[LSS_CUR_TEXT],model[LSS_CUR_TEXT];
 uint64_t source_revision,revision;
 size_t start,end;
 int evidence,scope_ok,conflict,label;
 double score,f[LSS_REL_DIM];
 uint32_t cost;
 lss_cur_state state;
} entry;
struct lss_cur_queue {
 entry items[LSS_CUR_MAX_ITEMS];size_t n,ne;
 lss_cur_event events[LSS_CUR_MAX_EVENTS];
};
static int string_ok(const char *s){return s&&*s&&strlen(s)<LSS_CUR_TEXT&&
 !strchr(s,'\t')&&!strchr(s,'\n')&&!strchr(s,'\r');}
static int unit(double v){return isfinite(v)&&v>=0&&v<=1;}
static entry *find(lss_cur_queue *q,const char *id){
 if(!q||!id)return NULL;
 for(size_t i=0;i<q->n;i++)if(!strcmp(q->items[i].id,id))return &q->items[i];
 return NULL;
}
static void event(lss_cur_queue *q,entry *e,lss_cur_kind kind,uint64_t cost,
 const char *actor,const char *reason,double u,double d,double p){
 lss_cur_event *v=&q->events[q->ne];memset(v,0,sizeof *v);
 v->sequence=++q->ne;strcpy(v->id,e->id);strcpy(v->document,e->doc);strcpy(v->model,e->model);
 v->source_revision=e->source_revision;v->revision=e->revision;v->actual_cost=cost;
 v->start=e->start;v->end=e->end;v->estimated_cost=e->cost;v->kind=kind;
 v->state=e->state;v->label=e->label;v->uncertainty=u;v->diversity=d;v->priority=p;
 strcpy(v->actor,actor);strcpy(v->reason,reason);
}
lss_cur_status lss_cur_create(const lss_cur_item *a,size_t n,lss_cur_queue **out){
 if(!out)return LSS_CUR_ARGUMENT;*out=NULL;
 if(!a||!n||n>LSS_CUR_MAX_ITEMS)return LSS_CUR_ARGUMENT;
 lss_cur_queue *q=calloc(1,sizeof *q);if(!q)return LSS_CUR_MEMORY;
 for(size_t i=0;i<n;i++){
  const lss_cur_item *x=&a[i];
  if(!x->partition||strcmp(x->partition,"acquisition")||!string_ok(x->id)||!string_ok(x->document)||!string_ok(x->model)||
   !x->source_revision||x->end<=x->start||!x->estimated_cost||!unit(x->score)||
   x->evidence!=1||(x->scope_ok!=0&&x->scope_ok!=1)||(x->conflict!=0&&x->conflict!=1)||
   find(q,x->id)){free(q);return LSS_CUR_DATA;}
  for(size_t j=0;j<LSS_REL_DIM;j++)if(!unit(x->f[j])){free(q);return LSS_CUR_DATA;}
  entry *e=&q->items[q->n++];strcpy(e->id,x->id);strcpy(e->doc,x->document);strcpy(e->model,x->model);
  e->source_revision=x->source_revision;e->start=x->start;e->end=x->end;
  e->evidence=x->evidence;e->scope_ok=x->scope_ok;e->conflict=x->conflict;
  e->score=x->score;memcpy(e->f,x->f,sizeof e->f);e->cost=x->estimated_cost;e->label=-1;
 }
 *out=q;return LSS_CUR_OK;
}
void lss_cur_free(lss_cur_queue *q){free(q);}
static double diversity(const lss_cur_queue *q,const entry *e){
 double d=1;
 for(size_t i=0;i<q->n;i++){
  const entry *b=&q->items[i];
  if(b->state!=LSS_CUR_RESERVED&&b->state!=LSS_CUR_ACCEPTED)continue;
  double s=0;for(size_t j=0;j<LSS_REL_DIM;j++){double t=e->f[j]-b->f[j];s+=t*t;}
  d=fmin(d,sqrt(s/LSS_REL_DIM));
 }
 return d;
}
lss_cur_status lss_cur_select(lss_cur_queue *q,lss_cur_policy policy,uint64_t budget,
 size_t limit,size_t *selected,uint64_t *spent){
 if(!q||!selected||!spent||(policy!=LSS_CUR_ACTIVE&&policy!=LSS_CUR_FIFO))return LSS_CUR_ARGUMENT;
 *selected=0;*spent=0;
 /* Reserve capacity for the maximum possible selection, avoiding partial
    mutation on capacity errors. */
 size_t possible=0;for(size_t i=0;i<q->n;i++)if(q->items[i].state==LSS_CUR_PENDING&&q->items[i].cost<=budget)possible++;
 if(possible>limit)possible=limit;
 if(possible>LSS_CUR_MAX_EVENTS-q->ne)return LSS_CUR_CAPACITY;
 while(*selected<limit){
  entry *best=NULL;double bu=0,bd=0,bp=0;
  for(size_t i=0;i<q->n;i++){
   entry *e=&q->items[i];if(e->state!=LSS_CUR_PENDING||e->cost>budget-*spent)continue;
   double u=(!e->scope_ok||e->conflict)?1:1-fabs(2*e->score-1);
   double d=diversity(q,e),p=(.7*u+.3*d)/e->cost;
   if(!best|| (policy==LSS_CUR_ACTIVE&&(p>bp||(p==bp&&strcmp(e->id,best->id)<0)))){
    best=e;bu=u;bd=d;bp=p;
   }
  }
  if(!best)break;
  best->state=LSS_CUR_RESERVED;best->revision++;*spent+=best->cost;(*selected)++;
  event(q,best,LSS_CUR_SELECT,0,"selector",policy==LSS_CUR_ACTIVE?"active":"fifo",bu,bd,bp);
 }
 return LSS_CUR_OK;
}
lss_cur_status lss_cur_review(lss_cur_queue *q,const char *id,uint64_t revision,
 lss_cur_state decision,int label,uint64_t actual,const char *actor,const char *reason){
 if(!q||!string_ok(id)||!string_ok(actor)||!string_ok(reason)||
  (decision!=LSS_CUR_ACCEPTED&&decision!=LSS_CUR_REJECTED&&decision!=LSS_CUR_DEFERRED)||
  (decision==LSS_CUR_ACCEPTED?(label!=0&&label!=1):label!=-1))return LSS_CUR_ARGUMENT;
 entry *e=find(q,id);if(!e)return LSS_CUR_DATA;
 if(e->revision!=revision)return LSS_CUR_STALE;
 if(e->state!=LSS_CUR_RESERVED)return LSS_CUR_STATE;
 if(q->ne==LSS_CUR_MAX_EVENTS)return LSS_CUR_CAPACITY;
 e->state=decision;e->label=label;e->revision++;
 event(q,e,LSS_CUR_REVIEW,actual,actor,reason,0,0,0);return LSS_CUR_OK;
}
lss_cur_status lss_cur_reopen(lss_cur_queue *q,const char *id,uint64_t revision,
 const char *actor,const char *reason){
 if(!q||!string_ok(id)||!string_ok(actor)||!string_ok(reason))return LSS_CUR_ARGUMENT;
 entry *e=find(q,id);if(!e)return LSS_CUR_DATA;
 if(e->revision!=revision)return LSS_CUR_STALE;
 if(e->state==LSS_CUR_PENDING)return LSS_CUR_STATE;
 if(q->ne==LSS_CUR_MAX_EVENTS)return LSS_CUR_CAPACITY;
 e->state=LSS_CUR_PENDING;e->label=-1;e->revision++;
 event(q,e,LSS_CUR_REOPEN,0,actor,reason,0,0,0);return LSS_CUR_OK;
}
size_t lss_cur_event_count(const lss_cur_queue *q){return q?q->ne:0;}
const lss_cur_event *lss_cur_event_at(const lss_cur_queue *q,size_t i){return q&&i<q->ne?&q->events[i]:NULL;}
lss_cur_status lss_cur_export(const lss_cur_queue *q,lss_rel_labeled *out,size_t cap,size_t *needed){
 if(!q||!needed)return LSS_CUR_ARGUMENT;
 size_t n=0;for(size_t i=0;i<q->n;i++)n+=q->items[i].state==LSS_CUR_ACCEPTED;
 *needed=n;if(!out)return LSS_CUR_OK;if(cap<n)return LSS_CUR_CAPACITY;
 n=0;for(size_t i=0;i<q->n;i++){
  const entry *e=&q->items[i];if(e->state!=LSS_CUR_ACCEPTED)continue;
  out[n].item=(lss_rel_item){e->id,e->doc,e->start,e->end,e->evidence,e->scope_ok,e->conflict,{0}};
  memcpy(out[n].item.f,e->f,sizeof e->f);out[n++].label=(uint32_t)e->label;
 }
 return LSS_CUR_OK;
}
