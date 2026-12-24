#include "vmar_lss_expansion/relevancia.h"
#include <vmar_prototypes/prototypes.h>
#include <vmar_mlp/mlp.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>
struct lss_rel_model {vmar_proto_model *proto; vmar_mlp_model *net;};
static int valid(const lss_rel_item *x) {
 if(!x||!x->id||!*x->id||!x->document||!*x->document||
    (x->evidence!=0&&x->evidence!=1)||(x->scope_ok!=0&&x->scope_ok!=1)||
    (x->conflict!=0&&x->conflict!=1)) return 0;
 if(x->evidence && x->end<=x->start) return 0;
 for(size_t j=0;j<LSS_REL_DIM;j++) if(!isfinite(x->f[j])||x->f[j]<0||x->f[j]>1)return 0;
 return 1;
}
lss_rel_status lss_rel_from_candidate(const lss_exp_candidate *c,const char *source,
 const char *id,const char *document,size_t question_terms,double agreement,
 double scope_strength,int scope_ok,int conflict,lss_rel_item *out) {
 if(!c||!source||!out||!id||!document)return LSS_REL_ARGUMENT;
 size_t n=strlen(source);
 if(c->end>n||c->start>c->end||
    (c->start<n&&((unsigned char)source[c->start]&0xc0)==0x80)||
    (c->end<n&&((unsigned char)source[c->end]&0xc0)==0x80)||
    !isfinite(agreement)||agreement<0||agreement>1||
    !isfinite(scope_strength)||scope_strength<0||scope_strength>1)
   return LSS_REL_DATA;
 int ev=c->end>c->start&&c->origin_present&&c->destination_present&&c->operator_present;
 double coverage=question_terms?fmin(1.0,(double)c->coverage/(double)question_terms):0;
 lss_rel_item x={id,document,c->start,c->end,ev,scope_ok,conflict,
                 {coverage,c->relevance,agreement,scope_strength}};
 if(!valid(&x))return LSS_REL_DATA;
 *out=x;return LSS_REL_OK;
}
static void decide(const lss_rel_item *x,double score,lss_rel_result *r) {
 r->score=score;
 if(!x->evidence){r->decision=LSS_REL_ABSTAIN;r->reason="sin_evidencia";}
 else if(!x->scope_ok){r->decision=LSS_REL_ABSTAIN;r->reason="alcance_insuficiente";}
 else if(x->conflict){r->decision=LSS_REL_ABSTAIN;r->reason="conflicto";}
 else if(score>=0.65){r->decision=LSS_REL_RELEVANT;r->reason="pertinente";}
 else if(score<=0.35){r->decision=LSS_REL_IRRELEVANT;r->reason="no_pertinente";}
 else {r->decision=LSS_REL_ABSTAIN;r->reason="zona_indeterminada";}
}
lss_rel_status lss_rel_rule(const lss_rel_item *x,lss_rel_result *r) {
 if(!r||!x)return LSS_REL_ARGUMENT;
 if(!valid(x))return LSS_REL_DATA;
 double s=.30*x->f[0]+.30*x->f[1]+.20*x->f[2]+.20*x->f[3];
 decide(x,s,r);return LSS_REL_OK;
}
void lss_rel_free(lss_rel_model *m) {
 if(m){vmar_proto_model_destroy(m->proto);vmar_mlp_free(m->net);free(m);}
}
lss_rel_status lss_rel_fit(const lss_rel_labeled *rows,size_t n,uint64_t seed,lss_rel_model **out) {
 if(!out)return LSS_REL_ARGUMENT;
 *out=NULL;
 if(!rows||n<2||n>LSS_REL_MAX_TRAIN)return LSS_REL_ARGUMENT;
 double x[LSS_REL_MAX_TRAIN*LSS_REL_DIM],y[LSS_REL_MAX_TRAIN*2]={0};
 uint32_t labels[LSS_REL_MAX_TRAIN],ids[2]={0,1};size_t counts[2]={0};
 for(size_t i=0;i<n;i++){
  if(!valid(&rows[i].item)||rows[i].label>1)return LSS_REL_DATA;
  for(size_t j=0;j<i;j++)if(!strcmp(rows[i].item.id,rows[j].item.id))return LSS_REL_DATA;
  labels[i]=rows[i].label;counts[labels[i]]++;y[2*i+labels[i]]=1;
  memcpy(x+i*LSS_REL_DIM,rows[i].item.f,sizeof rows[i].item.f);
 }
 if(!counts[0]||!counts[1])return LSS_REL_DATA;
 lss_rel_model *m=calloc(1,sizeof *m);if(!m)return LSS_REL_MEMORY;
 vmar_proto_config cfg={sizeof cfg,LSS_REL_DIM,2,ids,LSS_REL_SCHEMA,1.0};
 vmar_proto_dataset_view ds={sizeof ds,x,labels,n,LSS_REL_DIM,LSS_REL_DIM,LSS_REL_SCHEMA};
 if(vmar_proto_fit_new(&cfg,&ds,&m->proto)!=VMAR_PROTO_OK)goto fail;
 size_t widths[]={LSS_REL_DIM,8,2};
 vmar_activation acts[]={VMAR_ACT_TANH,VMAR_ACT_SIGMOID};
 m->net=vmar_mlp_create(widths,3,acts,(unsigned long long)seed);if(!m->net)goto fail;
 for(size_t step=0;step<300;step++)
  if(vmar_mlp_step(m->net,x,y,n,VMAR_EULER,(double)step*.1,.1,1.0)!=VMAR_OK)goto fail;
 *out=m;return LSS_REL_OK;
fail: lss_rel_free(m);return LSS_REL_MODEL;
}
lss_rel_status lss_rel_predict(const lss_rel_model *m,lss_rel_method method,
                               const lss_rel_item *x,lss_rel_result *r) {
 if(method==LSS_REL_RULE)return lss_rel_rule(x,r);
 if(!m||!x||!r||(method!=LSS_REL_PROTO&&method!=LSS_REL_MLP))return LSS_REL_ARGUMENT;
 if(!valid(x))return LSS_REL_DATA;
 double score;
 if(method==LSS_REL_PROTO){
  double dist[2],raw[2],norm[2],work[6];uint32_t pred;unsigned char tie;
  vmar_proto_matrix_view q={sizeof q,x->f,1,LSS_REL_DIM,LSS_REL_DIM,LSS_REL_SCHEMA};
  vmar_proto_output_view out={sizeof out,dist,raw,norm,&pred,&tie,2,1};
  if(vmar_proto_predict_batch(m->proto,&q,&out,work,6)!=VMAR_PROTO_OK)return LSS_REL_MODEL;
  score=norm[1]; /* normalized prototype similarity, not calibrated probability */
 }else{
  double z[2];if(vmar_mlp_predict(m->net,x->f,z)!=VMAR_OK)return LSS_REL_MODEL;
  if(!isfinite(z[0])||!isfinite(z[1])||z[0]+z[1]<=0)return LSS_REL_MODEL;
  score=z[1]/(z[0]+z[1]); /* relative sigmoid activation, not probability */
 }
 if(!isfinite(score)||score<0||score>1)return LSS_REL_MODEL;
 decide(x,score,r);return LSS_REL_OK;
}
