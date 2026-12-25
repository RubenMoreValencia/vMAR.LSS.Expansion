#include "vmar_lss_expansion/combinacion_h24.h"
#include <math.h>

#define FULL ((1u<<LSS_H24_DIM)-1u)

lss_hc_status lss_h24_combine(
 lss_h24_config c,
 const double f[LSS_H24_DIM],
 unsigned present,
 const lss_h24_rule_result *r,
 const lss_h24_proto *p,
 const lss_h24_mlp *m,
 lss_h24_decision *out) {

 if(!out||c<LSS_C0||c>LSS_C5)
  return LSS_HC_ARGUMENT;

 *out=(lss_h24_decision){
  7,7,7,7,0,0,0,0,0,LSS_HC_UNCERTAIN
 };

 unsigned mask=
  c==LSS_C0?1:
  c==LSS_C1?2:
  c==LSS_C2?4:
  c==LSS_C3?3:
  c==LSS_C4?5:7;

 if(((mask&1)&&!r)||
    ((mask&2)&&!p)||
    ((mask&4)&&!m))
  return LSS_HC_ARGUMENT;

 if((mask&6)&&(!f||present!=FULL))
  return LSS_HC_DATA;

 if(mask&6) {
  for(size_t j=0;j<LSS_H24_DIM;j++)
   if(!isfinite(f[j])||f[j]<0||f[j]>1)
    return LSS_HC_DATA;
 }

 if(mask&1) {
  if(r->label>7||!isfinite(r->score)||
     r->score<0||r->score>1)
   return LSS_HC_DATA;

  out->rule_label=r->label;
 }

 if(mask&2) {
  lss_hp_result q;

  if(lss_h24_proto_predict(
     p,f,present,&q)!=LSS_HP_OK)
   return LSS_HC_MODEL;

  out->proto_label=q.label;
  out->proto_distance=q.distance;
  out->proto_margin=q.margin;
 }

 if(mask&4) {
  lss_hm_result q;

  if(lss_h24_mlp_predict(
     m,f,present,&q)!=LSS_HM_OK)
   return LSS_HC_MODEL;

  out->mlp_label=q.label;
  out->mlp_score=q.score;
  out->mlp_margin=q.margin;
 }

 out->used=mask;

 if(c==LSS_C0) {
  out->label=out->rule_label;
  out->reason=LSS_HC_RULE;
  return LSS_HC_OK;
 }

 if(c==LSS_C1) {
  out->label=out->proto_label;
  out->reason=LSS_HC_PROTO;
  return LSS_HC_OK;
 }

 if(c==LSS_C2) {
  out->label=out->mlp_label;
  out->reason=LSS_HC_MLP;
  return LSS_HC_OK;
 }

 unsigned label=7;
 unsigned labels[]={
  out->rule_label,
  out->proto_label,
  out->mlp_label
 };

 int unknown=0,conflict=0;

 for(unsigned j=0;j<3;j++) {
  if(!(mask&(1u<<j)))continue;

  if(labels[j]==7) {
   unknown=1;
   continue;
  }

  if(label==7)label=labels[j];
  else if(label!=labels[j])conflict=1;
 }

 if(conflict)
  out->reason=LSS_HC_DISAGREE;

 else if(!unknown&&label!=7) {
  out->label=label;
  out->reason=LSS_HC_AGREE;
 }

 return LSS_HC_OK;
}
