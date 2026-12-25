#include "vmar_lss_expansion/prototipos_h24.h"
#include <vmar_prototypes/prototypes.h>
#include <stdlib.h>
#include <math.h>
#include <stdint.h>

#define FULL ((1u<<LSS_H24_DIM)-1u)

struct lss_h24_proto {
 vmar_proto_model *model;
 size_t classes;
 double max_distance,min_margin;
};

void lss_h24_proto_free(lss_h24_proto *m) {
 if(m) {
  vmar_proto_model_destroy(m->model);
  free(m);
 }
}

lss_hp_status lss_h24_proto_fit(
 const lss_h24_row *rows,size_t n,
 double max_distance,double min_margin,
 lss_h24_proto **out) {

 if(!out)return LSS_HP_ARGUMENT;
 *out=NULL;

 if(!rows||!n||n>4096||
    !isfinite(max_distance)||max_distance<=0||
    !isfinite(min_margin)||min_margin<0)
  return LSS_HP_ARGUMENT;

 lss_h24_status v=lss_h24_validate(rows,n);

 if(v==LSS_H24_LEAKAGE)return LSS_HP_SPLIT;
 if(v!=LSS_H24_OK)return LSS_HP_DATA;

 unsigned seen[7]={0};
 size_t count=0,k=0;

 for(size_t i=0;i<n;i++) {
  if(rows[i].split==LSS_H24_TRAIN&&rows[i].label<7) {
   if(rows[i].present!=FULL)return LSS_HP_DATA;
   seen[rows[i].label]=1;
   count++;
  }
 }

 uint32_t ids[7];

 for(unsigned j=0;j<7;j++)
  if(seen[j])ids[k++]=j;

 if(k<2)return LSS_HP_DATA;

 double *x=malloc(count*LSS_H24_DIM*sizeof(*x));
 uint32_t *y=malloc(count*sizeof(*y));
 lss_h24_proto *m=calloc(1,sizeof(*m));

 if(!x||!y||!m) {
  free(x);free(y);free(m);
  return LSS_HP_PROVIDER;
 }

 size_t a=0;

 for(size_t i=0;i<n;i++) {
  if(rows[i].split==LSS_H24_TRAIN&&rows[i].label<7) {
   for(size_t j=0;j<LSS_H24_DIM;j++)
    x[a*LSS_H24_DIM+j]=rows[i].f[j];
   y[a++]=rows[i].label;
  }
 }

 vmar_proto_config cfg={
  sizeof cfg,LSS_H24_DIM,k,ids,LSS_H24_SCHEMA,1.0
 };

 vmar_proto_dataset_view ds={
  sizeof ds,x,y,count,LSS_H24_DIM,
  LSS_H24_DIM,LSS_H24_SCHEMA
 };

 vmar_proto_status rc=vmar_proto_fit_new(
  &cfg,&ds,&m->model
 );

 free(x);
 free(y);

 if(rc!=VMAR_PROTO_OK) {
  lss_h24_proto_free(m);
  return LSS_HP_PROVIDER;
 }

 m->classes=k;
 m->max_distance=max_distance;
 m->min_margin=min_margin;

 *out=m;
 return LSS_HP_OK;
}

lss_hp_status lss_h24_proto_predict(
 const lss_h24_proto *m,const double f[LSS_H24_DIM],
 unsigned present,lss_hp_result *out) {

 if(!m||!m->model||!f||!out)
  return LSS_HP_ARGUMENT;

 *out=(lss_hp_result){7,0,0,0,LSS_HP_DISTANCE};

 if(present!=FULL)return LSS_HP_DATA;

 for(size_t j=0;j<LSS_H24_DIM;j++)
  if(!isfinite(f[j])||f[j]<0||f[j]>1)
   return LSS_HP_DATA;

 double dist[7],raw[7],norm[7],work[21];
 uint32_t label;
 unsigned char tie;

 vmar_proto_matrix_view q={
  sizeof q,f,1,LSS_H24_DIM,
  LSS_H24_DIM,LSS_H24_SCHEMA
 };

 vmar_proto_output_view o={
  sizeof o,dist,raw,norm,&label,&tie,7,1
 };

 if(vmar_proto_predict_batch(
    m->model,&q,&o,work,21)!=VMAR_PROTO_OK)
  return LSS_HP_PROVIDER;

 double best=INFINITY,second=INFINITY;
 size_t win=0;

 for(size_t j=0;j<m->classes;j++) {
  if(dist[j]<best) {
   second=best;
   best=dist[j];
   win=j;
  } else if(dist[j]<second) {
   second=dist[j];
  }
 }

 out->distance=best;
 out->margin=second-best;
 out->similarity=norm[win];

 if(tie||second==best)
  out->reason=LSS_HP_TIE;
 else if(best>m->max_distance)
  out->reason=LSS_HP_DISTANCE;
 else if(second-best<m->min_margin)
  out->reason=LSS_HP_MARGIN;
 else {
  out->label=label;
  out->reason=LSS_HP_ACCEPT;
 }

 return LSS_HP_OK;
}
