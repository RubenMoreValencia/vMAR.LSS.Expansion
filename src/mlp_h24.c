#include "vmar_lss_expansion/mlp_h24.h"
#include <vmar_mlp/mlp.h>
#include <math.h>
#include <stdlib.h>

#define FULL ((1u<<LSS_H24_DIM)-1u)

struct lss_h24_mlp {
 vmar_mlp_model *net;
 unsigned ids[7];
 size_t k;
 double min_score,min_margin,initial,final;
};

void lss_h24_mlp_free(lss_h24_mlp *m) {
 if(m){vmar_mlp_free(m->net);free(m);}
}

lss_hm_status lss_h24_mlp_loss(
 const lss_h24_mlp *m,double *a,double *b) {
 if(!m||!a||!b)return LSS_HM_ARGUMENT;
 *a=m->initial;
 *b=m->final;
 return LSS_HM_OK;
}

lss_hm_status lss_h24_mlp_fit(
 const lss_h24_row *r,size_t n,uint64_t seed,
 size_t epochs,double eta,
 double min_score,double min_margin,
 lss_h24_mlp **out) {

 if(!out)return LSS_HM_ARGUMENT;
 *out=NULL;

 if(!r||!n||n>4096||!epochs||epochs>5000||
    !isfinite(eta)||eta<=0||eta>10||
    !isfinite(min_score)||min_score<0||min_score>1||
    !isfinite(min_margin)||min_margin<0||min_margin>1)
  return LSS_HM_ARGUMENT;

 lss_h24_status v=lss_h24_validate(r,n);

 if(v==LSS_H24_LEAKAGE)return LSS_HM_SPLIT;
 if(v!=LSS_H24_OK)return LSS_HM_DATA;

 unsigned seen[7]={0};
 size_t count=0,k=0;

 for(size_t i=0;i<n;i++) {
  if(r[i].split==LSS_H24_TRAIN&&r[i].label<7) {
   if(r[i].present!=FULL)return LSS_HM_DATA;
   seen[r[i].label]=1;
   count++;
  }
 }

 for(unsigned j=0;j<7;j++)
  if(seen[j])k++;

 if(k<2)return LSS_HM_DATA;

 lss_h24_mlp *m=calloc(1,sizeof(*m));
 if(!m)return LSS_HM_PROVIDER;

 m->k=k;
 m->min_score=min_score;
 m->min_margin=min_margin;

 size_t c=0;

 for(unsigned j=0;j<7;j++)
  if(seen[j])m->ids[c++]=j;

 double *x=malloc(count*LSS_H24_DIM*sizeof(*x));
 double *y=calloc(count*k,sizeof(*y));
 double *grad=NULL;

 if(!x||!y)goto fail;

 size_t row=0;

 for(size_t i=0;i<n;i++) {
  if(r[i].split==LSS_H24_TRAIN&&r[i].label<7) {
   for(size_t j=0;j<LSS_H24_DIM;j++)
    x[row*LSS_H24_DIM+j]=r[i].f[j];

   for(size_t j=0;j<k;j++)
    if(m->ids[j]==r[i].label)y[row*k+j]=1;

   row++;
  }
 }

 size_t widths[]={LSS_H24_DIM,8,k};
 vmar_activation act[]={VMAR_ACT_TANH,VMAR_ACT_SIGMOID};

 m->net=vmar_mlp_create(
  widths,3,act,(unsigned long long)seed
 );

 if(!m->net)goto fail;

 size_t np=vmar_mlp_parameter_count(m->net);
 grad=malloc(np*sizeof(*grad));

 if(!grad)goto fail;

 if(vmar_mlp_loss_gradient(
    m->net,x,y,count,&m->initial,grad)!=VMAR_OK||
    !isfinite(m->initial))
  goto fail;

 for(size_t e=0;e<epochs;e++) {
  if(vmar_mlp_step(
     m->net,x,y,count,VMAR_EULER,
     (double)e*.1,.1,eta)!=VMAR_OK)
   goto fail;
 }

 if(vmar_mlp_loss_gradient(
    m->net,x,y,count,&m->final,grad)!=VMAR_OK||
    !isfinite(m->final))
  goto fail;

 free(x);free(y);free(grad);
 *out=m;
 return LSS_HM_OK;

fail:
 free(x);free(y);free(grad);
 lss_h24_mlp_free(m);
 return LSS_HM_PROVIDER;
}

lss_hm_status lss_h24_mlp_predict(
 const lss_h24_mlp *m,
 const double f[LSS_H24_DIM],
 unsigned present,lss_hm_result *out) {

 if(!m||!m->net||!f||!out)
  return LSS_HM_ARGUMENT;

 *out=(lss_hm_result){7,0,0};

 if(present!=FULL)return LSS_HM_DATA;

 for(size_t j=0;j<LSS_H24_DIM;j++)
  if(!isfinite(f[j])||f[j]<0||f[j]>1)
   return LSS_HM_DATA;

 double z[7],sum=0;

 if(vmar_mlp_predict(m->net,f,z)!=VMAR_OK)
  return LSS_HM_PROVIDER;

 for(size_t j=0;j<m->k;j++) {
  if(!isfinite(z[j])||z[j]<0)
   return LSS_HM_PROVIDER;
  sum+=z[j];
 }

 if(!isfinite(sum)||sum<=0)
  return LSS_HM_PROVIDER;

 double best=-1,second=-1;
 size_t win=0;

 for(size_t j=0;j<m->k;j++) {
  double s=z[j]/sum;
  if(s>best) {
   second=best;
   best=s;
   win=j;
  } else if(s>second) {
   second=s;
  }
 }

 out->score=best;
 out->margin=best-second;

 if(best>=m->min_score&&
    best-second>=m->min_margin&&best>second)
  out->label=m->ids[win];

 return LSS_HM_OK;
}
