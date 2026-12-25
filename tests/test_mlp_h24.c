#include "vmar_lss_expansion/mlp_h24.h"
#include <stdio.h>
#include <math.h>

#define FULL ((1u<<LSS_H24_DIM)-1u)
#define CHECK(x) do { \
 if(!(x)){ \
  fprintf(stderr,"H24 R3 FAIL %d: %s\n",__LINE__,#x); \
  return 1; \
 } \
}while(0)

int main(void) {

 lss_h24_row r[]={
  {"a","d1","g1",LSS_H24_TRAIN,LSS_H24_HUMAN,0,FULL,{0}},
  {"b","d2","g2",LSS_H24_TRAIN,LSS_H24_WEAK,1,FULL,{0}},
  {"c","d3","g3",LSS_H24_TEST,LSS_H24_HUMAN,7,FULL,{0}}
 };

 for(size_t j=0;j<LSS_H24_DIM;j++)
  r[1].f[j]=1;

 lss_h24_mlp *m=NULL,*again=NULL;

 CHECK(lss_h24_mlp_fit(
  r,3,42,500,1,.6,.1,&m)==LSS_HM_OK&&m);

 double a,b,c,d;

 CHECK(lss_h24_mlp_loss(m,&a,&b)==LSS_HM_OK);
 CHECK(isfinite(a)&&isfinite(b)&&b<a);

 CHECK(lss_h24_mlp_fit(
  r,3,42,500,1,.6,.1,&again)==LSS_HM_OK);

 CHECK(lss_h24_mlp_loss(again,&c,&d)==LSS_HM_OK);
 CHECK(fabs(a-c)<1e-12&&fabs(b-d)<1e-12);

 lss_hm_result p;

 CHECK(lss_h24_mlp_predict(
  m,r[0].f,FULL,&p)==LSS_HM_OK&&p.label==0);

 CHECK(lss_h24_mlp_predict(
  m,r[1].f,FULL,&p)==LSS_HM_OK&&p.label==1);

 CHECK(lss_h24_mlp_predict(
  m,r[0].f,0,&p)==LSS_HM_DATA);

 r[2].f[0]=NAN;

 CHECK(lss_h24_mlp_predict(
  m,r[2].f,FULL,&p)==LSS_HM_DATA);

 lss_h24_mlp_free(m);
 lss_h24_mlp_free(again);
 m=NULL;

 r[2].f[0]=0;
 r[2].group="g1";

 CHECK(lss_h24_mlp_fit(
  r,3,42,500,1,.6,.1,&m)==LSS_HM_SPLIT&&!m);

 printf("H24 MLP PASS loss %.8f -> %.8f\n",a,b);

 return 0;
}
