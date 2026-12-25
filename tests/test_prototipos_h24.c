#include "vmar_lss_expansion/prototipos_h24.h"
#include <stdio.h>
#include <math.h>

#define CHECK(x) do { \
 if(!(x)){ \
  fprintf(stderr,"H24 R2 FAIL %d: %s\n",__LINE__,#x); \
  return 1; \
 } \
}while(0)

#define FULL ((1u<<LSS_H24_DIM)-1u)

int main(void) {

 lss_h24_row r[]={
  {"a","d1","g1",
   LSS_H24_TRAIN,LSS_H24_HUMAN,0,FULL,{0}},

  {"b","d2","g2",
   LSS_H24_TRAIN,LSS_H24_WEAK,1,FULL,{0}},

  {"c","d3","g3",
   LSS_H24_TEST,LSS_H24_HUMAN,7,FULL,{0}}
 };

 for(size_t j=0;j<LSS_H24_DIM;j++)
  r[1].f[j]=1;

 lss_h24_proto *m=NULL;
 lss_hp_result p;

 CHECK(lss_h24_proto_fit(
  r,3,.5,.1,&m)==LSS_HP_OK&&m);

 CHECK(lss_h24_proto_predict(
  m,r[0].f,FULL,&p)==LSS_HP_OK&&p.label==0);

 CHECK(lss_h24_proto_predict(
  m,r[1].f,FULL,&p)==LSS_HP_OK&&p.label==1);

 double q[LSS_H24_DIM];

 for(size_t j=0;j<LSS_H24_DIM;j++)
  q[j]=.5;

 CHECK(lss_h24_proto_predict(
  m,q,FULL,&p)==LSS_HP_OK&&
  p.label==7&&p.reason==LSS_HP_TIE);

 for(size_t j=0;j<LSS_H24_DIM;j++)
  q[j]=.2;

 CHECK(lss_h24_proto_predict(
  m,q,FULL,&p)==LSS_HP_OK&&
  p.label==7&&p.reason==LSS_HP_DISTANCE);

 q[0]=NAN;

 CHECK(lss_h24_proto_predict(
  m,q,FULL,&p)==LSS_HP_DATA);

 CHECK(lss_h24_proto_predict(
  m,r[0].f,0,&p)==LSS_HP_DATA);

 lss_h24_proto_free(m);
 m=NULL;

 r[2].group="g1";

 CHECK(lss_h24_proto_fit(
  r,3,.5,.1,&m)==LSS_HP_SPLIT&&!m);

 puts("H24 prototypes PASS");
 return 0;
}
