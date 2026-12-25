#include "vmar_lss_expansion/combinacion_h24.h"
#include <stdio.h>

#define FULL ((1u<<LSS_H24_DIM)-1u)

#define CHECK(x) do { \
 if(!(x)){ \
  fprintf(stderr,"H24 R4 FAIL %d: %s\n",__LINE__,#x); \
  return 1; \
 } \
}while(0)

int main(void) {

 lss_h24_row r[]={
  {"a","d1","g1",
   LSS_H24_TRAIN,LSS_H24_HUMAN,0,FULL,{0}},

  {"b","d2","g2",
   LSS_H24_TRAIN,LSS_H24_HUMAN,1,FULL,{0}},

  {"c","d3","g3",
   LSS_H24_TEST,LSS_H24_HUMAN,7,FULL,{0}}
 };

 for(size_t j=0;j<LSS_H24_DIM;j++)
  r[1].f[j]=1;

 lss_h24_proto *p=NULL;
 lss_h24_mlp *m=NULL;

 CHECK(lss_h24_proto_fit(
  r,3,.5,.1,&p)==LSS_HP_OK);

 CHECK(lss_h24_mlp_fit(
  r,3,42,500,1,.6,.1,&m)==LSS_HM_OK);

 lss_h24_rule_result rule={0,.9};
 lss_h24_decision d;

 for(int c=0;c<=5;c++) {

  CHECK(lss_h24_combine(
   (lss_h24_config)c,r[0].f,FULL,
   &rule,p,m,&d)==LSS_HC_OK);

  CHECK(d.label==0);

  printf("C%d label=%u motores=%u\n",
   c,d.label,d.used);
 }

 rule.label=1;

 CHECK(lss_h24_combine(
  LSS_C5,r[0].f,FULL,
  &rule,p,m,&d)==LSS_HC_OK);

 CHECK(d.label==7);
 CHECK(d.reason==LSS_HC_DISAGREE);

 rule.label=7;

 CHECK(lss_h24_combine(
  LSS_C3,r[0].f,FULL,
  &rule,p,m,&d)==LSS_HC_OK);

 CHECK(d.label==7);

 CHECK(lss_h24_combine(
  LSS_C5,r[0].f,0,
  &rule,p,m,&d)==LSS_HC_DATA);

 CHECK(lss_h24_combine(
  LSS_C1,r[0].f,FULL,
  &rule,NULL,m,&d)==LSS_HC_ARGUMENT);

 lss_h24_proto_free(p);
 lss_h24_mlp_free(m);

 puts("H24 C0-C5 contracts PASS");
 return 0;
}
