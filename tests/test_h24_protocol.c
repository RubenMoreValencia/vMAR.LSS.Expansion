#include "vmar_lss_expansion/experimento_h24.h"

#include <stdio.h>
#include <math.h>

#define CHECK(x) do { \
 if(!(x)){ \
  fprintf(stderr,"H24 FAIL %d: %s\n",__LINE__,#x); \
  return 1; \
 } \
}while(0)

int main(void) {

 lss_h24_row r[]={

  {"a","d1","g1",
   LSS_H24_TRAIN,LSS_H24_WEAK,0,1,{.5}},

  {"b","d2","g2",
   LSS_H24_VALID,LSS_H24_HUMAN,1,1,{.8}},

  {"c","d3","g3",
   LSS_H24_TEST,LSS_H24_HUMAN,7,1,{.2}}
 };

 CHECK(lss_h24_validate(r,3)==LSS_H24_OK);

 r[2].group="g1";

 CHECK(lss_h24_validate(r,3)==LSS_H24_LEAKAGE);

 r[2].group="g3";
 r[2].origin=LSS_H24_WEAK;

 CHECK(lss_h24_validate(r,3)==LSS_H24_DATA);

 r[2].origin=LSS_H24_HUMAN;
 r[2].f[0]=NAN;

 CHECK(lss_h24_validate(r,3)==LSS_H24_DATA);

 unsigned y[]={0,0,1,7};
 unsigned p[]={0,7,1,7};

 lss_h24_metrics m;

 CHECK(lss_h24_evaluate(y,p,4,&m)==LSS_H24_OK);

 CHECK(m.confusion[0][7]==1);
 CHECK(m.support[0]==2);

 CHECK(fabs(m.f1[0]-2.0/3)<1e-12);
 CHECK(m.f1[1]==1);

 CHECK(fabs(m.macro_f1-(2.0/3+1)/7)<1e-12);

 CHECK(m.coverage==.5);
 CHECK(m.unknown_recall==1);

 p[0]=8;

 CHECK(lss_h24_evaluate(y,p,4,&m)==LSS_H24_DATA);

 puts("H24 protocol PASS");

 return 0;
}
