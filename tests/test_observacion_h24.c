#include "vmar_lss_expansion/observacion_h24.h"
#include <stdio.h>
#include <math.h>

#define CHECK(x) do { \
 if(!(x)){ \
  fprintf(stderr,"H24 R5 FAIL %d: %s\n",__LINE__,#x); \
  return 1; \
 } \
}while(0)

int main(void) {

 lss_h24_pair_id id={
  "fixture-v1","test","run-C0","run-C5",
  "C0","C5",42
 };

 unsigned y[]={0,1,2,7};
 unsigned a[]={0,0,7,7};
 unsigned b[]={0,1,2,7};

 lss_h24_pair_report r;

 CHECK(lss_h24_observe_pair(
  &id,y,a,b,4,&r)==LSS_HO_OK);

 CHECK(r.comparable&&r.has_difference&&!r.mismatch);
 CHECK(fabs(r.loss_baseline-.5)<1e-12);
 CHECK(r.loss_candidate==0);
 CHECK(fabs(r.difference-.5)<1e-12);
 CHECK(r.candidate.coverage==.75);
 CHECK(r.candidate.unknown_recall==1);

 CHECK(lss_h24_observe_pair(
  &id,y,b,a,4,&r)==LSS_HO_OK&&r.difference<0);

 b[0]=8;

 CHECK(lss_h24_observe_pair(
  &id,y,a,b,4,&r)==LSS_HO_DATA);

 id.candidate_run=id.baseline_run;

 CHECK(lss_h24_observe_pair(
  &id,y,a,b,4,&r)==LSS_HO_ARGUMENT);

 puts("H24 ML observation PASS");
 return 0;
}
