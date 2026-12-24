#include "vmar_lss_expansion/relevancia.h"
#include <assert.h>
#include <math.h>
#include <stdio.h>
int main(void){
 lss_rel_item a={"a","doc1",0,8,1,1,0,{.9,.9,.9,.9}};
 lss_rel_item b={"b","doc2",1,9,1,1,0,{.1,.1,.1,.1}};
 lss_rel_labeled train[]={{a,1},{b,0}};
 lss_rel_model *m=NULL; lss_rel_result r;
 assert(lss_rel_fit(train,2,42,&m)==LSS_REL_OK&&m);
 for(int method=0;method<3;method++){
  assert(lss_rel_predict(m,(lss_rel_method)method,&a,&r)==LSS_REL_OK);
  assert(isfinite(r.score)&&r.score>=0&&r.score<=1);
  lss_rel_item q=a;q.evidence=0;
  assert(lss_rel_predict(m,(lss_rel_method)method,&q,&r)==LSS_REL_OK&&r.decision==LSS_REL_ABSTAIN);
  q=a;q.scope_ok=0;
  assert(lss_rel_predict(m,(lss_rel_method)method,&q,&r)==LSS_REL_OK&&r.decision==LSS_REL_ABSTAIN);
  q=a;q.conflict=1;
  assert(lss_rel_predict(m,(lss_rel_method)method,&q,&r)==LSS_REL_OK&&r.decision==LSS_REL_ABSTAIN);
 }
 lss_rel_free(m);m=NULL;
 a.f[0]=NAN;assert(lss_rel_rule(&a,&r)==LSS_REL_DATA);a.f[0]=.9;
 train[1].label=1;assert(lss_rel_fit(train,2,42,&m)==LSS_REL_DATA&&!m);
 train[1].label=0;train[1].item.id="a";
 assert(lss_rel_fit(train,2,42,&m)==LSS_REL_DATA&&!m);
 assert(lss_rel_rule(&a,&r)==LSS_REL_OK&&r.decision==LSS_REL_RELEVANT);
 puts("H17 contratos PASS");return 0;
}
