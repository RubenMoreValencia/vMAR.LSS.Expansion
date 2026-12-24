#include "vmar_lss_expansion/relevancia.h"
#include <stdio.h>
#include <string.h>
#define CHECK(x) do {if(!(x)){fprintf(stderr,"H17 pipeline FAIL %d\n",__LINE__);return 1;}}while(0)
int main(int argc,char **argv){
 CHECK(argc==2);
 lss_es_bundle *es=NULL;lss_es_error err;lss_exp_engine *engine=NULL;lss_exp_result *result=NULL;
 const char *source="La evidencia confirma la mejora.";
 CHECK(lss_es_load(argv[1],&es,&err)==LSS_ES_OK);
 CHECK(lss_exp_create(es,&engine)==LSS_EXP_OK);
 CHECK(lss_exp_analyze(engine,source,"Que confirma la evidencia",NULL,NULL,&result)==LSS_EXP_OK);
 CHECK(lss_exp_candidate_count(result)>0);
 const lss_exp_candidate *c=lss_exp_candidate_at(result,0);
 lss_rel_item x;lss_rel_result r;
 CHECK(lss_rel_from_candidate(c,source,"rel1","doc1",2,.9,.9,1,0,&x)==LSS_REL_OK);
 CHECK(x.evidence&&x.end<=strlen(source));
 CHECK(lss_rel_rule(&x,&r)==LSS_REL_OK);
 CHECK(lss_rel_from_candidate(c,"","rel1","doc1",2,.9,.9,1,0,&x)==LSS_REL_DATA);
 CHECK(lss_rel_from_candidate(c,source,"rel1","doc1",2,.9,.9,0,0,&x)==LSS_REL_OK);
 CHECK(lss_rel_rule(&x,&r)==LSS_REL_OK&&r.decision==LSS_REL_ABSTAIN);
 lss_exp_result_free(result);lss_exp_free(engine);lss_es_free(es);
 puts("H17 expansion evidencia PASS");return 0;
}
