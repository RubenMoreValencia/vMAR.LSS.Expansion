#include "vmar_lss_expansion/expansion.h"
#include <stdio.h>
#include <string.h>
#define CHECK(x) do{if(!(x)){fprintf(stderr,"FAIL line %d: %s\n",__LINE__,#x);return 1;}}while(0)
int main(int argc,char **argv){
 CHECK(argc==2);
 lss_es_bundle *es=NULL;lss_es_error err;lss_exp_engine *e=NULL;lss_exp_result *r=NULL;
 CHECK(lss_es_load(argv[1],&es,&err)==LSS_ES_OK);
 CHECK(lss_exp_create(es,&e)==LSS_EXP_OK);
 CHECK(lss_exp_analyze(e,"La evidencia confirma la mejora.","¿Qué confirma la evidencia?",NULL,NULL,&r)==LSS_EXP_OK);
 CHECK(lss_exp_candidate_count(r)==1);
 const lss_exp_candidate *c=lss_exp_candidate_at(r,0);
 CHECK(!strcmp(c->origin,"evidencia")&&!strcmp(c->operator_name,"confirma")&&!strcmp(c->destination,"mejora"));
 CHECK(c->validation==LSS_EXP_VALIDATED&&c->selected==1&&c->end>c->start);
 CHECK(lss_exp_rule_count(r)==1);
 CHECK(lss_exp_rule_at(r,0)->evidence_count==1&&lss_exp_rule_at(r,0)->locally_validated);
 CHECK(lss_exp_review_at(r,0)->state==LSS_EXP_PENDING);
 CHECK(lss_exp_review(r,0,LSS_EXP_ACCEPT,"Revisor","Evidencia textual verificada")==LSS_EXP_OK);
 CHECK(lss_exp_review_at(r,0)->state==LSS_EXP_ACCEPT);
 CHECK(lss_exp_review(r,0,LSS_EXP_DECLINE,"","Motivo")==LSS_EXP_ARGUMENT);
 CHECK(lss_exp_review_at(r,0)->state==LSS_EXP_ACCEPT);
 CHECK(lss_exp_candidate_at(r,1)==NULL);
 lss_exp_result_free(r);r=NULL;
 CHECK(lss_exp_analyze(e,"\xff","",NULL,NULL,&r)==LSS_EXP_UTF8&&r==NULL);
 CHECK(lss_exp_analyze(e,"","",NULL,NULL,&r)==LSS_EXP_OK);
 CHECK(lss_exp_candidate_count(r)==0&&lss_exp_term_count(r)==0);
 lss_exp_result_free(r);r=NULL;
 CHECK(lss_exp_analyze(e,"La evidencia confirma la mejora. La estrategia activa la memoria.","¿Qué mejora?",NULL,NULL,&r)==LSS_EXP_OK);
 CHECK(lss_exp_candidate_count(r)==2);
 for(size_t i=0;i<2;i++){c=lss_exp_candidate_at(r,i);CHECK(c->end>c->start&&c->weight<=1);}
 lss_exp_result_free(r);r=NULL;
 CHECK(lss_exp_analyze(e,"La poesía favorece la memoria a través del ritmo.","¿Qué favorece la memoria?",NULL,NULL,&r)==0);
 int indirect=0;
 for(size_t i=0;i<lss_exp_candidate_count(r);i++){
  c=lss_exp_candidate_at(r,i);
  if(!strcmp(c->origin,"ritmo")&&!strcmp(c->operator_name,"apoya")){
   indirect=1;CHECK(c->validation==LSS_EXP_REJECTED&&c->selected==0);
  }
 }
 CHECK(indirect);lss_exp_result_free(r);r=NULL;
 lss_lex_engine *lex=NULL;lss_pln_engine *p=NULL;lss_pln_analysis *pa=NULL;
 lss_udtmt_unit *u=NULL;lss_atx_unit *at=NULL;
 const char *txt="La evidencia confirma la mejora.";
 CHECK(lss_lex_create(es,LSS_LEX_LEGACY_ES,&lex)==0);
 CHECK(lss_pln_create(lex,es,&p)==0);
 CHECK(lss_pln_analyze(p,txt,"Que cambia",&pa)==0);
 CHECK(lss_udtmt_create(txt,pa,&u)==0);
 CHECK(lss_atx_create(txt,"h08-test",u,&at)==0);
 CHECK(lss_exp_analyze(e,txt,"Que cambia",pa,at,&r)==0);
 CHECK(lss_exp_pipeline_transformations(r)==lss_atx_transform_count(at));
 lss_exp_result_free(r);lss_atx_free(at);lss_udtmt_free(u);
 lss_pln_analysis_free(pa);lss_pln_free(p);lss_lex_free(lex);
 lss_exp_free(e);lss_es_free(es);
 puts("LSS-H08 contratos PASS");return 0;
}
