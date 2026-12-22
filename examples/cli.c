#include "vmar_lss_expansion/expansion.h"
#include <stdio.h>
#include <string.h>
static void field(const char *s){putchar('"');for(;s&&*s;s++){if(*s=='"')putchar('"');putchar(*s);}putchar('"');}
static const char *validation(lss_exp_validation v){return v==LSS_EXP_VALIDATED?"validada_localmente":v==LSS_EXP_REVIEW?"requiere_revision":"rechazada";}
int main(int argc,char **argv){
 if(argc!=4&&argc!=5){fprintf(stderr,"Uso: lss_exp_cli RECURSOS TEXTO PREGUNTA [--candidates|--terms]\n");return 2;}
 if(argc==5&&strcmp(argv[4],"--candidates")&&strcmp(argv[4],"--terms"))return 2;
 lss_es_bundle *es=NULL;lss_exp_engine *e=NULL;lss_exp_result *r=NULL;lss_es_error err;
 if(lss_es_load(argv[1],&es,&err)){fprintf(stderr,"Recursos: %s\n",err.message);return 1;}
 int rc=1;
 if(lss_exp_create(es,&e)||lss_exp_analyze(e,argv[2],argv[3],NULL,NULL,&r)){fprintf(stderr,"Error de analisis\n");goto done;}
 if(argc==5&&!strcmp(argv[4],"--terms")){
  puts("term,category,frequency,recognized,weak");
  for(size_t i=0;i<lss_exp_term_count(r);i++){
   const lss_exp_term *t=lss_exp_term_at(r,i);field(t->term);putchar(',');field(t->category);
   printf(",%zu,%d,%d\n",t->frequency,t->recognized,t->weak);
  }
 }else{
  puts("origin,operator,destination,type,quality,sentence,start,end,focus,relevance,validation,weight,coverage,coupling,selected");
  for(size_t i=0;i<lss_exp_candidate_count(r);i++){
   const lss_exp_candidate *c=lss_exp_candidate_at(r,i);
   field(c->origin);putchar(',');field(c->operator_name);putchar(',');field(c->destination);putchar(',');
   field(c->type);putchar(',');field(c->quality);
   printf(",%zu,%zu,%zu,%zu,%.3f,",c->sentence,c->start,c->end,c->focus_count,c->relevance);
   field(validation(c->validation));printf(",%.3f,%zu,%.3f,%d\n",c->weight,c->coverage,c->coupling,c->selected);
  }
 }
 rc=0;
done:lss_exp_result_free(r);lss_exp_free(e);lss_es_free(es);return rc;
}
