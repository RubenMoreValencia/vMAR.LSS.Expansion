#include "vmar_lss_expansion/relevancia.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include <math.h>
enum {MAX_ROWS=1024,LINE=2048,COLS=13};
typedef struct {char line[LINE];char *v[COLS];lss_rel_item item;unsigned label;int split;} row;
static row rows[MAX_ROWS];
static int integer(const char *s,unsigned long *v){
 if(!*s||*s=='-'||*s=='+')return 0;
 char *e;errno=0;*v=strtoul(s,&e,10);return !errno&&!*e;
}
static int parse(row *r){
 char *p=r->line;
 for(int i=0;i<COLS;i++){
  r->v[i]=p;char *t=strchr(p,'\t');
  if(i<COLS-1){if(!t)return 0;*t=0;p=t+1;}else if(t)return 0;
 }
 if(!*r->v[0]||!*r->v[1])return 0;
 r->split=!strcmp(r->v[2],"train")?0:!strcmp(r->v[2],"validation")?1:!strcmp(r->v[2],"test")?2:-1;
 if(r->split<0)return 0;
 unsigned long a[6];
 for(int j=0;j<6;j++)if(!integer(r->v[3+j],&a[j]))return 0;
 if(a[0]>1||a[1]>1||a[2]>1||a[3]>1)return 0;
 r->label=(unsigned)a[0];
 r->item=(lss_rel_item){r->v[0],r->v[1],(size_t)a[4],(size_t)a[5],(int)a[1],(int)a[2],(int)a[3],{0}};
 for(int j=0;j<4;j++){
  char *e;errno=0;double f=strtod(r->v[9+j],&e);
  if(errno||e==r->v[9+j]||*e||!isfinite(f)||f<0||f>1)return 0;
  r->item.f[j]=f;
 }
 lss_rel_result check;return lss_rel_rule(&r->item,&check)==LSS_REL_OK;
}
int main(int argc,char **argv){
 unsigned long seed;
 if(argc!=3||!integer(argv[2],&seed)){fprintf(stderr,"uso: lss_h17_eval datos.tsv semilla\n");return 2;}
 FILE *f=fopen(argv[1],"r");if(!f){perror("datos");return 2;}
 char header[LINE];
 if(!fgets(header,sizeof header,f)||strcmp(header,"id\tdoc\tsplit\tlabel\tevidence\tscope\tconflict\tstart\tend\tf0\tf1\tf2\tf3\n")){
  fprintf(stderr,"cabecera invalida\n");fclose(f);return 2;
 }
 size_t n=0,nt=0, nv=0,ne=0;int rc=2;
 while(n<MAX_ROWS&&fgets(rows[n].line,LINE,f)){
  char *s=rows[n].line;size_t len=strlen(s);
  if(!len||s[len-1]!='\n'){fprintf(stderr,"linea incompleta\n");goto done;}
  s[--len]=0;if(len&&s[len-1]=='\r')s[--len]=0;
  if(!parse(&rows[n])){fprintf(stderr,"fila invalida %zu\n",n+2);goto done;}
  for(size_t j=0;j<n;j++){
   if(!strcmp(rows[j].item.id,rows[n].item.id)||
    (!strcmp(rows[j].item.document,rows[n].item.document)&&rows[j].split!=rows[n].split)){
    fprintf(stderr,"id duplicado o documento en varios conjuntos\n");goto done;
   }
  }
  if(rows[n].split==0)nt++;else if(rows[n].split==1)nv++;else ne++;
  n++;
 }
 if(ferror(f)||(n==MAX_ROWS&&fgetc(f)!=EOF)||!nt||!nv||!ne||nt>LSS_REL_MAX_TRAIN)goto done;
 lss_rel_labeled train[LSS_REL_MAX_TRAIN];size_t k=0;
 for(size_t i=0;i<n;i++)if(rows[i].split==0)train[k++]=(lss_rel_labeled){rows[i].item,rows[i].label};
 lss_rel_model *model=NULL;
 if(lss_rel_fit(train,nt,(uint64_t)seed,&model)!=LSS_REL_OK){fprintf(stderr,"entrenamiento fallido\n");goto done;}
 puts("id\tdoc\tsplit\tlabel\tmethod\tscore\tdecision\treason\tstart\tend");
 for(size_t i=0;i<n;i++)if(rows[i].split!=0)for(int m=0;m<3;m++){
  lss_rel_result r;
  if(lss_rel_predict(model,(lss_rel_method)m,&rows[i].item,&r)!=LSS_REL_OK){lss_rel_free(model);goto done;}
  printf("%s\t%s\t%s\t%u\t%d\t%.17g\t%d\t%s\t%zu\t%zu\n",
   rows[i].item.id,rows[i].item.document,rows[i].v[2],rows[i].label,m,r.score,
   r.decision,r.reason,rows[i].item.start,rows[i].item.end);
 }
 lss_rel_free(model);rc=0;
done: fclose(f);return rc;
}
