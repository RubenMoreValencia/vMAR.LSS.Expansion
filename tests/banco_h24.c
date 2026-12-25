#include "vmar_lss_expansion/combinacion_h24.h"
#include "vmar_lss_expansion/observacion_h24.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <errno.h>

#define LIMIT 4096
#define FULL ((1u<<LSS_H24_DIM)-1u)

typedef struct {
 char id[64],doc[64],group[64];
 lss_h24_rule_result rule;
} record;

static record rec[LIMIT];
static lss_h24_row rows[LIMIT];

static int number(const char *s,double *v) {
 char *end=NULL;
 if(!s||!*s)return 0;
 errno=0;
 *v=strtod(s,&end);
 return !errno&&end&&!*end&&isfinite(*v);
}

static int read_rows(const char *path,size_t *count) {
 FILE *f=fopen(path,"r");
 if(!f)return 0;
 char line[4096];
 size_t n=0;

 while(fgets(line,sizeof line,f)) {
  if(n>=LIMIT){fclose(f);return 0;}
  char *fields[19];
  size_t k=0;
  char *p=strtok(line,"\t\r\n");
  while(p&&k<19){
   fields[k++]=p;
   p=strtok(NULL,"\t\r\n");
  }
  if(k!=19||p){fclose(f);return 0;}

  for(size_t j=0;j<3;j++)
   if(strlen(fields[j])>=64){fclose(f);return 0;}

  strcpy(rec[n].id,fields[0]);
  strcpy(rec[n].doc,fields[1]);
  strcpy(rec[n].group,fields[2]);

  double v[16];
  for(size_t j=0;j<16;j++)
   if(!number(fields[j+3],&v[j])){
    fclose(f);return 0;
   }

  if(v[0]<0||v[0]>2||floor(v[0])!=v[0]||
     v[1]<0||v[1]>1||floor(v[1])!=v[1]||
     v[2]<0||v[2]>7||floor(v[2])!=v[2]||
     v[3]!=FULL||
     v[14]<0||v[14]>7||floor(v[14])!=v[14]||
     v[15]<0||v[15]>1) {
   fclose(f);return 0;
  }

  rows[n].id=rec[n].id;
  rows[n].document=rec[n].doc;
  rows[n].group=rec[n].group;
  rows[n].split=(lss_h24_split)(int)v[0];
  rows[n].origin=(lss_h24_origin)(int)v[1];
  rows[n].label=(unsigned)v[2];
  rows[n].present=FULL;

  for(size_t j=0;j<LSS_H24_DIM;j++)
   rows[n].f[j]=v[4+j];

  rec[n].rule=(lss_h24_rule_result){
   (unsigned)v[14],v[15]
  };
  n++;
 }

 int ok=!ferror(f)&&n>0;
 fclose(f);
 *count=n;
 return ok;
}

int main(int argc,char **argv) {
 if(argc!=5){
  fprintf(stderr,"Uso: banco entrada.tsv pred.tsv metricas.tsv semilla\n");
  return 2;
 }

 double seed_value;
 if(!number(argv[4],&seed_value)||seed_value<0||
    seed_value>2147483647||floor(seed_value)!=seed_value)
  return 2;

 size_t n=0;
 if(!read_rows(argv[1],&n)||
    lss_h24_validate(rows,n)!=LSS_H24_OK){
  fprintf(stderr,"Datos invalidos o contaminacion de particiones\n");
  return 3;
 }

 lss_h24_proto *proto=NULL;
 lss_h24_mlp *mlp=NULL;

 if(lss_h24_proto_fit(rows,n,.8,.05,&proto)!=LSS_HP_OK||
    lss_h24_mlp_fit(rows,n,(uint64_t)seed_value,
      500,1,.55,.05,&mlp)!=LSS_HM_OK){
  lss_h24_proto_free(proto);
  lss_h24_mlp_free(mlp);
  fprintf(stderr,"Fallo de entrenamiento\n");
  return 4;
 }

 FILE *pred=fopen(argv[2],"w");
 FILE *met=fopen(argv[3],"w");
 if(!pred||!met){
  if(pred)fclose(pred);
  if(met)fclose(met);
  lss_h24_proto_free(proto);
  lss_h24_mlp_free(mlp);
  return 5;
 }

 fprintf(pred,"id\tsplit\tconfig\ttruth\tpred\n");
 fprintf(met,"split\tconfig\tmacro_f1\tcoverage\tunknown_recall");
 for(int j=0;j<8;j++)fprintf(met,"\tf%d",j);
 for(int j=0;j<64;j++)fprintf(met,"\tcm%d",j);
 fprintf(met,"\n");

 static unsigned truth[LIMIT],labels[LIMIT];
 int rc=0;

 for(int split=1;split<=2&&!rc;split++){
  for(int c=0;c<6&&!rc;c++){
   size_t used=0;

   for(size_t i=0;i<n;i++){
    if((int)rows[i].split!=split)continue;

    lss_h24_decision d;
    if(lss_h24_combine((lss_h24_config)c,
       rows[i].f,rows[i].present,
       &rec[i].rule,proto,mlp,&d)!=LSS_HC_OK){
     rc=6;break;
    }

    truth[used]=rows[i].label;
    labels[used]=d.label;
    used++;

    fprintf(pred,"%s\t%d\t%d\t%u\t%u\n",
     rec[i].id,split,c,rows[i].label,d.label);
   }

   if(rc||!used){rc=6;break;}

   lss_h24_metrics m;
   if(lss_h24_evaluate(truth,labels,used,&m)!=LSS_H24_OK){
    rc=7;break;
   }

   fprintf(met,"%d\t%d\t%.17g\t%.17g\t%.17g",
     split,c,m.macro_f1,m.coverage,m.unknown_recall);

   for(int j=0;j<8;j++)fprintf(met,"\t%.17g",m.f1[j]);

   for(int a=0;a<8;a++)
    for(int b=0;b<8;b++)
     fprintf(met,"\t%zu",m.confusion[a][b]);

   fprintf(met,"\n");
  }
 }

 double a,b;
 if(lss_h24_mlp_loss(mlp,&a,&b)==LSS_HM_OK)
  fprintf(stderr,"MLP seed=%.0f loss=%.8f -> %.8f\n",
    seed_value,a,b);

 if(ferror(pred)||ferror(met))rc=8;
 fclose(pred);fclose(met);
 lss_h24_proto_free(proto);
 lss_h24_mlp_free(mlp);
 return rc;
}
