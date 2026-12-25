#include "vmar_lss_expansion/experimento_h24.h"

#include <math.h>
#include <string.h>

static int name_ok(const char *s) {
 return s&&*s;
}

lss_h24_status lss_h24_validate(
 const lss_h24_row *r,size_t n) {

 if(!r||!n||n>100000)
  return LSS_H24_ARGUMENT;

 for(size_t i=0;i<n;i++) {

  if(!name_ok(r[i].id)||
     !name_ok(r[i].document)||
     !name_ok(r[i].group)||
     r[i].split<LSS_H24_TRAIN||
     r[i].split>LSS_H24_TEST||
     r[i].origin<LSS_H24_HUMAN||
     r[i].origin>LSS_H24_WEAK||
     r[i].label>=LSS_H24_CLASSES||
     r[i].present>=(1u<<LSS_H24_DIM)||
     (r[i].origin==LSS_H24_WEAK &&
      r[i].split!=LSS_H24_TRAIN))
   return LSS_H24_DATA;

  for(size_t j=0;j<LSS_H24_DIM;j++) {

   double v=r[i].f[j];

   if(!isfinite(v)||v<0||v>1||
      (!(r[i].present&(1u<<j))&&v!=0))
    return LSS_H24_DATA;
  }

  for(size_t j=0;j<i;j++) {

   if(!strcmp(r[i].id,r[j].id))
    return LSS_H24_DATA;

   if((!strcmp(r[i].document,r[j].document)||
       !strcmp(r[i].group,r[j].group)) &&
      r[i].split!=r[j].split)
    return LSS_H24_LEAKAGE;

   if(!strcmp(r[i].document,r[j].document)&&
       strcmp(r[i].group,r[j].group))
    return LSS_H24_DATA;
  }
 }

 return LSS_H24_OK;
}

lss_h24_status lss_h24_evaluate(
 const unsigned *truth,
 const unsigned *pred,
 size_t n,
 lss_h24_metrics *out) {

 if(!out)return LSS_H24_ARGUMENT;

 *out=(lss_h24_metrics){0};

 if(!truth||!pred||!n||n>100000)
  return LSS_H24_ARGUMENT;

 for(size_t i=0;i<n;i++)
  if(truth[i]>=LSS_H24_CLASSES||
     pred[i]>=LSS_H24_CLASSES)
   return LSS_H24_DATA;

 lss_h24_metrics m={0};
 m.total=n;

 for(size_t i=0;i<n;i++) {

  m.confusion[truth[i]][pred[i]]++;
  m.support[truth[i]]++;

  if(pred[i]!=7)m.accepted++;
  if(truth[i]==7)m.unknown++;
 }

 for(size_t k=0;k<LSS_H24_CLASSES;k++) {

  size_t predicted=0;

  for(size_t j=0;j<LSS_H24_CLASSES;j++)
   predicted+=m.confusion[j][k];

  double tp=(double)m.confusion[k][k];

  m.precision[k]=predicted?
   tp/(double)predicted:0;

  m.recall[k]=m.support[k]?
   tp/(double)m.support[k]:0;

  double den=m.precision[k]+m.recall[k];

  m.f1[k]=den?
   2*m.precision[k]*m.recall[k]/den:0;

  if(k<7)m.macro_f1+=m.f1[k]/7.0;
 }

 m.coverage=(double)m.accepted/(double)n;
 m.unknown_recall=m.recall[7];

 *out=m;

 return LSS_H24_OK;
}
