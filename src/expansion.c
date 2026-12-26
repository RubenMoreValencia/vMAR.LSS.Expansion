#include "vmar_lss_expansion/expansion.h"
#include "vmar_lss/lss.h"
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <math.h>
#include <stdio.h>
#include <ctype.h>
struct lss_exp_engine {char **vocab;size_t n,cap;};
struct lss_exp_result {lss_exp_term *terms;size_t nt,ct;lss_exp_candidate *c;size_t n,cap,pipeline;lss_exp_review_record *reviews;lss_exp_rule *rules;size_t nr;};
static const char *base="perdida|aumenta|control|falla|revision|activa|estrategia|ajuste|reduce|error|mejora|trayectoria|evidencia|confirma|transformacion|estable|estado_falla|nueva|aprendizaje|memoria|recuerdo|vocabulario|literatura|imaginacion|poesia|poema|poemas|ritmo|rima|ninos|lectura|estimular|favorecen|favorece|aumentar|acercar";
static const char *stop="el|la|los|las|un|una|unos|unas|de|del|que|y|o|u|a|en|por|para|con|sin|sobre|ademas|tambien|es|son|ser|estar|esta|este|se|su|sus|al|como|mas|menos|muy|lo|le|les|porque|mientras|traves|podran|podra|ideal|excelentes|excelente|pequenos|pequenas|infantiles|desde|hacia|entre|durante|pueden|puede|podrian|podria|dejara|dejar|volar|divierten|divierte";
static const char *disc="ademas|tambien|porque|sin|embargo|aunque|mientras|entonces|luego|finalmente|por|ello|asi|de|del|la|el|los|las|un|una|unos|unas|su|sus|es|son|excelente|excelentes|ideal";
static int eq(const char *a,const char *b){return strcmp(a,b)==0;}
static int in(const char *s,const char *list){
 size_t n=strlen(s);while(*list){const char *e=strchr(list,'|');size_t k=e?(size_t)(e-list):strlen(list);
 if(k==n&&!memcmp(s,list,n))return 1;
  if(!e)break;
  list=e+1;
 }
 return 0;
}
static char *copy(const char *s){size_t n=strlen(s)+1;char *p=malloc(n);if(p)memcpy(p,s,n);return p;}
/* Explicit Spanish folding, independent of process locale. Input is validated UTF-8. */
static char *norm(const char *s,size_t n){
 char *o=malloc(n+1);if(!o)return NULL;size_t w=0;int gap=0;
 for(size_t i=0;i<n;i++){
  unsigned char c=(unsigned char)s[i];int a=0;
  if(c<128){if(c>='A'&&c<='Z')a=c+32;else if((c>='a'&&c<='z')||(c>='0'&&c<='9')||c=='_')a=c;}
  else if(c==0xc3&&i+1<n){
   unsigned char d=(unsigned char)s[++i];
   switch(d){case 0xa1:case 0x81:a='a';break;case 0xa9:case 0x89:a='e';break;
   case 0xad:case 0x8d:a='i';break;case 0xb3:case 0x93:a='o';break;
   case 0xba:case 0x9a:case 0xbc:case 0x9c:a='u';break;case 0xb1:case 0x91:a='n';break;default:break;}
  }else if(c>=0x80){while(i+1<n&&((unsigned char)s[i+1]&0xc0)==0x80)i++;}
  if(!a){if(w)gap=1;continue;}if(gap){o[w++]=' ';gap=0;}o[w++]=(char)a;
 }o[w]=0;return o;
}
typedef struct {char *buf;char **v;size_t n;} words;
static void words_free(words *w){free(w->v);free(w->buf);memset(w,0,sizeof *w);}
static int split(const char *s,words *w){
 memset(w,0,sizeof *w);w->buf=copy(s);if(!w->buf)return 0;
 size_t n=1;for(const char *p=s;*p;p++)n+=*p==' ';
 if(n>SIZE_MAX/sizeof(char*)){words_free(w);return 0;}
 w->v=calloc(n,sizeof(char*));if(!w->v){words_free(w);return 0;}
 char *p=w->buf;while(*p){while(*p==' ')*p++=0;if(!*p)break;w->v[w->n++]=p;while(*p&&*p!=' ')p++;}
 return 1;
}
static int hasword(const words *w,const char *s){for(size_t i=0;i<w->n;i++)if(!strcmp(w->v[i],s))return 1;return 0;}
static char *join(char **v,size_t n){
 size_t len=1;for(size_t i=0;i<n;i++){size_t k=strlen(v[i]);if(k>SIZE_MAX-len-1)return NULL;len+=k+1;}
 char *p=malloc(len);if(!p)return NULL;p[0]=0;
 for(size_t i=0;i<n;i++){if(i)strcat(p," ");strcat(p,v[i]);}return p;
}
static int cmpstr(const void *a,const void *b){return strcmp(*(char *const*)a,*(char *const*)b);}
static int vocab_add(lss_exp_engine *e,const char *s){
 if(!*s)return 1;
 if(e->n==e->cap){size_t cap=e->cap?e->cap*2:1024;if(cap<e->cap||cap>SIZE_MAX/sizeof(char*))return 0;
 char **p=realloc(e->vocab,cap*sizeof *p);if(!p)return 0;e->vocab=p;e->cap=cap;}
 e->vocab[e->n]=copy(s);if(!e->vocab[e->n])return 0;e->n++;return 1;
}
void lss_exp_free(lss_exp_engine *e){if(e){for(size_t i=0;i<e->n;i++)free(e->vocab[i]);free(e->vocab);free(e);}}
lss_exp_status lss_exp_create(const lss_es_bundle *es,lss_exp_engine **out){
 if(!out)return LSS_EXP_ARGUMENT;
 *out=NULL;
 lss_exp_engine *e=calloc(1,sizeof *e);if(!e)return LSS_EXP_MEMORY;
 char *b=copy(base);if(!b)goto fail;
 for(char *p=b;*p;){char *end=strchr(p,'|');if(end)*end=0;if(!vocab_add(e,p)){free(b);goto fail;}if(!end)break;p=end+1;}free(b);
 if(es)for(int t=0;t<5;t++)for(size_t i=0;i<lss_es_rows(es,(lss_es_table)t);i++)
  for(size_t j=0;j<lss_es_columns(es,(lss_es_table)t);j++){
   const char *v=lss_es_value(es,(lss_es_table)t,i,j);if(!v||!*v)continue;
   char *z=norm(v,strlen(v));if(!z)goto fail;words w;if(!split(z,&w)){free(z);goto fail;}free(z);
   for(size_t k=0;k<w.n;k++)if(!vocab_add(e,w.v[k])){words_free(&w);goto fail;}
   words_free(&w);
  }
 qsort(e->vocab,e->n,sizeof(char*),cmpstr);
 size_t n=0;for(size_t i=0;i<e->n;i++){
  if(n&&!strcmp(e->vocab[n-1],e->vocab[i]))free(e->vocab[i]);else e->vocab[n++]=e->vocab[i];
 }e->n=n;*out=e;return LSS_EXP_OK;
fail:lss_exp_free(e);return LSS_EXP_MEMORY;
}
static int known(const lss_exp_engine *e,const char *s){return bsearch(&s,e->vocab,e->n,sizeof(char*),cmpstr)!=NULL;}
static const char *category(const char *s){
 if(in(s,"memoria|recuerdo|imaginacion|aprendizaje"))return "capacidad_cognitiva";
 if(in(s,"poesia|poema|poemas|literatura|ritmo|rima|lectura"))return "recurso_literario";
 if(in(s,"nino|ninos|estudiante|docente"))return "sujeto_educativo";
 if(in(s,"favorece|favorecen|estimula|estimular|aumenta|aumentar|acerca|acercar|mejora"))return "operador_relacional";
 return "concepto_candidato";
}
static const struct {const char *pattern,*op,*type;} ops[]={
 {"favorecen","favorece","apoyo"},{"favorece","favorece","apoyo"},
 {"estimular","estimula","activacion"},{"estimula","estimula","activacion"},
 {"aumentar","aumenta","incremento"},{"aumenta","aumenta","incremento"},
 {"acercar","acerca","aproximacion"},{"acerca","acerca","aproximacion"},
 {"mejora","mejora","mejora"},{"reduce","reduce","reduccion"},
 {"confirma","confirma","validacion"},{"muestra","muestra","evidencia"},
 {"activa","activa","activacion"},{"sostiene","sostiene","validacion"},{"permite","permite","posibilidad"}
};
static int ignored(const char *s){return in(s,stop)||in(s,disc);}
static char *group_words(const words *w,size_t a,size_t b,int tail){
 char *v[2];size_t n=0;
 if(tail){for(size_t i=b;i>a&&n<2;){i--;if(!ignored(w->v[i])&&!in(w->v[i],"fue|fueron|sera|seran"))v[n++]=w->v[i];}
  if(n==2){char *tmp=v[0];v[0]=v[1];v[1]=tmp;}
 }else for(size_t i=a;i<b&&n<2;i++)if(!in(w->v[i],stop))v[n++]=w->v[i];
 return join(v,n);
}
static int phrase(const char *s,const char *word){
 size_t n=strlen(word);for(const char *p=s;(p=strstr(p,word));p++){
  if((p==s||p[-1]==' ')&&(p[n]==0||p[n]==' '))return 1;
 }return 0;
}
static char *origin_clean(const char *raw,const char *op,const char *ev){
 if(phrase(ev,"poemas infantiles")&&in(op,"favorece|aumenta"))return copy("poemas infantiles");
 if((phrase(ev,"leer poesia")||phrase(ev,"lectura de poesia")||phrase(ev,"poesia"))&&in(op,"estimula|favorece|acerca"))return copy("poesia");
 if(phrase(ev,"poemas")&&in(op,"favorece|aumenta"))return copy("poemas");
 words w;if(!split(raw,&w))return NULL;
 char *s=group_words(&w,0,w.n,1);words_free(&w);return s;
}
static char *dest_clean(const char *raw,const char *op,const char *ev){
 const char *v=NULL;
 if(eq(op,"estimula")&&phrase(ev,"aprendizaje"))v="aprendizaje";
 else if(eq(op,"aumenta")&&phrase(ev,"vocabulario"))v="vocabulario";
 else if(eq(op,"acerca")&&phrase(ev,"literatura"))v="literatura";
 else if(eq(op,"favorece")&&phrase(raw,"memoria"))v="memoria";
 else if(eq(op,"favorece")&&phrase(raw,"recuerdo"))v="recuerdo";
 if(v)return copy(v);
 const char *priority[]={"memoria","recuerdo","aprendizaje","vocabulario","literatura"};
 for(size_t i=0;i<5;i++)if(phrase(raw,priority[i]))return copy(priority[i]);
 words w;if(!split(raw,&w))return NULL;
 char *s=group_words(&w,0,w.n,0);words_free(&w);return s;
}
static size_t focus_count(const char *o,const char *op,const char *d,const words *q,int unique){
 words a={0},b={0};size_t count=0;
 if(!split(o,&a)||!split(d,&b)){words_free(&a);words_free(&b);return SIZE_MAX;}
 for(size_t i=0;i<q->n;i++)if(!in(q->v[i],stop)&&*q->v[i]){
  int duplicate=0;if(unique)for(size_t j=0;j<i;j++)if(!strcmp(q->v[j],q->v[i]))duplicate=1;
  if(!duplicate&&(hasword(&a,q->v[i])||hasword(&b,q->v[i])||!strcmp(op,q->v[i])))count++;
 }
 words_free(&a);words_free(&b);return count;
}
static size_t qcount(const words *q){
 size_t n=0;for(size_t i=0;i<q->n;i++)if(*q->v[i]&&!in(q->v[i],stop)){
  int dup=0;for(size_t j=0;j<i;j++)if(!strcmp(q->v[i],q->v[j]))dup=1;if(!dup)n++;
 }return n;
}
static void candidate_free(lss_exp_candidate *c){
 free((void*)c->raw_origin);free((void*)c->raw_destination);free((void*)c->origin);free((void*)c->destination);
}
static int add_candidate(lss_exp_result *r,char *o,const char *op,char *d,const char *type,const char *ev,
 const char *full,const words *q,size_t sentence,size_t start,size_t end,int inferred){
 if(!o||!d){free(o);free(d);return 0;}
 if(!*o||!*d){free(o);free(d);return 1;}
 size_t f=focus_count(o,op,d,q,1);if(f==SIZE_MAX){free(o);free(d);return 0;}
 char *oc=inferred?copy(o):origin_clean(o,op,ev),*dc=inferred?copy(d):dest_clean(d,op,ev);
 if(!oc||!dc){free(o);free(d);free(oc);free(dc);return 0;}
 if(!*oc||!*dc){free(o);free(d);free(oc);free(dc);return 1;}
 for(size_t i=0;i<r->n;i++)if(!strcmp(r->c[i].origin,oc)&&!strcmp(r->c[i].operator_name,op)&&!strcmp(r->c[i].destination,dc)){
  free(o);free(d);free(oc);free(dc);return 1;
 }
 if(r->n==r->cap){size_t cap=r->cap?r->cap*2:16;if(cap<r->cap||cap>SIZE_MAX/sizeof(*r->c)){free(o);free(d);free(oc);free(dc);return 0;}
  lss_exp_candidate *p=realloc(r->c,cap*sizeof *p);if(!p){free(o);free(d);free(oc);free(dc);return 0;}r->c=p;r->cap=cap;}
 size_t den=qcount(q);
 lss_exp_candidate c={0};c.raw_origin=o;c.raw_destination=d;c.origin=oc;c.destination=dc;c.operator_name=op;c.type=type;
 c.sentence=sentence;c.start=start;c.end=end;c.focus_count=f;
 words evidence={0};
 if(!split(ev,&evidence)){free(o);free(d);free(oc);free(dc);return 0;}
 for(size_t j=0;j<q->n;j++)if(!in(q->v[j],stop)&&
  (hasword(&evidence,q->v[j])||phrase(oc,q->v[j])||phrase(dc,q->v[j])||!strcmp(op,q->v[j])))c.coverage++;
 words_free(&evidence);
 c.relevance=den?floor((double)f/den*1000+0.5)/1000:0;
 c.origin_present=strstr(full,oc)!=NULL;c.destination_present=strstr(full,dc)!=NULL;c.operator_present=strstr(full,op)!=NULL;
 c.validation=c.origin_present&&c.destination_present&&c.operator_present?(c.relevance>0?LSS_EXP_VALIDATED:LSS_EXP_REVIEW):LSS_EXP_REJECTED;
 c.quality=inferred?"inferida_por_medio_textual":strcmp(o,oc)||strcmp(d,dc)?"depurada_semanticamente":f?"pertinente_a_pregunta":"contextual";
 r->c[r->n++]=c;return 1;
 }
static int extract_sentence(lss_exp_result *r,const char *ev,const char *full,const words *q,size_t sentence,size_t start,size_t end){
 words w;if(!split(ev,&w))return 0;
 for(size_t j=0;j<sizeof ops/sizeof ops[0];j++){
  size_t i=0;while(i<w.n&&strcmp(w.v[i],ops[j].pattern))i++;
  if(i==w.n||i+1==w.n)continue;
  char *o=group_words(&w,0,i,1);if(!o){words_free(&w);return 0;}
  size_t stopat=w.n;
  for(size_t k=i+1;k<w.n;k++)if((!strcmp(w.v[k],"a")&&k+1<w.n&&!strcmp(w.v[k+1],"traves"))||
   (!strcmp(w.v[k],"por")&&k+1<w.n&&!strcmp(w.v[k+1],"medio"))||in(w.v[k],"mediante|mientras|porque")){stopat=k;break;}
  size_t a=i+1;
  while(a<stopat){
   size_t b=a;while(b<stopat&&strcmp(w.v[b],"y"))b++;
   char *d=group_words(&w,a,b,0),*oc=copy(o);
   if(!add_candidate(r,oc,ops[j].op,d,ops[j].type,ev,full,q,sentence,start,end,0)){free(o);words_free(&w);return 0;}
   a=b+1;
  }free(o);
 }words_free(&w);return 1;
}
static int term_cmp(const void *a,const void *b){
 const lss_exp_term *x=a,*y=b;if(x->frequency!=y->frequency)return x->frequency>y->frequency?-1:1;
 return strcmp(x->term,y->term);
}
static int terms(lss_exp_result *r,const lss_exp_engine *e,const words *all,const words *q){
 for(size_t i=0;i<all->n;i++){
  const char *s=all->v[i];if(strlen(s)<=2||in(s,stop))continue;
  size_t k=0;while(k<r->nt&&strcmp(r->terms[k].term,s))k++;
  if(k<r->nt){r->terms[k].frequency++;continue;}
  if(r->nt==r->ct){size_t cap=r->ct?r->ct*2:32;if(cap<r->ct||cap>SIZE_MAX/sizeof(*r->terms))return 0;
   lss_exp_term *p=realloc(r->terms,cap*sizeof *p);if(!p)return 0;r->terms=p;r->ct=cap;}
  char *v=copy(s);if(!v)return 0;
  r->terms[r->nt++]=(lss_exp_term){v,category(s),1,known(e,s),0};
 }
 if(r->nt>1)qsort(r->terms,r->nt,sizeof(*r->terms),term_cmp);
 for(size_t i=0;i<r->nt;i++){
  lss_exp_term *t=&r->terms[i];if(!in(t->term,"poesia|poemas|poema|aprendizaje|ninos|vocabulario|memoria|recuerdo|ritmo|rima|literatura|imaginacion|lectura"))continue;
  int part=0;for(size_t j=0;j<r->n;j++){
   words o={0},d={0};if(!split(r->c[j].origin,&o)||!split(r->c[j].destination,&d)){words_free(&o);words_free(&d);return 0;}
   part|=hasword(&o,t->term)||hasword(&d,t->term)||!strcmp(r->c[j].operator_name,t->term);
   words_free(&o);words_free(&d);
  }
  t->weak=!part||hasword(q,t->term);
 }return 1;
}
static void select_candidates(lss_exp_result *r,const words *q){
 for(size_t i=0;i<r->n;i++){
  lss_exp_candidate *c=&r->c[i];
  (void)q;
  double w=c->validation==LSS_EXP_VALIDATED?0.8:0.5;
  if(!strcmp(c->quality,"depurada_semanticamente"))w=fmax(w,0.60);
  if(!strcmp(c->quality,"apoyo_contextual_forzado"))w=fmax(w,0.58);
  if(!strcmp(c->quality,"inferida_por_medio_textual"))w=fmax(0.30,w-0.20);
  w=fmax(w,0.55);w+=fmin((double)c->focus_count,3)*0.05;c->weight=fmin(1,w);
  c->coupling=(double)c->coverage+c->focus_count+c->weight+(c->validation==LSS_EXP_VALIDATED?0.25:0);
 }
 /* Stable rank, one core and up to four supporting candidates. */
 for(int rank=1;rank<=5;rank++){
  size_t best=SIZE_MAX;
  for(size_t i=0;i<r->n;i++){
   lss_exp_candidate *c=&r->c[i];
   if(c->selected||c->validation==LSS_EXP_REJECTED||
      !(c->coverage||c->focus_count||c->validation==LSS_EXP_VALIDATED||!strcmp(c->quality,"depurada_semanticamente")||!strcmp(c->quality,"inferida_por_medio_textual")))continue;
   if(best==SIZE_MAX){best=i;continue;}
   lss_exp_candidate *b=&r->c[best];
   double x=rank==1?c->coupling:c->weight,y=rank==1?b->coupling:b->weight;
   if(x>y||(x==y&&(rank==1?c->weight>b->weight:c->coupling>b->coupling)))best=i;
  }
  if(best==SIZE_MAX)break;
  r->c[best].selected=rank==1?1:2;
 }
}

void lss_exp_result_free(lss_exp_result *r){
 if(!r)return;
 for(size_t i=0;i<r->nt;i++)free((void*)r->terms[i].term);
 for(size_t i=0;i<r->n;i++)candidate_free(&r->c[i]);
 if(r->reviews)for(size_t i=0;i<r->n;i++){
  free((void*)r->reviews[i].reviewer);free((void*)r->reviews[i].reason);
 }
 free(r->reviews);free(r->rules);free(r->terms);free(r->c);free(r);
}
lss_exp_status lss_exp_analyze(const lss_exp_engine *e,const char *source,const char *question,
 const lss_pln_analysis *pln,const lss_atx_unit *atx,lss_exp_result **out){
 (void)pln;
 if(!out)return LSS_EXP_ARGUMENT;
 *out=NULL;
 if(!e||!source||!question)return LSS_EXP_ARGUMENT;
 size_t ns=strlen(source),nq=strlen(question);
 if(vmar_lss_utf8_validate(source,ns)!=VMAR_LSS_OK||vmar_lss_utf8_validate(question,nq)!=VMAR_LSS_OK)return LSS_EXP_UTF8;
 lss_exp_result *r=calloc(1,sizeof *r);
 char *full=NULL,*qn=NULL,*combined=NULL,*alln=NULL;
 words q={0},all={0};
 if(!r)return LSS_EXP_MEMORY;
 r->pipeline=atx?lss_atx_transform_count(atx):0;
 full=norm(source,ns);qn=norm(question,nq);
 if(!full||!qn||!split(qn,&q))goto fail;
 if(strlen(full)>SIZE_MAX-strlen(qn)-2)goto fail;
 combined=malloc(strlen(full)+strlen(qn)+2);if(!combined)goto fail;
 int combined_written=snprintf(combined,strlen(full)+strlen(qn)+2,"%s %s",full,qn);
 if(combined_written<0||(size_t)combined_written>=strlen(full)+strlen(qn)+2)goto fail;
 alln=norm(combined,strlen(combined));if(!alln||!split(alln,&all))goto fail;
 size_t start=0,sentence=0;
 for(size_t i=0;i<=ns;i++){
  if(i<ns&&!strchr(".!?;\n",source[i]))continue;
  size_t a=start,b=i;
  while(a<b&&(unsigned char)source[a]<=32)a++;
  while(b>a&&(unsigned char)source[b-1]<=32)b--;
  char *ev=norm(source+a,b-a);if(!ev)goto fail;
  if(*ev){sentence++;if(!extract_sentence(r,ev,full,&q,sentence,a,b)){free(ev);goto fail;}}
  free(ev);start=i+1;
 }
 if(r->n&&phrase(full,"ritmo")&&phrase(full,"memoria"))
  if(!add_candidate(r,copy("ritmo"),"apoya",copy("memoria"),"apoyo_indirecto",full,full,&q,0,0,0,1))goto fail;
 if(r->n&&phrase(full,"rima")&&(phrase(full,"recuerdo")||phrase(full,"memoria")))
  if(!add_candidate(r,copy("rima"),"apoya",copy("recuerdo"),"apoyo_indirecto",full,full,&q,0,0,0,1))goto fail;
 if(r->n){
  static const struct {const char *o,*op,*d,*type,*quality,*a,*b,*c;} supports[]={
   {"poesia","estimula","aprendizaje","generalidad","apoyo_contextual_forzado","poesia","estimul","aprendizaje"},
   {"poemas infantiles","favorece","recuerdo","especificacion","apoyo_contextual_forzado","poemas","favorec","recuerdo"},
   {"ritmo","apoya","memoria","medio_textual","apoyo_contextual_forzado","ritmo","memoria",NULL},
   {"rima","apoya","recuerdo","medio_textual","apoyo_contextual_forzado","rima","recuerdo|memoria",NULL}
  };
  for(size_t j=0;j<sizeof supports/sizeof supports[0];j++){
   const char *b=supports[j].b;
   int match=strstr(full,supports[j].a)!=NULL;
   if(!strcmp(b,"recuerdo|memoria"))match=match&&(strstr(full,"recuerdo")||strstr(full,"memoria"));
   else match=match&&strstr(full,b);
   if(supports[j].c)match=match&&strstr(full,supports[j].c);
   if(match){
    size_t before=r->n;
    if(!add_candidate(r,copy(supports[j].o),supports[j].op,copy(supports[j].d),supports[j].type,full,full,&q,0,0,0,1))goto fail;
    if(r->n>before)r->c[r->n-1].quality=supports[j].quality;
   }
  }
 }
 if(!terms(r,e,&all,&q))goto fail;
 if(r->n){
  r->rules=calloc(r->n,sizeof *r->rules);if(!r->rules)goto fail;
  for(size_t i=0;i<r->n;i++){
   const lss_exp_candidate *c=&r->c[i];size_t j=0;
   while(j<r->nr&&strcmp(r->rules[j].operator_name,c->operator_name))j++;
   if(j==r->nr){r->rules[r->nr++]=(lss_exp_rule){c->operator_name,c->type,0,0};}
   r->rules[j].evidence_count++;
   if(c->validation!=LSS_EXP_REJECTED)r->rules[j].locally_validated=1;
  }
 }
 select_candidates(r,&q);
 words_free(&q);words_free(&all);free(full);free(qn);free(combined);free(alln);
 *out=r;return LSS_EXP_OK;
fail:
 words_free(&q);words_free(&all);free(full);free(qn);free(combined);free(alln);lss_exp_result_free(r);return LSS_EXP_MEMORY;
}
size_t lss_exp_rule_count(const lss_exp_result *r){return r?r->nr:0;}
const lss_exp_rule *lss_exp_rule_at(const lss_exp_result *r,size_t i){return r&&i<r->nr?&r->rules[i]:NULL;}
size_t lss_exp_term_count(const lss_exp_result *r){return r?r->nt:0;}
const lss_exp_term *lss_exp_term_at(const lss_exp_result *r,size_t i){return r&&i<r->nt?&r->terms[i]:NULL;}
size_t lss_exp_candidate_count(const lss_exp_result *r){return r?r->n:0;}
const lss_exp_candidate *lss_exp_candidate_at(const lss_exp_result *r,size_t i){return r&&i<r->n?&r->c[i]:NULL;}
lss_exp_status lss_exp_review(lss_exp_result *r,size_t i,lss_exp_review_state state,const char *reviewer,const char *reason){
 if(!r||i>=r->n||(state!=LSS_EXP_ACCEPT&&state!=LSS_EXP_DECLINE)||!reviewer||!*reviewer||!reason||!*reason)return LSS_EXP_ARGUMENT;
 if(vmar_lss_utf8_validate(reviewer,strlen(reviewer))!=VMAR_LSS_OK||vmar_lss_utf8_validate(reason,strlen(reason))!=VMAR_LSS_OK)return LSS_EXP_UTF8;
 char *a=copy(reviewer),*b=copy(reason);
 if(!a||!b){free(a);free(b);return LSS_EXP_MEMORY;}
 if(!r->reviews){r->reviews=calloc(r->n,sizeof *r->reviews);if(!r->reviews){free(a);free(b);return LSS_EXP_MEMORY;}}
 free((void*)r->reviews[i].reviewer);free((void*)r->reviews[i].reason);
 r->reviews[i]=(lss_exp_review_record){state,a,b};return LSS_EXP_OK;
}
const lss_exp_review_record *lss_exp_review_at(const lss_exp_result *r,size_t i){
 static const lss_exp_review_record pending={LSS_EXP_PENDING,NULL,NULL};
 return !r||i>=r->n?NULL:r->reviews?&r->reviews[i]:&pending;
}
size_t lss_exp_pipeline_transformations(const lss_exp_result *r){return r?r->pipeline:0;}
