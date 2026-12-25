#include "h25.h"
#ifdef NDEBUG
#undef NDEBUG
#endif
#include <assert.h>
#include <math.h>
#include <stdio.h>
#include <string.h>
int main(void) {
 h25_store *s=NULL; assert(h25_create(&s)==H25_OK);
 h25_stock a={.id="s1",.document="doc",.key="rel",.revision=1,.start=0,.end=4,.activation=1};
 assert(h25_add_stock(s,&a)==H25_OK);
 assert(h25_add_stock(s,&a)==H25_DUP);
 assert(h25_step(s,"s1",1,0.2,0.1,0.1)==H25_OK);
 assert(fabs(h25_stock_at(s,0)->activation-1)<1e-12);
 assert(h25_step(s,"s1",1,0,0,0)==H25_STATE);
 assert(h25_step(s,"s1",2,0,5,0)==H25_ARG);
 assert(h25_stock_at(s,0)->tick==1);
 h25_candidate c={.id="c1",.document="doc",.origin="a",.op="explica",.destination="b",
 .revision=1,.start=0,.end=4,.depth=1,.score=0.7,.evidence=1};
 assert(h25_propose(s,&c,2)==H25_OK);
 assert(h25_propose(s,&c,2)==H25_DUP);
 assert(h25_transition(s,"c1",H25_INTEGRATED,"r","x")==H25_STATE);
 assert(h25_transition(s,"c1",H25_EVALUATED,"motor","evaluacion")==H25_OK);
 assert(h25_transition(s,"c1",H25_SELECTED,"motor","seleccion")==H25_OK);
 assert(h25_transition(s,"c1",H25_CURATED,"revisor","evidencia revisada")==H25_OK);
 assert(h25_transition(s,"c1",H25_INTEGRATED,"revisor","registro explicito")==H25_OK);
 assert(h25_event_count(s)==4);
 const char *nodes[]={"a","b"}; double m[4],sum; size_t path[]={0};
 assert(h25_matrix(s,nodes,2,m,4)==H25_OK && fabs(m[1]-.7)<1e-12);
 assert(h25_path(s,path,1,&sum)==H25_OK && fabs(sum-.7)<1e-12);
 c.id[1]='2'; c.conflict=1;
 assert(h25_propose(s,&c,2)==H25_DUP);
 strcpy(c.id,"c2"); strcpy(c.document,"otro");
 assert(h25_propose(s,&c,2)==H25_OK);
 assert(h25_transition(s,"c2",H25_EVALUATED,"motor","evaluacion")==H25_OK);
 assert(h25_transition(s,"c2",H25_SELECTED,"motor","seleccion")==H25_STATE);
 assert(h25_transition(s,"c2",H25_PENDING,"motor","contradiccion")==H25_OK);
 assert(h25_assess(s,"c2",1,0,"revisor","contradiccion resuelta")==H25_OK);
 assert(h25_transition(s,"c2",H25_SELECTED,"motor","seleccion")==H25_OK);
 h25_free(s); puts("H25 contracts PASS"); return 0;
}
