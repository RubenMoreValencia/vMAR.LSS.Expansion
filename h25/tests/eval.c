#include "h25.h"
#include <stdlib.h>
#include <stdio.h>
int main(int argc,char **argv) {
 if(argc!=5) return 2;
 h25_store *s=NULL; if(h25_create(&s)!=H25_OK) return 3;
 h25_stock x={.id="s",.document="d",.key="k",.revision=1,.start=0,.end=1,.activation=atof(argv[1])};
 h25_status a=h25_add_stock(s,&x);
 if(a==H25_OK) a=h25_step(s,"s",1,atof(argv[2]),atof(argv[3]),atof(argv[4]));
 if(a==H25_OK) printf("%.17g\n",h25_stock_at(s,0)->activation);
 else printf("ERROR\n");
 h25_free(s); return 0;
}
