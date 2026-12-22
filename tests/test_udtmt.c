#include "vmar_lss_udtmt/udtmt.h"
#include <stdio.h>
#include <string.h>
#include <math.h>
#define CHECK(x) do{if(!(x)){fprintf(stderr,"FAIL line %d: %s\n",__LINE__,#x);return 1;}}while(0)
int main(int argc,char **argv){
 CHECK(argc==2);lss_es_bundle *es=NULL;lss_lex_engine *lex=NULL;lss_pln_engine *p=NULL;
 lss_pln_analysis *a=NULL;lss_udtmt_unit *u=NULL;lss_es_error err;
 CHECK(lss_es_load(argv[1],&es,&err)==LSS_ES_OK);
 CHECK(lss_lex_create(es,LSS_LEX_LEGACY_ES,&lex)==LSS_LEX_OK);
 CHECK(lss_pln_create(lex,es,&p)==LSS_PLN_OK);
 const char *text="La evidencia confirma la mejora del proceso. La memoria conserva el estado.";
 CHECK(lss_pln_analyze(p,text,"¿Qué cambia en el texto?",&a)==LSS_PLN_OK);
 CHECK(lss_udtmt_create(text,a,&u)==LSS_UDTMT_OK);
 CHECK(u->token_count==a->lexical->count&&u->stock_count>0&&u->flow_count>0);
 CHECK(u->relation_count>0);
 for(size_t i=0;i<u->token_count;i++)if(u->tokens[i].flags&UDT_STOCK){
  CHECK(u->tokens[i].activation_initial>=0.3&&u->tokens[i].activation_updated<=1);
  CHECK(u->tokens[i].activation_updated>=u->tokens[i].activation_initial);
 }
 for(size_t i=0;i<u->relation_count;i++){
  lss_udtmt_relation *r=&u->relations[i];
  CHECK(r->origin<u->token_count&&r->operator_index<u->token_count);
  CHECK(r->destination==LSS_UDTMT_NONE||r->destination<u->token_count);
  CHECK(r->start<r->end&&r->end<=strlen(text));
  if(r->destination!=LSS_UDTMT_NONE)CHECK(!memchr(text+r->start,'.',r->end-r->start));
 }
 CHECK(u->trajectory_reading&&u->response);lss_udtmt_free(u);lss_pln_analysis_free(a);
 CHECK(lss_pln_analyze(p,"","",&a)==LSS_PLN_OK);
 CHECK(lss_udtmt_create("",a,&u)==LSS_UDTMT_OK);
 CHECK(!u->token_count&&!u->stock_count&&!u->flow_count&&!u->relation_count);
 lss_udtmt_free(u);lss_pln_analysis_free(a);
 CHECK(lss_udtmt_create(NULL,NULL,&u)==LSS_UDTMT_ARGUMENT&&u==NULL);
 lss_pln_free(p);lss_lex_free(lex);lss_es_free(es);puts("LSS-H06 contracts PASS");return 0;
}
