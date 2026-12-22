#include "vmar_lss_udtmt/udtmt.h"
#include <stdio.h>
#include <string.h>
static void field(const char *s){putchar('"');for(;*s;s++){if(*s=='"')putchar('"');putchar(*s);}putchar('"');}
static void tokens(const lss_udtmt_unit *u,unsigned flag){
 putchar('"');int first=1;
 for(size_t i=0;i<u->token_count;i++)if(u->tokens[i].flags&flag){
  if(flag!=UDT_STOCK&&flag!=UDT_FLOW){
   int duplicate=0;for(size_t j=0;j<i;j++)if((u->tokens[j].flags&flag)&&
    !strcmp(u->pln->lexical->items[j].normalized,u->pln->lexical->items[i].normalized))duplicate=1;
   if(duplicate)continue;
  }
  if(!first)putchar('|');
  fputs(u->pln->lexical->items[i].normalized,stdout);first=0;
 }putchar('"');
}
int main(int argc,char **argv){
 if(argc!=4&&argc!=5){fprintf(stderr,"Uso: lss_udtmt_cli RECURSOS TEXTO PREGUNTA [--relations]\n");return 2;}
 lss_es_bundle *es=NULL;lss_lex_engine *lex=NULL;lss_pln_engine *pln=NULL;
 lss_pln_analysis *a=NULL;lss_udtmt_unit *u=NULL;lss_es_error error;int rc=1;
 if(lss_es_load(argv[1],&es,&error)!=LSS_ES_OK){fprintf(stderr,"%s\n",error.message);return 1;}
 if(lss_lex_create(es,LSS_LEX_LEGACY_ES,&lex)||lss_pln_create(lex,es,&pln)||
    lss_pln_analyze(pln,argv[2],argv[3],&a)||lss_udtmt_create(argv[2],a,&u))goto done;
 if(argc==5){
  if(strcmp(argv[4],"--relations")){rc=2;goto done;}
  puts("origin,operator,destination,type,rule,start,end");
  for(size_t i=0;i<u->relation_count;i++){
   const lss_udtmt_relation *r=&u->relations[i];
   const lss_lex_result *t=a->lexical->items;
   field(t[r->origin].normalized);putchar(',');field(t[r->operator_index].normalized);putchar(',');
   field(r->destination==LSS_UDTMT_NONE?(r->synthetic_destination?r->synthetic_destination:""):t[r->destination].normalized);
   putchar(',');field(r->type);putchar(',');field(r->rule);
   printf(",%zu,%zu\n",r->start,r->end);
  }
  rc=0;goto done;
 }
 puts("tokens,stocks,flows,evidence,relations,stock_tokens,flow_tokens,context_tokens,signal_tokens,operator_tokens,transform_tokens,evidence_tokens,activation_total,reading,response");
 printf("%zu,%zu,%zu,%zu,%zu,",u->token_count,u->stock_count,u->flow_count,u->evidence_count,u->relation_count);
 unsigned flags[]={UDT_STOCK,UDT_FLOW,UDT_CONTEXT,UDT_SIGNAL,UDT_OPERATOR,UDT_TRANSFORM,UDT_REFINED_EVIDENCE};
 for(size_t i=0;i<7;i++){tokens(u,flags[i]);putchar(',');}
 double total=0;for(size_t i=0;i<u->token_count;i++)total+=u->tokens[i].activation_updated;
 printf("%.9f,",total);field(u->trajectory_reading);putchar(',');field(u->response);putchar('\n');rc=0;
done:lss_udtmt_free(u);lss_pln_analysis_free(a);lss_pln_free(pln);lss_lex_free(lex);lss_es_free(es);return rc;
}
