#include "vmar_lss_udtmt/memoria.h"
#include <stdio.h>
#include <string.h>
#define CHECK(x) do{if(!(x)){fprintf(stderr,"H16 FAIL %d: %s\n",__LINE__,#x);return 1;}}while(0)
int main(int argc,char **argv) {
 CHECK(argc==2);
 lss_memory *m=NULL;CHECK(lss_memory_create(&m)==LSS_MEM_OK);
 char text[]="A confirma B";
 lss_mem_observation o={"A","confirma","B","test.v1",0,12,2,10,
  LSS_MEM_POSITIVE,LSS_MEM_UNMARKED,LSS_MEM_ASSERTED_TEXT};
 CHECK(lss_memory_commit(m,"docA",1,text,&o,1)==LSS_MEM_OK);
 text[0]='Z';lss_mem_document_view doc;
 CHECK(lss_memory_document_at(m,0,&doc)==LSS_MEM_OK && doc.text[0]=='A');
 o.end=15;o.predicate_start=5;o.predicate_end=13;o.polarity=LSS_MEM_NEGATIVE;
 CHECK(lss_memory_commit(m,"docB",1,"A no confirma B",&o,1)==LSS_MEM_OK);
 size_t n=0;lss_mem_disagreement pairs[4];
 CHECK(lss_memory_disagreements(m,NULL,0,&n)==LSS_MEM_OK && n==1);
 CHECK(lss_memory_disagreements(m,pairs,0,&n)==LSS_MEM_CAPACITY);
 CHECK(lss_memory_disagreements(m,pairs,4,&n)==LSS_MEM_OK && pairs[0].left==0 && pairs[0].right==1);
 CHECK(lss_memory_commit(m,"docA",1,"A no confirma B",&o,1)==LSS_MEM_REVISION);
 o.predicate_end=99;
 CHECK(lss_memory_commit(m,"docA",2,"A no confirma B",&o,1)==LSS_MEM_ARGUMENT);
 CHECK(lss_memory_document_count(m)==2);
 CHECK(lss_memory_disagreements(m,NULL,0,&n)==LSS_MEM_OK && n==1);
 o.predicate_end=13;
 CHECK(lss_memory_commit(m,"docA",2,"A no confirma B",&o,1)==LSS_MEM_OK);
 CHECK(lss_memory_disagreements(m,NULL,0,&n)==LSS_MEM_OK && n==0);
 lss_mem_view v;CHECK(lss_memory_at(m,0,&v)==LSS_MEM_OK && !v.active);
 CHECK(lss_memory_at(m,2,&v)==LSS_MEM_OK && v.active && v.revision==2);
 CHECK(lss_memory_commit(m,"docB",2,"",NULL,0)==LSS_MEM_OK);
 CHECK(lss_memory_at(m,1,&v)==LSS_MEM_OK && !v.active);
 CHECK(lss_memory_document_count(m)==4 && lss_memory_observation_count(m)==3);
 o.start=1;o.end=2;o.predicate_start=1;o.predicate_end=2;
 CHECK(lss_memory_commit(m,"utf",1,"ñ",&o,1)==LSS_MEM_ARGUMENT);
 CHECK(lss_memory_commit(m,"utf",1,"\xff",&o,1)==LSS_MEM_ARGUMENT);
 lss_memory_free(m);

 /* Actual PLN -> H15 -> UDTMT memory, with explicit canonical keys. */
 lss_es_bundle *es=NULL;lss_lex_engine *lex=NULL;lss_pln_engine *p=NULL;
 lss_pln_analysis *a=NULL;lss_es_error err;lss_h15_result scope;
 CHECK(lss_es_load(argv[1],&es,&err)==LSS_ES_OK);
 CHECK(lss_lex_create(es,LSS_LEX_LEGACY_ES,&lex)==LSS_LEX_OK);
 CHECK(lss_pln_create(lex,es,&p)==LSS_PLN_OK);
 CHECK(lss_memory_create(&m)==LSS_MEM_OK);
 const char *texts[]={"La evidencia confirma la mejora","La evidencia no confirma la mejora"};
 const char *ids[]={"A","B"};size_t preds[]={2,3},clauses[16]={0};
 for(size_t i=0;i<2;i++){
  CHECK(lss_pln_analyze(p,texts[i],"",&a)==LSS_PLN_OK);
  CHECK(a->lexical->count<=16);
  CHECK(lss_pln_h15_analyze(a,texts[i],ids[i],clauses,a->lexical->count,preds[i],0,&scope)==LSS_H15_OK);
  CHECK(lss_memory_commit_h15(m,ids[i],1,texts[i],"evidencia","confirmar","mejora",&scope)==LSS_MEM_OK);
  CHECK(lss_memory_commit_h15(m,"wrong",1,texts[i],"evidencia","confirmar","mejora",&scope)==LSS_MEM_ARGUMENT);
  lss_pln_analysis_free(a);a=NULL;
 }
 CHECK(lss_memory_disagreements(m,pairs,4,&n)==LSS_MEM_OK && n==1);
 lss_memory_free(m);lss_pln_free(p);lss_lex_free(lex);lss_es_free(es);
 puts("H16 memory and PLN/H15 contracts PASS");return 0;
}
