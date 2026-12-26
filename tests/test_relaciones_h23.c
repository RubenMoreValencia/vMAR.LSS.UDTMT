#include "vmar_lss_udtmt/relaciones_h23.h"
#include <stdio.h>

#define CHECK(x) do { \
 if(!(x)){ \
  fprintf(stderr,"H23 R4 FAIL %d: %s\n",__LINE__,#x); \
  return 1; \
 } \
} while(0)

int main(void) {

 const char *text[]={
  "La evidencia confirma la mejora.",
  "La evidencia no confirma la mejora."
 };

 const char *id[]={"docA","docB"};

 lss_memory *m=NULL;

 CHECK(lss_memory_create(&m)==LSS_MEM_OK);

 for(size_t k=0;k<2;k++) {

  size_t shift=k?3:0;
  size_t pred=k?3:2;
  size_t count=k?6:5;

  lss_syn_token t[6]={
   {0,2,LSS_SYN_DET,1,0},
   {3,12,LSS_SYN_NOUN,1,0}
  };

  lss_h15_token w[6]={
   {"la",0,2,0,0},
   {"evidencia",3,12,0,0}
  };

  if(k) {
   t[2]=(lss_syn_token){13,15,LSS_SYN_OTHER,0,0};
   w[2]=(lss_h15_token){"no",13,15,0,0};
  }

  t[pred]=(lss_syn_token){
   13+shift,21+shift,LSS_SYN_VERB,1,0
  };

  t[pred+1]=(lss_syn_token){
   22+shift,24+shift,LSS_SYN_DET,1,0
  };

  t[pred+2]=(lss_syn_token){
   25+shift,31+shift,LSS_SYN_NOUN,1,0
  };

  w[pred]=(lss_h15_token){
   "confirma",13+shift,21+shift,0,1
  };

  w[pred+1]=(lss_h15_token){
   "la",22+shift,24+shift,0,0
  };

  w[pred+2]=(lss_h15_token){
   "mejora",25+shift,31+shift,0,0
  };

  lss_syn_edge sub={
   pred,1,3,21+shift,
   LSS_SYN_NSUBJ,LSS_SYN_LOCAL_RULE
  };

  lss_syn_edge obj={
   pred,pred+2,13+shift,31+shift,
   LSS_SYN_OBJ,LSS_SYN_LOCAL_RULE
  };

  lss_h23_relation r;
  lss_h15_result s;

  CHECK(lss_h23_relation_candidate(
   text[k],id[k],t,count,&sub,&obj,
   "sostener",&r)==LSS_H23_REL_OK);

  CHECK(lss_h15_analyze(
   text[k],id[k],w,count,pred,0,&s)==LSS_H15_OK);

  CHECK(lss_memory_commit_h23(
   m,id[k],1,text[k],"evidencia","mejora",
   t,count,&r,&s)==LSS_MEM_OK);

  CHECK(lss_memory_commit_h23(
   m,"otro",1,text[k],"evidencia","mejora",
   t,count,&r,&s)==LSS_MEM_ARGUMENT);

  if(k) {

   CHECK(lss_memory_commit_h23(
    m,id[k],1,text[k],"evidencia","mejora",
    t,count,&r,&s)==LSS_MEM_REVISION);

   CHECK(lss_h15_analyze(
    text[k],id[k],w,count,pred,
    LSS_H15_QUESTION,&s)==LSS_H15_OK);

   CHECK(lss_memory_commit_h23(
    m,id[k],2,text[k],"evidencia","mejora",
    t,count,&r,&s)==LSS_MEM_OK);
  }
 }

 lss_mem_view v;

 CHECK(lss_memory_at(m,0,&v)==LSS_MEM_OK &&
       v.active &&
       v.observation.polarity==LSS_MEM_POSITIVE);

 CHECK(lss_memory_at(m,1,&v)==LSS_MEM_OK &&
       !v.active &&
       v.observation.polarity==LSS_MEM_NEGATIVE);

 CHECK(lss_memory_at(m,2,&v)==LSS_MEM_OK &&
       v.active &&
       v.observation.decision==LSS_MEM_ABSTAIN);

 size_t needed=99;

 CHECK(lss_memory_disagreements(
  m,NULL,0,&needed)==LSS_MEM_OK && needed==0);

 lss_memory_free(m);

 puts("H23 R4 integration PASS");

 return 0;
}
