#include "vmar_lss_udtmt/relaciones_h23.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>

typedef struct {
 const char *text;
 unsigned context;
} fixture;

static const fixture cases[]={
 {"La evidencia sostiene la mejora",0},
 {"La evidencia no sostiene la mejora",0},
 {"La evidencia puede sostener la mejora",0},
 {"La evidencia no puede sostener la mejora",0},
 {"La evidencia puede no sostener la mejora",0},
 {"La evidencia sostiene la mejora",LSS_H15_QUESTION},
 {"La evidencia no solo sostiene la mejora",0},
 {"La evidencia nunca sostiene la mejora",0}
};

int main(int argc,char **argv) {
 if(argc!=2)return 2;

 char *end=NULL;
 long k=strtol(argv[1],&end,10);

 if(!end||*end||k<0||k>=8)return 2;

 const char *text=cases[k].text;
 lss_syn_token t[16];
 lss_h15_token w[16];
 char words[16][32];
 size_t n=0,i=0;

 while(text[i]) {
  if(text[i]==' '){i++;continue;}

  size_t a=i;
  while(text[i]&&text[i]!=' ')i++;
  size_t len=i-a;

  if(n>=16||len>=32)return 2;

  for(size_t j=0;j<len;j++)
   words[n][j]=(char)tolower((unsigned char)text[a+j]);

  words[n][len]=0;

  t[n]=(lss_syn_token){
   a,i,LSS_SYN_OTHER,LSS_SYN_UNKNOWN,0
  };

  w[n]=(lss_h15_token){words[n],a,i,0,0};
  n++;
 }

 if(n<5)return 2;

 size_t p=n-3,sub=1,obj=n-1;

 t[0].pos=LSS_SYN_DET;
 t[sub].pos=LSS_SYN_NOUN;
 t[p].pos=LSS_SYN_VERB;
 t[p+1].pos=LSS_SYN_DET;
 t[obj].pos=LSS_SYN_NOUN;
 w[p].verb=1;

 for(size_t j=sub+1;j<p;j++)
  if(!strcmp(words[j],"puede"))w[j].verb=1;

 lss_syn_edge a={
  p,sub,t[sub].start,t[p].end,
  LSS_SYN_NSUBJ,LSS_SYN_LOCAL_RULE
 };

 lss_syn_edge b={
  p,obj,t[p].start,t[obj].end,
  LSS_SYN_OBJ,LSS_SYN_LOCAL_RULE
 };

 lss_h23_relation r;
 lss_h15_result s;
 lss_h23_qualification q;

 if(lss_h23_relation_candidate(
    text,"fixture",t,n,&a,&b,"sostener",&r)
      !=LSS_H23_REL_OK ||
    lss_h15_analyze(
    text,"fixture",w,n,p,cases[k].context,&s)
      !=LSS_H15_OK ||
    lss_h23_qualify(
    text,"fixture",t,n,&r,&s,&q)
      !=LSS_H23_QUAL_OK)
  return 3;

 lss_memory *m=NULL;
 lss_mem_view v;

 if(lss_memory_create(&m)!=LSS_MEM_OK)return 4;

 if(lss_memory_commit_h23(
    m,"fixture",1,text,"evidencia","mejora",
    t,n,&r,&s)!=LSS_MEM_OK ||
    lss_memory_at(m,0,&v)!=LSS_MEM_OK) {
  lss_memory_free(m);
  return 4;
 }

 printf("%s\t%d\t%d\t%d\t%d\t%d\t%zu\t%zu\n",
  text,(int)q.polarity,(int)q.modality,
  (int)q.decision,(int)v.observation.decision,
  (int)v.observation.polarity,
  q.evidence_start,q.evidence_end);

 lss_memory_free(m);
 return 0;
}
