#include "vmar_lss_udtmt/memoria.h"
#include <stdlib.h>
#include <string.h>
#include <limits.h>
enum { MAX_DOCS=1024, MAX_OBS=4096, MAX_TEXT=1048576, MAX_TOTAL=16777216, MAX_KEY=256 };
typedef struct {
 char *id,*text; uint32_t rev; int active;
 size_t n,first; lss_mem_observation *obs;
} doc;
struct lss_memory {doc *docs;size_t n,obs,bytes;};
static char *copy(const char *s) {
 size_t n=strlen(s)+1;char *p=malloc(n);if(p)memcpy(p,s,n);return p;
}
static int utf8(const unsigned char *s) {
 while(*s) {
  unsigned c=*s++,n=0,v=0,min=0;
  if(c<128) continue;
  if(c>=0xc2&&c<=0xdf){n=1;v=c&31;min=0x80;}
  else if(c>=0xe0&&c<=0xef){n=2;v=c&15;min=0x800;}
  else if(c>=0xf0&&c<=0xf4){n=3;v=c&7;min=0x10000;}
  else return 0;
  for(unsigned i=0;i<n;i++){if((*s&0xc0)!=0x80)return 0;v=(v<<6)|(*s++&63);}
  if(v<min||v>0x10ffff||(v>=0xd800&&v<=0xdfff))return 0;
 }
 return 1;
}
static int key(const char *s) {return s && *s && strlen(s)<=MAX_KEY && utf8((const unsigned char*)s);}
static int id_ok(const char *s) {
 if(!s||!*s||strlen(s)>200)return 0;
 for(;*s;s++)if((unsigned char)*s<33||(unsigned char)*s>126)return 0;
 return 1;
}
static int span(const char *s,size_t len,size_t a,size_t b) {
 return a<b&&b<=len&&((unsigned char)s[a]&0xc0)!=0x80&&((unsigned char)s[b]&0xc0)!=0x80;
}
static int obs_ok(const lss_mem_observation *o,const char *text,size_t len) {
 if(!key(o->subject)||!key(o->predicate)||!key(o->object)||!key(o->rule)||
    !span(text,len,o->start,o->end)||!span(text,len,o->predicate_start,o->predicate_end)||
    o->predicate_start<o->start||o->predicate_end>o->end||
    o->polarity<LSS_MEM_POSITIVE||o->polarity>LSS_MEM_POL_UNKNOWN||
    o->modality<LSS_MEM_UNMARKED||o->modality>LSS_MEM_MODAL_UNKNOWN||
    o->decision<LSS_MEM_ASSERTED_TEXT||o->decision>LSS_MEM_ABSTAIN) return 0;
 if(o->decision==LSS_MEM_ASSERTED_TEXT &&
    (o->polarity==LSS_MEM_POL_UNKNOWN||o->modality!=LSS_MEM_UNMARKED))return 0;
 return 1;
}
static void clear_doc(doc *d) {
 if(!d)return;
 for(size_t i=0;i<d->n;i++){
  free((void*)d->obs[i].subject);free((void*)d->obs[i].predicate);
  free((void*)d->obs[i].object);free((void*)d->obs[i].rule);
 }
 free(d->obs);free(d->id);free(d->text);memset(d,0,sizeof(*d));
}
lss_mem_status lss_memory_create(lss_memory **out) {
 if(!out)return LSS_MEM_ARGUMENT;
 *out=calloc(1,sizeof(**out));return *out?LSS_MEM_OK:LSS_MEM_MEMORY;
}
void lss_memory_free(lss_memory *m) {
 if(!m)return;
 for(size_t i=0;i<m->n;i++)clear_doc(&m->docs[i]);
 free(m->docs);free(m);
}
lss_mem_status lss_memory_commit(lss_memory *m,const char *id,uint32_t rev,
 const char *text,const lss_mem_observation *obs,size_t n) {
 if(!m||!id_ok(id)||!rev||!text||(n&&!obs))return LSS_MEM_ARGUMENT;
 size_t len=strlen(text);
 if(len>MAX_TEXT||n>MAX_OBS||m->n>=MAX_DOCS||n>MAX_OBS-m->obs||
    len>MAX_TOTAL-m->bytes)return LSS_MEM_LIMIT;
 if(!utf8((const unsigned char*)text))return LSS_MEM_ARGUMENT;
 size_t old=SIZE_MAX;
 for(size_t i=0;i<m->n;i++)if(!strcmp(m->docs[i].id,id)&&m->docs[i].active){
  if(rev<=m->docs[i].rev)return LSS_MEM_REVISION;
  old=i;break;
 }
 for(size_t i=0;i<n;i++)if(!obs_ok(&obs[i],text,len))return LSS_MEM_ARGUMENT;
 doc d={0};d.id=copy(id);d.text=copy(text);d.rev=rev;d.active=1;d.first=m->obs;
 if(n)d.obs=calloc(n,sizeof(*d.obs));
 if(!d.id||!d.text||(n&&!d.obs)){clear_doc(&d);return LSS_MEM_MEMORY;}
 d.n=n;
 for(size_t i=0;i<n;i++){
  d.obs[i]=obs[i];d.obs[i].subject=copy(obs[i].subject);
  d.obs[i].predicate=copy(obs[i].predicate);d.obs[i].object=copy(obs[i].object);
  d.obs[i].rule=copy(obs[i].rule);
  if(!d.obs[i].subject||!d.obs[i].predicate||!d.obs[i].object||!d.obs[i].rule){
   clear_doc(&d);return LSS_MEM_MEMORY;
  }
 }
 doc *grown=realloc(m->docs,(m->n+1)*sizeof(*grown));
 if(!grown){clear_doc(&d);return LSS_MEM_MEMORY;}
 m->docs=grown;
 if(old!=SIZE_MAX)m->docs[old].active=0;
 m->docs[m->n++]=d;m->obs+=n;m->bytes+=len;return LSS_MEM_OK;
}
size_t lss_memory_document_count(const lss_memory *m){return m?m->n:0;}
size_t lss_memory_observation_count(const lss_memory *m){return m?m->obs:0;}
lss_mem_status lss_memory_document_at(const lss_memory *m,size_t i,lss_mem_document_view *out) {
 if(!m||!out||i>=m->n)return LSS_MEM_ARGUMENT;
 const doc *d=&m->docs[i];
 *out=(lss_mem_document_view){d->id,d->text,d->rev,d->active,d->n,d->first};return LSS_MEM_OK;
}
lss_mem_status lss_memory_at(const lss_memory *m,size_t i,lss_mem_view *out) {
 if(!m||!out||i>=m->obs)return LSS_MEM_ARGUMENT;
 for(size_t j=0;j<m->n;j++){
  const doc *d=&m->docs[j];
  if(i>=d->first&&i-d->first<d->n){
   *out=(lss_mem_view){d->id,d->rev,d->active,d->obs[i-d->first]};return LSS_MEM_OK;
  }
 }
 return LSS_MEM_ARGUMENT;
}
static int disagree(const lss_mem_observation *a,const lss_mem_observation *b) {
 return a->decision==LSS_MEM_ASSERTED_TEXT&&b->decision==LSS_MEM_ASSERTED_TEXT&&
  a->polarity!=b->polarity&&!strcmp(a->subject,b->subject)&&
  !strcmp(a->predicate,b->predicate)&&!strcmp(a->object,b->object);
}
static size_t pairs(const lss_memory *m,lss_mem_disagreement *out) {
 size_t n=0;
 for(size_t i=0;i<m->n;i++)if(m->docs[i].active)
  for(size_t j=i+1;j<m->n;j++)if(m->docs[j].active&&strcmp(m->docs[i].id,m->docs[j].id))
   for(size_t a=0;a<m->docs[i].n;a++)for(size_t b=0;b<m->docs[j].n;b++)
    if(disagree(&m->docs[i].obs[a],&m->docs[j].obs[b])){
     if(out)out[n]=(lss_mem_disagreement){m->docs[i].first+a,m->docs[j].first+b};
     n++;
    }
 return n;
}
lss_mem_status lss_memory_disagreements(const lss_memory *m,lss_mem_disagreement *out,
 size_t cap,size_t *needed) {
 if(!m||!needed||(!out&&cap))return LSS_MEM_ARGUMENT;
 *needed=pairs(m,NULL);
 if(!out)return LSS_MEM_OK;
 if(cap<*needed)return LSS_MEM_CAPACITY;
 (void)pairs(m,out);return LSS_MEM_OK;
}
lss_mem_status lss_memory_commit_h15(lss_memory *m,const char *id,uint32_t rev,
 const char *text,const char *subject,const char *predicate,const char *object,
 const lss_h15_result *s) {
 if(!id||!text||!s||!s->document_id||strcmp(id,s->document_id)||!s->rule_id||
    !s->evidence_count||s->evidence_count>LSS_H15_MAX_EVIDENCE||
    s->evidence[0].kind!=LSS_H15_E_PREDICATE)return LSS_MEM_ARGUMENT;
 size_t len=strlen(text);
 for(size_t i=0;i<s->evidence_count;i++)
  if(!span(text,len,s->evidence[i].start,s->evidence[i].end))return LSS_MEM_ARGUMENT;
 lss_mem_polarity p=s->polarity==LSS_H15_UNMARKED?LSS_MEM_POSITIVE:
  s->polarity==LSS_H15_NEGATIVE?LSS_MEM_NEGATIVE:LSS_MEM_POL_UNKNOWN;
 lss_mem_modality mod=s->modality==LSS_H15_MODAL_NONE?LSS_MEM_UNMARKED:
  s->modality==LSS_H15_POSSIBLE?LSS_MEM_POSSIBLE:
  s->modality==LSS_H15_MODAL_UNKNOWN?LSS_MEM_MODAL_UNKNOWN:LSS_MEM_MODAL_OTHER;
 lss_mem_decision d=s->decision==LSS_H15_ABSTAIN?LSS_MEM_ABSTAIN:
  (mod==LSS_MEM_UNMARKED&&p!=LSS_MEM_POL_UNKNOWN?LSS_MEM_ASSERTED_TEXT:LSS_MEM_QUALIFIED);
 lss_mem_observation o={subject,predicate,object,s->rule_id,s->scope_start,s->scope_end,
  s->evidence[0].start,s->evidence[0].end,p,mod,d};
 return lss_memory_commit(m,id,rev,text,&o,1);
}
