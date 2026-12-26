#include "vmar_lss_udtmt/relaciones_h23.h"

lss_mem_status lss_memory_commit_h23(
 lss_memory *m,const char *id,uint32_t rev,const char *text,
 const char *subject,const char *object,
 const lss_syn_token *t,size_t n,
 const lss_h23_relation *r,const lss_h15_result *s) {

 lss_h23_qualification q;

 if(!m || !subject || !object ||
    lss_h23_qualify(text,id,t,n,r,s,&q)!=LSS_H23_QUAL_OK)
  return LSS_MEM_ARGUMENT;

 lss_mem_polarity p =
  q.polarity==LSS_H15_UNMARKED ? LSS_MEM_POSITIVE :
  q.polarity==LSS_H15_NEGATIVE ? LSS_MEM_NEGATIVE :
  LSS_MEM_POL_UNKNOWN;

 lss_mem_modality mod =
  q.modality==LSS_H15_MODAL_NONE ? LSS_MEM_UNMARKED :
  q.modality==LSS_H15_POSSIBLE ? LSS_MEM_POSSIBLE :
  q.modality==LSS_H15_MODAL_UNKNOWN ? LSS_MEM_MODAL_UNKNOWN :
  LSS_MEM_MODAL_OTHER;

 lss_mem_decision d=LSS_MEM_QUALIFIED;

 if(q.decision==LSS_H15_ABSTAIN || p==LSS_MEM_POL_UNKNOWN)
  d=LSS_MEM_ABSTAIN;
 else if(mod==LSS_MEM_UNMARKED)
  d=LSS_MEM_ASSERTED_TEXT;

 size_t pred=q.relation.predicate;

 lss_mem_observation o={
  subject,
  q.relation.type,
  object,
  q.rule,
  q.evidence_start,
  q.evidence_end,
  t[pred].start,
  t[pred].end,
  p,mod,d
 };

 return lss_memory_commit(m,id,rev,text,&o,1);
}
