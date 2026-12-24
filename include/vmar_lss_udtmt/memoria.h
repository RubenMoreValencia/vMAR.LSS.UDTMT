#ifndef VMAR_LSS_MEMORIA_H
#define VMAR_LSS_MEMORIA_H
#include <stddef.h>
#include <stdint.h>
#include "vmar_lss_pln/alcance.h"
#ifdef __cplusplus
extern "C" {
#endif
typedef struct lss_memory lss_memory;
typedef enum { LSS_MEM_POSITIVE, LSS_MEM_NEGATIVE, LSS_MEM_POL_UNKNOWN } lss_mem_polarity;
typedef enum { LSS_MEM_UNMARKED, LSS_MEM_POSSIBLE, LSS_MEM_MODAL_OTHER,
 LSS_MEM_MODAL_UNKNOWN } lss_mem_modality;
typedef enum { LSS_MEM_ASSERTED_TEXT, LSS_MEM_QUALIFIED, LSS_MEM_ABSTAIN } lss_mem_decision;
typedef struct {
 const char *subject,*predicate,*object,*rule;
 size_t start,end,predicate_start,predicate_end;
 lss_mem_polarity polarity; lss_mem_modality modality; lss_mem_decision decision;
} lss_mem_observation;
typedef struct {
 const char *document_id,*text; uint32_t revision; int active;
 size_t observation_count,first_observation;
} lss_mem_document_view;
typedef struct {
 const char *document_id; uint32_t revision; int active;
 lss_mem_observation observation;
} lss_mem_view;
typedef struct { size_t left,right; } lss_mem_disagreement;
typedef enum { LSS_MEM_OK, LSS_MEM_ARGUMENT, LSS_MEM_REVISION, LSS_MEM_LIMIT,
 LSS_MEM_MEMORY, LSS_MEM_CAPACITY } lss_mem_status;
/* Immutable revision store. Views borrow strings until memory_free. */
lss_mem_status lss_memory_create(lss_memory **out);
void lss_memory_free(lss_memory *m);
/* Deep copies text and observations. A new revision must be strictly greater
   than the latest for this document. Zero observations withdraws its active
   statements. Failed commits leave the logical store unchanged. */
lss_mem_status lss_memory_commit(lss_memory *m,const char *document_id,
 uint32_t revision,const char *text,const lss_mem_observation *obs,size_t count);
size_t lss_memory_document_count(const lss_memory *m);
size_t lss_memory_observation_count(const lss_memory *m);
lss_mem_status lss_memory_document_at(const lss_memory *m,size_t index,lss_mem_document_view *out);
lss_mem_status lss_memory_at(const lss_memory *m,size_t index,lss_mem_view *out);
/* Active, distinct-document, unmarked textual assertions with equal canonical
   keys and opposite polarity. This is disagreement, not a truth judgment.
   Query with out=NULL cap=0; no writes on insufficient capacity. */
lss_mem_status lss_memory_disagreements(const lss_memory *m,
 lss_mem_disagreement *out,size_t cap,size_t *needed);
/* Single H15 interpretation adapter. Explicit canonical keys are supplied by
   the caller. Copies through commit; scope document ID must match document_id. */
lss_mem_status lss_memory_commit_h15(lss_memory *m,const char *document_id,
 uint32_t revision,const char *text,const char *subject,const char *predicate,
 const char *object,const lss_h15_result *scope);
#ifdef __cplusplus
}
#endif
#endif
