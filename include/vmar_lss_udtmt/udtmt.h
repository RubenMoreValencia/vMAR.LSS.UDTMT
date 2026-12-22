#ifndef VMAR_LSS_UDTMT_H
#define VMAR_LSS_UDTMT_H
#include "vmar_lss_pln/pln.h"
#ifdef __cplusplus
extern "C" {
#endif
#define LSS_UDTMT_VERSION "0.1.0-h06"
#define LSS_UDTMT_NONE ((size_t)-1)
typedef enum { LSS_UDTMT_OK=0,LSS_UDTMT_ARGUMENT=1,LSS_UDTMT_MEMORY=2 } lss_udtmt_status;
enum { UDT_STOCK=1,UDT_FLOW=2,UDT_OPERATOR=4,UDT_CONTEXT=8,UDT_SIGNAL=16,
 UDT_TRANSFORM=32,UDT_REFINED_EVIDENCE=64,UDT_CHANGE=128,UDT_INITIAL=256,UDT_GENERAL_EVIDENCE=512 };
typedef struct {
 unsigned flags;
 double activation_initial,activation_updated;
 const char *activation_label;
} lss_udtmt_token;
typedef struct {
 size_t origin,operator_index,destination,start,end;
 const char *type,*rule,*synthetic_destination;
} lss_udtmt_relation;
typedef struct {
 const lss_pln_analysis *pln;
 size_t token_count,stock_count,flow_count,evidence_count,relation_count;
 lss_udtmt_token *tokens;
 lss_udtmt_relation *relations;
 char *trajectory_reading,*response;
} lss_udtmt_unit;
/* text must be the exact UTF-8 input used for pln. Unit borrows pln, which
   must remain alive until unit_free. Indices and byte offsets start at zero.
   Synthetic destinations have index LSS_UDTMT_NONE. */
lss_udtmt_status lss_udtmt_create(const char *text,const lss_pln_analysis *pln,lss_udtmt_unit **out);
void lss_udtmt_free(lss_udtmt_unit *);
#ifdef __cplusplus
}
#endif
#endif
