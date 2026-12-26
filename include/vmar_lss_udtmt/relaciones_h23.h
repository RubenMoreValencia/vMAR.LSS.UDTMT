#ifndef VMAR_LSS_RELACIONES_H23_H
#define VMAR_LSS_RELACIONES_H23_H

#include "vmar_lss_udtmt/memoria.h"
#include "vmar_lss_pln/qualification_h23.h"

#ifdef __cplusplus
extern "C" {
#endif

/* Una relacion por revision documental.
   Las claves canonicas son proporcionadas por el consumidor.
   La memoria copia las cadenas al confirmar la escritura. */

lss_mem_status lss_memory_commit_h23(
 lss_memory *memory,
 const char *id,
 uint32_t revision,
 const char *text,
 const char *subject_key,
 const char *object_key,
 const lss_syn_token *tokens,
 size_t count,
 const lss_h23_relation *relation,
 const lss_h15_result *scope);

#ifdef __cplusplus
}
#endif
#endif
