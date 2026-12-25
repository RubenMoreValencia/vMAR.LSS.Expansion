#ifndef LSS_OBSERVACION_H24_H
#define LSS_OBSERVACION_H24_H

#include "vmar_lss_expansion/experimento_h24.h"
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef enum {
 LSS_HO_OK,LSS_HO_ARGUMENT,LSS_HO_DATA,
 LSS_HO_PROVIDER
} lss_ho_status;

typedef struct {
 const char *dataset,*split;
 const char *baseline_run,*candidate_run;
 const char *baseline_policy,*candidate_policy;
 uint64_t seed;
} lss_h24_pair_id;

typedef struct {
 lss_h24_metrics baseline,candidate;
 int comparable,has_difference;
 uint64_t mismatch;
 double loss_baseline,loss_candidate,difference;
} lss_h24_pair_report;

/* Predicciones pareadas sobre las mismas muestras ordenadas.
   Perdida = proporcion de etiquetas diferentes de la referencia.
   Incluye la clase 7.
   Comparacion descriptiva de inferencia congelada. */

lss_ho_status lss_h24_observe_pair(
 const lss_h24_pair_id *id,
 const unsigned *truth,
 const unsigned *baseline,
 const unsigned *candidate,
 size_t n,
 lss_h24_pair_report *out);

#ifdef __cplusplus
}
#endif
#endif
