#ifndef LSS_MLP_H24_H
#define LSS_MLP_H24_H

#include "vmar_lss_expansion/experimento_h24.h"
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct lss_h24_mlp lss_h24_mlp;

typedef enum {
 LSS_HM_OK,LSS_HM_ARGUMENT,LSS_HM_DATA,
 LSS_HM_SPLIT,LSS_HM_PROVIDER
} lss_hm_status;

typedef struct {
 unsigned label;
 double score,margin;
} lss_hm_result;

/* Solo TRAIN con etiquetas conocidas y caracteristicas completas.
   Euler, paso 0.1, perdida MSE.
   Las puntuaciones son activaciones relativas. */

lss_hm_status lss_h24_mlp_fit(
 const lss_h24_row *,size_t,uint64_t seed,
 size_t epochs,double eta,
 double min_score,double min_margin,
 lss_h24_mlp **);

lss_hm_status lss_h24_mlp_predict(
 const lss_h24_mlp *,
 const double features[LSS_H24_DIM],
 unsigned present,lss_hm_result *);

lss_hm_status lss_h24_mlp_loss(
 const lss_h24_mlp *,double *initial,double *final);

void lss_h24_mlp_free(lss_h24_mlp *);

#ifdef __cplusplus
}
#endif
#endif
