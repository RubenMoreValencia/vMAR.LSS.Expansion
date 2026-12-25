#ifndef LSS_PROTOTIPOS_H24_H
#define LSS_PROTOTIPOS_H24_H

#include "vmar_lss_expansion/experimento_h24.h"

#ifdef __cplusplus
extern "C" {
#endif

typedef struct lss_h24_proto lss_h24_proto;

typedef enum {
 LSS_HP_OK,LSS_HP_ARGUMENT,LSS_HP_DATA,
 LSS_HP_SPLIT,LSS_HP_PROVIDER
} lss_hp_status;

typedef enum {
 LSS_HP_ACCEPT,LSS_HP_TIE,LSS_HP_DISTANCE,LSS_HP_MARGIN
} lss_hp_reason;

typedef struct {
 unsigned label;
 double distance,margin,similarity;
 lss_hp_reason reason;
} lss_hp_result;

/* Solo TRAIN con etiquetas conocidas participa en el ajuste.
   Se requieren caracteristicas completas.
   Los umbrales deben fijarse usando validacion. */

lss_hp_status lss_h24_proto_fit(
 const lss_h24_row *,size_t,
 double max_distance,double min_margin,
 lss_h24_proto **);

lss_hp_status lss_h24_proto_predict(
 const lss_h24_proto *,
 const double features[LSS_H24_DIM],
 unsigned present,lss_hp_result *);

void lss_h24_proto_free(lss_h24_proto *);

#ifdef __cplusplus
}
#endif
#endif
