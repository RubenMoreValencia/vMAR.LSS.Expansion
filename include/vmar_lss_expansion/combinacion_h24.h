#ifndef LSS_COMBINACION_H24_H
#define LSS_COMBINACION_H24_H

#include "vmar_lss_expansion/prototipos_h24.h"
#include "vmar_lss_expansion/mlp_h24.h"

#ifdef __cplusplus
extern "C" {
#endif

typedef enum {
 LSS_C0,LSS_C1,LSS_C2,LSS_C3,LSS_C4,LSS_C5
} lss_h24_config;

typedef enum {
 LSS_HC_OK,LSS_HC_ARGUMENT,LSS_HC_DATA,LSS_HC_MODEL
} lss_hc_status;

typedef enum {
 LSS_HC_RULE,LSS_HC_PROTO,LSS_HC_MLP,
 LSS_HC_AGREE,LSS_HC_DISAGREE,LSS_HC_UNCERTAIN
} lss_hc_reason;

typedef struct {
 unsigned label;
 double score;
} lss_h24_rule_result;

typedef struct {
 unsigned label,rule_label,proto_label,mlp_label;
 double proto_distance,proto_margin;
 double mlp_score,mlp_margin;
 unsigned used;
 lss_hc_reason reason;
} lss_h24_decision;

/* C0 reglas, C1 prototipos, C2 MLP.
   C3 reglas y prototipos.
   C4 reglas y MLP.
   C5 consenso de los tres.
   7 representa desconocida o abstencion.
   Las reglas se suministran desde el consumidor PLN/Lexico.
   Los modelos son prestados y deben permanecer vivos.
   used: bit 1 reglas, bit 2 prototipos, bit 4 MLP. */

lss_hc_status lss_h24_combine(
 lss_h24_config config,
 const double features[LSS_H24_DIM],
 unsigned present,
 const lss_h24_rule_result *rule,
 const lss_h24_proto *proto,
 const lss_h24_mlp *mlp,
 lss_h24_decision *out);

#ifdef __cplusplus
}
#endif
#endif
