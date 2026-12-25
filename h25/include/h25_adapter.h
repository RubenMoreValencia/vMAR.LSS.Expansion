#ifndef VMAR_LSS_H25_ADAPTER_H
#define VMAR_LSS_H25_ADAPTER_H
#include "h25.h"
#include "vmar_lss_expansion/expansion.h"
#include "vmar_lss_udtmt/memoria.h"
/* Read-only adapters. Caller supplies document identity and revision. */
h25_status h25_memory_stock(h25_store *,const lss_memory *,size_t observation_index,
                            const char *stock_id,const char *canonical_key,double activation);
h25_status h25_exp_candidate(h25_store *,const lss_exp_result *,size_t candidate_index,
                             const char *id,const char *document,uint32_t revision,size_t depth,size_t max_depth);
/* Borrowed strings remain valid only while the ATX unit remains alive. */
typedef struct {
 size_t relation_index;
 lss_atx_class classification;
} h25_transform_view;
h25_status h25_atx_transform(const lss_atx_unit *,size_t,h25_transform_view *);
h25_status h25_atx_metrics(const lss_atx_unit *,lss_atx_metrics *out);
#endif
