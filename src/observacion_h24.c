#include "vmar_lss_expansion/observacion_h24.h"
#include <vmar_ml/evaluation.h>
#include <string.h>

static int name_ok(const char *s) {
 return s&&*s;
}

static double error_rate(
 const unsigned *y,const unsigned *p,size_t n) {

 size_t errors=0;

 for(size_t i=0;i<n;i++)
  if(y[i]!=p[i])errors++;

 return (double)errors/(double)n;
}

static vmar_ml_status snapshot(
 const char *run,const char *dataset,
 double loss,vmar_ml_trace **out) {

 vmar_ml_trace_config c={
  .struct_size=sizeof c,
  .api_version=VMAR_ML_API_VERSION,
  .parameter_count=1,
  .state_capacity=1,
  .attempt_capacity=0,
  .theta_capture=VMAR_ML_THETA_NONE,
  .theta_stride=0,
  .run_id=run,
  .variable_id="h24.error_rate",
  .dataset_id=dataset,
  .source_engine="vMAR.LSS.Expansion",
  .source_revision="H24-R5",
  .loss_definition="h24.zero_one_including_unknown.v1"
 };

 vmar_ml_trace *t=NULL;
 vmar_ml_status s=vmar_ml_trace_create(&c,&t);

 if(s!=VMAR_ML_OK)return s;

 vmar_ml_state_input state={
  .struct_size=sizeof state,
  .k=0,
  .present=VMAR_ML_HAS_LOSS,
  .loss=loss
 };

 s=vmar_ml_trace_append_state(t,&state);

 if(s==VMAR_ML_OK)
  s=vmar_ml_trace_seal(t);

 if(s!=VMAR_ML_OK) {
  vmar_ml_trace_free(t);
  return s;
 }

 *out=t;
 return VMAR_ML_OK;
}

lss_ho_status lss_h24_observe_pair(
 const lss_h24_pair_id *id,
 const unsigned *y,
 const unsigned *a,
 const unsigned *b,
 size_t n,
 lss_h24_pair_report *out) {

 if(!out)return LSS_HO_ARGUMENT;
 *out=(lss_h24_pair_report){0};

 if(!id||!y||!a||!b||!n||
    !name_ok(id->dataset)||!name_ok(id->split)||
    !name_ok(id->baseline_run)||
    !name_ok(id->candidate_run)||
    !name_ok(id->baseline_policy)||
    !name_ok(id->candidate_policy)||
    !strcmp(id->baseline_run,id->candidate_run))
  return LSS_HO_ARGUMENT;

 lss_h24_pair_report r={0};

 if(lss_h24_evaluate(y,a,n,&r.baseline)!=LSS_H24_OK||
    lss_h24_evaluate(y,b,n,&r.candidate)!=LSS_H24_OK)
  return LSS_HO_DATA;

 double la=error_rate(y,a,n);
 double lb=error_rate(y,b,n);

 vmar_ml_trace *ta=NULL,*tb=NULL;

 if(snapshot(id->baseline_run,id->dataset,la,&ta)
      !=VMAR_ML_OK||
    snapshot(id->candidate_run,id->dataset,lb,&tb)
      !=VMAR_ML_OK)
  goto fail;

 /* Mismo banco de inferencia.
    No se registran intentos de optimizacion.
    El presupuesto 1 es el limite declarado para M05. */

 vmar_ml_eval_case ca={
  .struct_size=sizeof ca,
  .trace=ta,
  .architecture_id="h24.inference.harness.v1",
  .cohort_id=id->dataset,
  .split_id=id->split,
  .dynamics_mode="frozen_inference",
  .integrator_id="none",
  .policy_id=id->baseline_policy,
  .metric_source_id="h24.zero_one_including_unknown.v1",
  .seed=id->seed,
  .attempt_budget=1
 };

 vmar_ml_eval_case cb=ca;
 cb.trace=tb;
 cb.policy_id=id->candidate_policy;

 vmar_ml_eval_report rep={
  .struct_size=sizeof rep
 };

 if(vmar_ml_evaluate_offline(&ca,&cb,&rep)
      !=VMAR_ML_OK)
  goto fail;

 r.comparable=
  rep.comparability==VMAR_ML_EVAL_COMPARABLE;

 r.mismatch=rep.mismatch_reasons;
 r.has_difference=
  (rep.available &
   VMAR_ML_EVAL_HAS_DESCRIPTIVE_DIFFERENCE)!=0;

 r.loss_baseline=la;
 r.loss_candidate=lb;

 if(r.has_difference)
  r.difference=rep.descriptive_difference;

 vmar_ml_trace_free(ta);
 vmar_ml_trace_free(tb);

 *out=r;
 return LSS_HO_OK;

fail:
 vmar_ml_trace_free(ta);
 vmar_ml_trace_free(tb);
 return LSS_HO_PROVIDER;
}
