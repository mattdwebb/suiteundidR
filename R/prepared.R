prepare_undid <- function(data,outcome,time,cluster,gvar=NULL,treatment=NULL,
  covariates=character(),unit=NULL,data_mode="auto",weights=NULL,control_group="never",
  weighting="both",aggregation_weights="post") {
  .suite_prepare_inputs(data,outcome,time,cluster,gvar,treatment,covariates,unit,data_mode,
    weights,control_group,weighting,aggregation_weights,kind="undid")
}
evaluate_undid <- function(prepared,assignment=NULL,omit=NULL) {
  .suite_evaluate_prepared(prepared,assignment,omit,"undid")
}
delete_undid <- function(prepared,assignment=NULL) .suite_prepared_deletions(prepared,assignment)
