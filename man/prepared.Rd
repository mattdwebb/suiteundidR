\name{prepare_undid}
\alias{prepare_undid}
\alias{evaluate_undid}
\alias{delete_undid}
\title{Prepare Reusable Observation Primitives}
\description{Prepare outcome and covariate primitives once for exact reassignment
and whole-cluster deletion evaluations. Eligible controls, target standardization,
support, and aggregate weights are recomputed for every assignment and deletion.}
\usage{
prepare_undid(data, outcome, time, cluster, gvar = NULL, treatment = NULL,
  covariates = character(), unit = NULL, data_mode = "auto", weights = NULL,
  control_group = "never", weighting = "both", aggregation_weights = "post")
evaluate_undid(prepared, assignment = NULL, omit = NULL)
delete_undid(prepared, assignment = NULL)
}
\arguments{
\item{data}{Complete input data frame.}
\item{outcome,time,cluster,gvar,treatment,covariates,unit}{Column names as in the ordinary estimator.}
\item{data_mode}{Auto, panel, or rcs.}
\item{weights,control_group,weighting}{Supported native options: NULL, never, and both.}
\item{aggregation_weights}{Post-period or comparison-period aggregation masses.}
\item{prepared}{Unmodified result from prepare_undid. Build a new object after changing data or configuration.}
\item{assignment}{Optional cohort vector ordered by prepared cluster identifiers; preserves cohort counts.}
\item{omit}{Optional identifiers of whole clusters to delete.}
}
\value{Preparation returns immutable sample primitives and local nuisance models.
Evaluation returns the ordinary point-result fields. Deletion returns one named
record per input cluster, including failed estimates and keyed support.}
\details{Deleting a cluster may change the surviving aggregate weights. A deletion
that removes a complete time period rebuilds the time grid and comparison bases.
No failed required deletion is discarded. Native analytic variance remains unavailable.}
