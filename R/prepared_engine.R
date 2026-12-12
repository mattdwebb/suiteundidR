# Observation primitives and local nuisance estimates are immutable within one
# sample. Assignment-specific controls, targets, support and weights stay in core.
.suite_compile <- function(z,kind,ccc) {
  k <- ncol(z$x);means <- matrix(NA_real_,z$G,z$T);xm <- array(0,c(z$G,z$T,k))
  cx <- z$x;cy <- z$y
  for(i in seq_len(z$G))for(t in seq_len(z$T)) {
    rows <- z$rows[[(i-1L)*z$T+t]]
    if(!length(rows))next
    means[i,t] <- mean(z$y[rows])
    cy[rows] <- cy[rows]-means[i,t]
    if(k) {
      xm[i,t,] <- colMeans(z$x[rows,,drop=FALSE])
      cx[rows,] <- sweep(cx[rows,,drop=FALSE],2,xm[i,t,])
    }
  }
  cache <- list(means=means,xm=xm,centered_x=cx,centered_y=cy,pairs=list())
  if(kind=="didint" && k && ccc %in% c("int","state")) {
    cache$slopes <- array(0,c(z$G,z$T,k));cache$intercept <- means
    cache$slope_null <- vector("list",z$G*z$T)
    blocks <- if(ccc=="int")z$cell else z$s
    for(rows in split(seq_along(z$y),blocks)) {
      fit <- .suite_ols(cx[rows,,drop=FALSE],cy[rows])
      cells <- unique(cbind(z$s[rows],z$tt[rows]))
      for(j in seq_len(nrow(cells))) {
        i <- cells[j,1];t <- cells[j,2]
        cache$slopes[i,t,] <- fit$beta
        cache$slope_null[[(i-1L)*z$T+t]] <- fit$null
        cache$intercept[i,t] <- means[i,t]-sum(xm[i,t,]*fit$beta)
      }
    }
  }
  if(kind=="undid" && k)for(g in sort(unique(z$a[z$a>0]))) {
    if(!any(z$times<g))next
    base <- max(which(z$times<g))
    for(t in which(z$times>=g)) {
      value <- rep(NA_real_,z$G)
      for(i in seq_len(z$G)) {
        if(!all(z$n[i,c(base,t)]>0))next
        rows <- c(z$rows[[(i-1L)*z$T+base]],z$rows[[(i-1L)*z$T+t]])
        x <- cbind(1,as.numeric(z$tt[rows]==t),z$x[rows,,drop=FALSE])
        fit <- .suite_ols(x,z$y[rows]);target <- as.numeric(seq_len(ncol(x))==2L)
        if(max(abs(target%*%fit$null))<=1e-9*max(1,abs(target)))value[i] <- fit$beta[2L]
      }
      cache$pairs[[paste(base,t,sep=":")]] <- value
    }
  }
  z$compiled <- cache
  z
}

.suite_prepare_inputs <- function(data,outcome,time,cluster,gvar=NULL,treatment=NULL,
  covariates=character(),unit=NULL,data_mode="auto",weights=NULL,control_group="never",
  weighting="both",aggregation_weights="post",ccc="int",adoption="auto",kind) {
  if(!is.null(weights)||control_group!="never"||weighting!="both")
    .suite_error("UNSUPPORTED","only unweighted observations, never controls, weighting=both")
  if(!ccc %in% c("int","hom","state","time")) .suite_error("UNSUPPORTED","unsupported CCC specification")
  aggregation_weights <- match.arg(aggregation_weights,c("post","comparison"))
  adoption <- match.arg(adoption,c("auto","common","staggered"))
  z <- .suite_prepare(data,outcome,time,cluster,gvar,treatment,covariates,unit,data_mode)
  z$aggregation_weights <- aggregation_weights;z$adoption <- adoption
  structure(list(z=.suite_compile(z,kind,ccc),kind=kind,ccc=ccc),class=paste0("prepared_suite_",kind))
}

.suite_evaluate_prepared <- function(prepared,assignment=NULL,omit=NULL,kind) {
  if(!inherits(prepared,paste0("prepared_suite_",kind))) .suite_error("INVALID_INPUT","wrong prepared estimator")
  z <- prepared$z;a <- if(is.null(assignment))z$a else as.numeric(assignment)
  if(length(a)!=z$G || any(!is.finite(a)) || !identical(sort(a),sort(z$a)))
    .suite_error("INVALID_INPUT","assignment must preserve original cohort counts")
  dropped <- if(is.null(omit))integer()else match(as.character(omit),as.character(z$states))
  if(anyNA(dropped)) .suite_error("INVALID_INPUT","unknown omitted cluster")
  active <- setdiff(seq_len(z$G),dropped)
  core <- .suite_core(z,a,kind,prepared$ccc,dropped)
  c(core,list(status="PASS",estimator=kind,
    estimator_version=if(kind=="undid")"3.0.2.9000"else"0.1.0",
    target_label=paste(kind,"ATT(s,t)-first aggregate; target-cell size weights"),
    nobs=sum(z$s %in% active),nclusters=length(active),clusters=z$states[active],
    assignment=a[active],cohorts_used=sort(unique(a[active][a[active]>0])),
    data_mode=z$data_mode,covariates_used=z$covariates,
    covariate_mode=if(kind=="undid")"silo-specific pair slopes"else paste("target-standardized",prepared$ccc),
    weighting_scheme=if(z$aggregation_weights=="comparison")"comparison-period counts within cohort-time; post counts across cohort-times"else"treated post-period counts",
    control_group="never",native=list(status="UNSUPPORTED",standard_error=NA_real_,p_value=NA_real_),
    ri_t_native=list(status="UNSUPPORTED",p_value=NA_real_)))
}

.suite_prepared_deletions <- function(prepared,assignment=NULL) {
  ids <- as.character(prepared$z$states)
  setNames(lapply(ids,function(id)tryCatch(
    list(status="PASS",value=.suite_evaluate_prepared(prepared,assignment,id,prepared$kind),reason=""),
    error=function(e)list(status=if(inherits(e,"suite_error"))e$reason else "NUMERICAL_FAILURE",
      value=NULL,reason=conditionMessage(e)))),ids)
}
