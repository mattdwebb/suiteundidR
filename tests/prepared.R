library(suiteundidR)
eq <- function(x,y) stopifnot(isTRUE(all.equal(x,y,tolerance=2e-10,check.attributes=FALSE)))
d <- expand.grid(state=1:8,time=1:8,person=1:6)
d$g <- c(4,6,0,0,0,0,0,0)[d$state]
d$x <- sin(d$person*.71+d$time*.31+d$state*.19)
d$y <- .2*d$state+.1*d$time+.3*d$x+sin(d$person*.17+d$state*d$time*.23)
d$id <- paste(d$state,d$person,sep="_")

prepare <- prepare_undid;evaluate <- evaluate_undid;deleted <- delete_undid
fresh <- suite_undid
for(ccc in "int") {
  extra <- list()
  for(data in list(d,d[!(d$state==3 & d$time==2),])) {
    args <- c(list(data=data,outcome="y",time="time",cluster="state",gvar="g",covariates="x",data_mode="rcs"),extra)
    p <- do.call(prepare,args)
    assignments <- list(p$z$a,rev(p$z$a))
    for(a in assignments) {
      dd <- data;dd$g <- a[match(dd$state,p$z$states)]
      all <- deleted(p,a);stopifnot(length(all)==8L)
      for(i in seq_along(p$z$states)) {
        args$data <- dd[dd$state!=p$z$states[i],]
        ref <- tryCatch(do.call(fresh,args),error=function(e)e)
        got <- tryCatch(evaluate(p,a,p$z$states[i]),error=function(e)e)
        if(inherits(ref,"error"))stopifnot(inherits(got,"error")) else {
          eq(ref,got);eq(all[[i]]$value,got)
        }
      }
    }
  }
}
# Deleting the sole owner of a period changes the surviving cohort base.
s <- expand.grid(state=1:6,time=c(1,2,4),person=1:3)
s <- rbind(s,data.frame(state=6,time=3,person=1:3))
s$g <- c(2,4,0,0,0,0)[s$state]
s$y <- .2*s$state*s$time+sin(s$time+s$state+s$person)
p <- prepare(s,"y","time","state",gvar="g")
ref <- fresh(s[s$state!=6,],"y","time","state",gvar="g")
got <- evaluate(p,omit=6)
eq(got,ref)
stopifnot(abs(got$estimate-(-.1081269))<1e-7)
cat("PASS prepared undid: reassignment, every deletion, CCC, sparse period support\n")
