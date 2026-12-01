# Read-only characterization of existing public policy and edge cases.
# Rscript --vanilla tools/benchmark/as-units-investigation/characterize.R LIB DEPS PREFIX
args<-commandArgs(TRUE);stopifnot(length(args)==3L)
.libPaths(c(normalizePath(args[1]),normalizePath(args[2]),.libPaths()))
library(units)
stopifnot(requireNamespace("quantities",quietly=TRUE),requireNamespace("errors",quietly=TRUE))
dir.create(dirname(args[3]),recursive=TRUE,showWarnings=FALSE)
h<-mixed_units(c(a=1,b=100),c("m","cm"))
cases<-alist(normal=as_units(h),single=as_units(h[1]),empty=as_units(h[FALSE]),
  duplicate_names={z<-h;names(z)<-c("a","a");as_units(z)},
  missing_names={z<-h;names(z)<-c("",NA_character_);as_units(z)},
  null_later=as_units(h[c(1,NA)]),null_first=as_units(h[c(NA,1)]),
  known_na=as_units(mixed_units(c(1,NA_real_),c("m","cm"))),
  nonconvertible=as_units(mixed_units(1:2,c("m","s"))),
  allow_mixed={old<-units_options("allow_mixed");units_options(allow_mixed=TRUE);
    tryCatch(as_units(mixed_units(1:2,c("m","s"))),finally=units_options(allow_mixed=old))},
  explicit_target_ignored=as_units(h,value="cm"),
  extra_metadata={z<-h;attr(z[[1]],"note")<-"extra";as_units(z)},
  nonscalar={z<-h;z[[2]]<-set_units(1:2,cm);as_units(z)},
  inner_names={z<-h;names(z[[2]])<-"inner";as_units(z)},
  integers=as_units(units:::.as.mixed_units(list(units:::.as.units(1L,units(h[[1]])),
                                               units:::.as.units(2L,units(h[[1]]))))),
  quantities={q<-errors::set_errors(h,.1);as_units(q)},
  quantities_sharing={q<-errors::set_errors(h,.1);list(input=q,result=as_units(q))})
capture<-function(expr) {
 warnings<-messages<-character();error<-NULL
 value<-tryCatch(withCallingHandlers(eval(expr),warning=function(w){warnings<<-c(warnings,conditionMessage(w));invokeRestart("muffleWarning")},
 message=function(m){messages<<-c(messages,conditionMessage(m));invokeRestart("muffleMessage")}),
 error=function(e){error<<-list(class=class(e),message=conditionMessage(e));NULL})
 list(value=value,error=error,warnings=warnings,messages=messages)
}
observations<-lapply(cases,capture)
# Demonstrate existing public method delegation, without installing a package change.
ns<-asNamespace("units")
original<-getS3method("c","units")
seen<-integer()
method<-function(...) {
 a<-list(...);seen<<-c(seen,length(a))
 units:::.as.units(rep(42,length(a)),units(a[[1L]]))
}
unlockBinding("c.units",ns);assign("c.units",method,envir=ns);lockBinding("c.units",ns)
registerS3method("c","units",method,envir=ns)
observations$override<-tryCatch({
 result<-capture(quote(as_units(h)))
 observations$override_many<-capture(quote(as_units(unname(mixed_units(rep(1,100),"m")))))
 result
},finally={
 unlockBinding("c.units",ns);assign("c.units",original,envir=ns);lockBinding("c.units",ns)
 registerS3method("c","units",original,envir=ns)
})
stopifnot(identical(as.numeric(observations$override$value),c(42,42)),identical(seen,c(2L,100L)))
rows<-lapply(names(observations),function(n) {
 r<-observations[[n]];v<-r$value
 data.frame(case=n,status=if(is.null(r$error))"value" else "error",type=typeof(v),length=length(v),
  class=paste(class(v),collapse="/"),names=paste(capture.output(dput(names(v))),collapse=" "),
  value=paste(capture.output(dput(v)),collapse=" "),
  error=if(is.null(r$error))"" else r$error$message,warnings=paste(r$warnings,collapse=" | "))
})
write.csv(do.call(rbind,rows),paste0(args[3],"-behavior.csv"),row.names=FALSE)
saveRDS(observations,paste0(args[3],"-behavior.rds"))
writeLines(c(paste("c.units override argument counts:",paste(seen,collapse=",")),capture.output(sessionInfo())),paste0(args[3],"-session.txt"))
