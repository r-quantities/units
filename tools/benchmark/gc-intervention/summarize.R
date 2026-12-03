args<-commandArgs(TRUE);stopifnot(length(args)==1L)
files<-list.files(args[1],pattern='^[1-8]-.*-boundary[.]csv$',full.names=TRUE)
stopifnot(length(files)==8L)
rows<-do.call(rbind,lapply(files,function(f) {
 x<-read.csv(f);p<-strsplit(basename(f),'-',fixed=TRUE)[[1]]
 x$process<-p[1];x$version<-p[2]
 secondary<-read.csv(sub('-boundary[.]csv$','-target.csv',f))
 stopifnot(identical(x$condition,secondary$condition))
 x$secondary_median_ms<-secondary$median_ms;x$secondary_allocated_bytes<-secondary$allocated_bytes
 x
}))
write.csv(rows,file.path(args[1],'individual-runs.csv'),row.names=FALSE)
fields<-c('boundary_elapsed_s','first_call_elapsed_s','first_call_gc_elapsed_s','combined_elapsed_s','secondary_median_ms')
a<-aggregate(rows[fields],rows[c('version','condition')],median)
write.csv(a,file.path(args[1],'summary.csv'),row.names=FALSE)
print(a)
