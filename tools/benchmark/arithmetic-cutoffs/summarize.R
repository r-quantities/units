args <- commandArgs(TRUE)
out <- if(length(args)) args[1] else 'tools/benchmark/arithmetic-cutoffs'
z <- do.call(rbind,lapply(list.files(out,pattern='^runs-.*[.]csv$',full.names=TRUE),read.csv))
write.csv(z,file.path(out,'all-runs.csv'),row.names=FALSE)
a <- aggregate(ms~n+k+operation+stage,z,median)
w <- reshape(a,idvar=c('n','k','operation'),timevar='stage',direction='wide')
w$current_over_elementwise_pct <- 100*(w$ms.current/w$ms.elementwise-1)
w$forced_over_elementwise_pct <- 100*(w$ms.forced/w$ms.elementwise-1)
w$early_minus_current_us <- 1000*(w$ms.early-w$ms.current)
w <- w[order(w$n,w$k,w$operation),]
write.csv(w,file.path(out,'summary.csv'),row.names=FALSE)
print(w[,c('n','k','operation','ms.current','ms.elementwise','ms.forced','early_minus_current_us')],row.names=FALSE)
