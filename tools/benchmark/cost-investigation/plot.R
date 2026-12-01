# Rscript --vanilla plot.R (after analyze.R)
args<-commandArgs(TRUE);out<-if(length(args))args[1] else 'tools/benchmark/cost-investigation/raw'
x<-read.csv('tools/benchmark/cost-investigation/operations.csv')
confirmed<-read.csv(file.path(out,'drop-confirmation.csv'))
png(file.path(out,'cost-curves.png'),width=1600,height=1000,res=160)
par(mfrow=c(2,2),mar=c(4.2,4.4,2.4,1))
for(op in c('drop','scale','add')) {
 a<-subset(x,n==300 & distribution=='balanced' & ordering=='shuffle' & pair=='same' & special=='plain' & operation==op)
 a<-a[order(a$groups),]
 plot(a$groups/a$n,a$ms.complete/a$ms.fallback,type='b',pch=19,lwd=2,col='#24689b',xlim=c(0,1),ylim=c(0,max(1.3,a$ms.complete/a$ms.fallback)),xlab='Actual groups / elements',ylab='Grouped / fallback elapsed time',main=paste(switch(op,drop='Dropping units',scale='Scalar multiplication',add='Addition'),'— 300 values'))
 abline(h=1,lty=2,col='grey40');abline(v=.5,lty=3,col='grey60')
}
a<-subset(confirmed,n==10000 & k==2000 & shape!='balanced')
z<-aggregate(a$ms,a[c('shape','stage')],median);mat<-xtabs(x~stage+shape,z)
barplot(mat,beside=TRUE,col=c('#555555','#24689b','#79aaa2'),ylab='Elapsed time (ms)',main='Same frequencies; block order changes',names.arg=c('Dominant first','Dominant last'))
legend('topright',legend=rownames(mat),fill=c('#555555','#24689b','#79aaa2'),bty='n',cex=.8)
dev.off()
