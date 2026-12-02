# Rscript --vanilla prepare.R OUTPUT
out<-commandArgs(TRUE)[1];dir.create(file.path(out,'expected'),recursive=TRUE,showWarnings=FALSE)
rows<-list();add<-function(s,ops)for(op in ops)rows[[length(rows)+1L]]<<-data.frame(scenario=s,workload=op)
ops<-c('scale','scale_left','divide','divide_left','add','subtract','multiply_matched','multiply_pairs','divide_pairs','equal','not_equal')
for(s in c('empty','scalar','small-8'))add(s,ops)
add('small-8','known_missing_scale');add('scalar','unknown_missing_scale')
add('large-2000','multiply_pairs');add('medium-8','multiply_pairs')
for(s in c('large-1','large-2000','medium-2','medium-8'))add(s,'as_units')
for(s in c('large-2000','medium-2','medium-8','small-2'))add(s,'loop_slice')
add('large-2000',c('loop_extract','scalar_slice'));add('medium-8','scalar_extract')
add('quantities-2',c('divide','scale_left'))
cases<-unique(do.call(rbind,rows));cases$key<-paste(cases$scenario,cases$workload,sep='--')
write.csv(cases,file.path(out,'cases.csv'),row.names=FALSE)
expected<-readRDS('tools/benchmark/full-comparison/raw/main-1-checks.rds')
for(i in seq_len(nrow(cases))) {
 name<-paste(cases$scenario[i],cases$workload[i],sep='/');stopifnot(name%in%names(expected))
 saveRDS(expected[[name]],file.path(out,'expected',paste0(cases$key[i],'.rds')))
}
cat(nrow(cases),'isolated cases selected; expected results extracted.\n')
