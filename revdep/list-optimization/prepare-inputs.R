# Rscript prepare-inputs.R NEW_INPUT_DIR MAIN_COMMIT CAND_COMMIT [TARBALL_CACHE]
args <- commandArgs(TRUE)
stopifnot(length(args) %in% c(3L,4L),all(grepl('^[0-9a-f]{7,40}$',args[2:3])))
root <- args[1]
if(file.exists(file.path(root,'PREPARED'))) stop('Choose a fresh input directory.')
dir.create(file.path(root,'tarballs'),recursive=TRUE,showWarnings=FALSE)
metadata <- read.csv('revdep/list-optimization/final-20261203/targeted-tarballs.csv',stringsAsFactors=FALSE)
write.csv(metadata,file.path(root,'tarball-metadata.csv'),row.names=FALSE)
for(i in 1:2) {
 version <- c('main','candidate')[i]
 archive <- file.path(root,paste0(version,'.tar'))
 stopifnot(system2('git',c('archive','--format=tar',paste0('--output=',shQuote(archive)),shQuote(args[i+1L])))==0L)
}
for(i in seq_len(nrow(metadata))) {
 name <- paste0(metadata$Package[i],'_',metadata$Version[i],'.tar.gz')
 dest <- file.path(root,'tarballs',name)
 cached <- if(length(args)==4L) file.path(args[4],name) else ''
 if(nzchar(cached) && file.exists(cached)) {
  stopifnot(file.copy(cached,dest,overwrite=FALSE))
 } else {
  url <- paste0('https://cran.r-project.org/src/contrib/',name)
  ok <- tryCatch(isTRUE(download.file(url,dest,mode='wb')==0L),error=function(e)FALSE)
  if(!ok) download.file(paste0('https://cran.r-project.org/src/contrib/Archive/',metadata$Package[i],'/',name),dest,mode='wb')
 }
 stopifnot(unname(tools::md5sum(dest))==metadata$MD5sum[i])
 # Inspect the complete archive; a successful download alone is insufficient.
 stopifnot(length(untar(dest,list=TRUE))>0L)
}
writeLines(c(paste('main',args[2]),paste('candidate',args[3])),file.path(root,'PREPARED'))
cat('Prepared verified paired-check inputs:',root,'\n')
