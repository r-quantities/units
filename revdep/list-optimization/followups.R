options(repos=c(CRAN='https://cloud.r-project.org'),timeout=1200)
Sys.setenv(R_PROFILE='/dev/null',R_PROFILE_USER='/dev/null',R_ENVIRON_USER='/dev/null')
bspm::disable()
root <- '/output'
for(version in c('main','candidate')) {
 source <- file.path(root,'source',version);lib <- file.path(root,'library',version)
 dir.create(source,recursive=TRUE,showWarnings=FALSE)
 dir.create(lib,recursive=TRUE,showWarnings=FALSE)
 if(!file.exists(file.path(lib,'units','DESCRIPTION'))) {
  untar(paste0('/input/',version,'.tar'),exdir=source)
  stopifnot(system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',lib),source),stdout=file.path(root,paste0('install-',version,'.log')),stderr=file.path(root,paste0('install-',version,'.log')))==0L)
 }
}
metadata <- read.csv('/input/tarball-metadata.csv',stringsAsFactors=FALSE)
packages <- metadata$Package
rows <- list()
for(package in packages) for(version in c('main','candidate')) {
 if(file.exists('/control/STOP')) {message('Stop requested; follow-up checkpoint preserved.');quit(status=0L)}
 tarball <- Sys.glob(paste0('/input/tarballs/',package,'_*.tar.gz'))
 stopifnot(length(tarball)==1L,unname(tools::md5sum(tarball))==metadata$MD5sum[metadata$Package==package])
 directory <- file.path(root,'checks',package,version)
 dir.create(directory,recursive=TRUE,showWarnings=FALSE)
 resultfile <- file.path(directory,'result.rds')
 if(file.exists(resultfile)) {
  result <- readRDS(resultfile)
 } else {
  lib <- file.path(root,'library',version)
  probe <- callr::r(function() {library(units);list(path=find.package('units'),native=exists('mixed_reconstruct',asNamespace('units'),inherits=FALSE))},libpath=c(lib,.libPaths()),system_profile=FALSE,user_profile=FALSE)
  stopifnot(normalizePath(probe$path)==normalizePath(file.path(lib,'units')),identical(probe$native,version=='candidate'))
  writeLines(capture.output(str(probe)),file.path(directory,'units-library.txt'))
  home <- file.path(root,'home',package,version)
  dir.create(home,recursive=TRUE,showWarnings=FALSE)
  flagged <- package %in% c('PKbioanalysis','WISP.data')
  env <- c(if(flagged) revdepcheck::revdep_env_vars() else character(),NOT_CRAN=if(flagged)'false' else 'true',`_R_CHECK_FORCE_SUGGESTS_`=if(flagged)'false' else 'true',HOME=home,XDG_DATA_HOME=file.path(home,'data'),XDG_CACHE_HOME=file.path(home,'cache'),XDG_CONFIG_HOME=file.path(home,'config'))
  # Retain interrupted check directories; a resumed attempt gets a fresh directory.
  checkdir <- file.path(directory,paste0('attempt-',length(list.files(directory,pattern='^attempt-'))+1L))
  message('Checking ',package,' against ',version)
  result <- tryCatch(rcmdcheck::rcmdcheck(tarball,check_dir=checkdir,libpath=c(lib,.libPaths()),args=c('--no-manual','--no-build-vignettes'),env=env,error_on='never',timeout=7200),error=identity)
  saveRDS(result,resultfile)
 }
 infrastructure <- inherits(result,'error')
 rows[[paste(package,version)]] <- data.frame(package=package,version=metadata$Version[metadata$Package==package],units=version,errors=if(infrastructure)NA_integer_ else length(result$errors),warnings=if(infrastructure)NA_integer_ else length(result$warnings),notes=if(infrastructure)NA_integer_ else length(result$notes),infrastructure_error=if(infrastructure)conditionMessage(result) else '')
 write.csv(do.call(rbind,rows),file.path(root,'summary.csv'),row.names=FALSE)
}
writeLines(capture.output(sessionInfo()),file.path(root,'session.txt'))
print(do.call(rbind,rows),row.names=FALSE)
