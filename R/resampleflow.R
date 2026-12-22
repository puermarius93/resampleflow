# Preserve caller RNG, including absence of a seed.
.bf_rng <- function(expr) {
  kind <- RNGkind(); had <- exists('.Random.seed', .GlobalEnv, inherits=FALSE)
  if (had) old <- get('.Random.seed', .GlobalEnv)
  on.exit({do.call(RNGkind, as.list(kind)); if(had) assign('.Random.seed',old,.GlobalEnv) else if(exists('.Random.seed',.GlobalEnv,inherits=FALSE)) rm('.Random.seed',envir=.GlobalEnv)}, add=TRUE)
  force(expr)
}
.bf_write <- function(x,path) {
  tmp <- tempfile(tmpdir=dirname(path)); on.exit(unlink(tmp))
  saveRDS(x,tmp); if(!file.rename(tmp,path)) stop('Checkpoint write failed: ',path)
}
.bf_task <- function(i, cfg, path) {
  f <- file.path(path,sprintf('rep_%08d.rds',i))
  if(file.exists(f)) return(invisible(NULL))
  ans <- .bf_rng({
    RNGkind('L\'Ecuyer-CMRG','Inversion','Rejection')
    assign('.Random.seed',cfg$streams[[i]],.GlobalEnv)
    warnings <- character()
    tryCatch(withCallingHandlers({
      idx <- unlist(lapply(cfg$groups,function(g) g[sample.int(length(g),length(g),replace=TRUE)]),use.names=FALSE)
      v <- cfg$statistic(cfg$data,idx)
      if(!is.numeric(v)||is.complex(v)||!is.null(dim(v))||!length(v)||any(!is.finite(v))) stop('Statistic must return a finite numeric vector')
      list(ok=TRUE,value=v,warnings=warnings)
    },warning=function(w){warnings <<- c(warnings,conditionMessage(w)); invokeRestart('muffleWarning')}),error=function(e) list(ok=FALSE,error=conditionMessage(e),warnings=warnings))
  })
  ans$worker_peak_mb <- .bf_rss(); ans$id <- as.integer(i); ans$signature <- cfg$signature
  .bf_write(ans,f); invisible(NULL)
}
.bf_config <- function(path) {
  cfg <- readRDS(file.path(path,'config.rds'))
  sig <- cfg$signature; cfg$signature <- NULL
  if(!identical(sig,digest::digest(cfg,algo='sha256'))) stop('Configuration integrity check failed')
  cfg$signature <- sig
  if(!identical(cfg$Rversion,R.version.string)||!identical(cfg$version,as.character(utils::packageVersion('resampleflow')))) stop('Runtime version differs from original run')
  cfg
}
.bf_collect <- function(cfg,path) {
  rows <- lapply(seq_len(cfg$R),function(i){
    f <- file.path(path,sprintf('rep_%08d.rds',i)); if(!file.exists(f)) return(NULL)
    x <- readRDS(f); if(!identical(x$id,i)||!identical(x$signature,cfg$signature)) stop('Invalid checkpoint: ',f); x
  })
  ok <- vapply(rows,function(x)isTRUE(x$ok),logical(1)); done <- !vapply(rows,is.null,logical(1))
  vals <- lapply(rows[ok],`[[`,'value'); mat <- NULL
  if(length(vals)) {
    if(!all(vapply(vals,function(v) length(v)==length(vals[[1]])&&identical(names(v),names(vals[[1]])),logical(1)))) stop('Inconsistent statistic output')
    mat <- do.call(rbind,vals)
  }
  structure(list(t=mat,R=cfg$R,completed=sum(done),valid=sum(ok),failed=sum(done & !ok),errors=rows[done & !ok],warnings=lapply(rows[done],`[[`,'warnings'),checkpoint=path,worker_peak_mb=vapply(rows[done],function(x) if(is.null(x$worker_peak_mb)) NA_real_ else x$worker_peak_mb,numeric(1))),class='resampleflow')
}
resampleflow <- function(data, statistic, R=1000L, workers=1L, seed=123L, strata=NULL, checkpoint=tempfile('resampleflow-'), packages=character(), exports=list()) {
  if(identical(workers,'auto')) workers <- resampleflow_plan(data,statistic,R=R,seed=seed,strata=strata,packages=packages,exports=exports,pilot=max(2L,min(12L,R)))$workers
  stopifnot(is.function(statistic),length(R)==1L,is.finite(R),R>=1,R==as.integer(R),length(seed)==1L,is.finite(seed),seed==as.integer(seed),is.list(exports))
  n <- NROW(data); stopifnot(n>0)
  if(!is.null(strata)) stopifnot(length(strata)==n,!anyNA(strata))
  if(length(exports)) stopifnot(!is.null(names(exports)),all(nzchar(names(exports))),!anyDuplicated(names(exports)))
  if(file.exists(checkpoint)) stop('Checkpoint already exists; use resampleflow_resume()')
  groups <- if(is.null(strata)) list(seq_len(n)) else unname(split(seq_len(n),strata,drop=TRUE))
  streams <- .bf_rng({RNGkind('L\'Ecuyer-CMRG','Inversion','Rejection'); set.seed(seed); s <- vector('list',R); s[[1L]] <- .Random.seed; if(R>1L) for(i in 2:R) s[[i]] <- parallel::nextRNGStream(s[[i-1L]]); s})
  cfg <- list(data=data,statistic=statistic,R=as.integer(R),groups=groups,streams=streams,packages=packages,exports=exports,Rversion=R.version.string,version=as.character(utils::packageVersion('resampleflow')))
  cfg$signature <- digest::digest(cfg,algo='sha256')
  dir.create(checkpoint,recursive=TRUE); .bf_write(cfg,file.path(checkpoint,'config.rds'))
  resampleflow_resume(checkpoint,workers)
}
resampleflow_resume <- function(checkpoint,workers=1L) {
  stopifnot(length(workers)==1L,is.finite(workers),workers>=1,workers==as.integer(workers))
  path <- normalizePath(checkpoint,mustWork=TRUE); cfg <- .bf_config(path)
  lock <- file.path(path,'.running'); if(!dir.create(lock,showWarnings=FALSE)) stop('Run locked; remove .running only after verifying no process is active')
  on.exit(unlink(lock,recursive=TRUE),add=TRUE)
  before <- .bf_collect(cfg,path)
  ids <- which(!file.exists(file.path(path,sprintf('rep_%08d.rds',seq_len(cfg$R)))))
  if(!length(ids)) return(before)
  # PSOCK even for one worker: consistent isolated execution environment.
  cl <- parallel::makePSOCKcluster(min(workers,length(ids)))
  on.exit(parallel::stopCluster(cl),add=TRUE,after=FALSE)
  parallel::clusterCall(cl,function(pkgs,objects){for(p in pkgs) library(p,character.only=TRUE); if(length(objects)) list2env(objects,.GlobalEnv); NULL},cfg$packages,cfg$exports)
  parallel::clusterExport(cl,c('cfg','path'),envir=environment())
  worker <- function(i) {
    ns <- asNamespace('resampleflow')
    get('.bf_task', envir=ns)(i, get('cfg', .GlobalEnv), get('path', .GlobalEnv))
  }
  environment(worker) <- baseenv()
  for(batch in split(ids,ceiling(seq_along(ids)/max(1L,2L*workers)))) {
    parallel::parLapplyLB(cl,batch,worker,chunk.size=1L)
  }
  .bf_collect(cfg,path)
}
resampleflow_status <- function(checkpoint) .bf_collect(.bf_config(checkpoint),checkpoint)
print.resampleflow <- function(x,...) {cat('Bootstrap:',x$completed,'/',x$R,'attempted;',x$valid,'valid;',x$failed,'failed\n'); invisible(x)}
confint.resampleflow <- function(object,parm,level=.95,...) {
  if(object$valid!=object$R||object$R<2L) stop('Complete successful run required')
  stopifnot(length(level)==1L,is.finite(level),level>0,level<1)
  m <- object$t; if(!missing(parm)) m <- m[,parm,drop=FALSE]
  t(apply(m,2,stats::quantile,probs=c((1-level)/2,(1+level)/2),names=TRUE))
}
resampleflow_benchmark <- function(data,statistic,R=20L,workers=c(1L,2L),seed=123L,...) {
  do.call(rbind,lapply(workers,function(w){p <- tempfile('bf-pilot-'); on.exit(unlink(p,recursive=TRUE),add=TRUE); tm <- system.time(x <- resampleflow(data,statistic,R=R,workers=w,seed=seed,checkpoint=p,...)); data.frame(workers=w,seconds=unname(tm['elapsed']),valid=x$valid,failed=x$failed)}))
}

# Sample process RSS after each statistic; not a true peak measurement.
.bf_rss <- function() tryCatch(as.numeric(ps::ps_memory_info()[['rss']])/1024^2,error=function(e) NA_real_)

resampleflow_recover <- function(checkpoint, workers=1L, unlock=FALSE) {
  path <- normalizePath(checkpoint,mustWork=TRUE)
  cfg <- .bf_config(path)
  lock <- file.path(path,'.running')
  if(dir.exists(lock)) {
    if(!isTRUE(unlock)) stop('Run locked; verify all original processes have stopped before unlock=TRUE')
    unlink(lock,recursive=TRUE)
  }
  # Validate existing checkpoints; never silently replace corrupt or failed attempts.
  .bf_collect(cfg,path)
  resampleflow_resume(path,workers)
}
