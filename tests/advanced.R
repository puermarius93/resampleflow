library(resampleflow)
local({
  f <- function(d,i) c(mean=mean(d[i]),sd=sd(d[i]))
  p <- resampleflow_plan(1:30,f,R=30L,candidates=1L,pilot=2L,memory_mb=4096,reserve_mb=0)
  stopifnot(p$workers==1L, all(is.finite(p$benchmark$projected_seconds)),
            all(p$benchmark$projected_low<=p$benchmark$projected_seconds),
            all(p$benchmark$projected_high>=p$benchmark$projected_seconds))
  stopifnot(inherits(try(resampleflow_plan(1:30,f,R=30L,candidates=1L,pilot=2L,memory_mb=64,reserve_mb=0),silent=TRUE),'try-error'))
  v <- resampleflow_validate(1:30,f,function(d,i) f(d,i)+1,R=3L,exports=list(f=f))
  stopifnot(!v$passed,identical(v$discordant_replicates,1:3))
  path <- tempfile(); on.exit(unlink(path,recursive=TRUE))
  a <- resampleflow(1:30,f,R=5L,checkpoint=path)
  unlink(file.path(path,'rep_00000003.rds'))
  b <- resampleflow_recover(path)
  stopifnot(identical(a$t,b$t))
})
