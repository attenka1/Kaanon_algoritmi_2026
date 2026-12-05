# Independent R process for searches started by the Shiny session.
args <- commandArgs(trailingOnly=TRUE)
if(length(args)!=3L || !dir.exists(args[2L]))
  stop('Hakuprosessi tarvitsee projektihakemiston, työtilan ja käynnistäjän prosessitunnuksen.')
root <- args[1L]
folder <- args[2L]
owner <- as.integer(args[3L])
write_atomic <- function(value,name) {
  path <- file.path(folder,name)
  temporary <- paste0(path,'.tmp')
  saveRDS(value,temporary)
  file.rename(temporary,path)
}
write_atomic(Sys.getpid(),'pid.rds')
status <- tryCatch({
  engine <- if(Sys.getenv('KAANON_NATIVE')=='1') asNamespace('kaanon') else {
    source(file.path(root,'R','kaanon.R'),local=TRUE)
    environment()
  }
  job <- readRDS(file.path(folder,'request.rds'))
  last_owner_check <- -Inf
  cancel <- function() {
    if(file.exists(file.path(folder,'stop'))) return(TRUE)
    now <- proc.time()[3L]
    if(now-last_owner_check<1) return(FALSE)
    last_owner_check <<- now
    !dir.exists(folder) || !isTRUE(tools::pskill(owner,signal=0L))
  }
  last_progress <- -Inf
  progress <- function(p) {
    now <- proc.time()[3L]
    if(p$stage=='done' || now-last_progress>=0.15) {
      last_progress <<- now
      if(dir.exists(folder)) write_atomic(p,'progress.rds')
    }
  }
  list(result=do.call(get(job$method,envir=engine),c(job$args,list(progress=progress,cancel=cancel))))
},error=function(e) list(error=conditionMessage(e)))
if(dir.exists(folder)) write_atomic(status,'result.rds')
