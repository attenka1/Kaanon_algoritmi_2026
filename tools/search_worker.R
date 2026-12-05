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
  if(!file.rename(temporary,path)) stop(paste('Tallennus epäonnistui:',path))
}
write_atomic(Sys.getpid(),'pid.rds')
status <- tryCatch({
  engine <- new.env()
  source(file.path(root,'R','kaanon.R'),local=engine)
  native_mode <- Sys.getenv('KAANON_NATIVE',unset='auto')
  if(native_mode=='1' || (native_mode=='auto' && requireNamespace('kaanon',quietly=TRUE))) {
    native <- asNamespace('kaanon')
    for(symbol in c('C_kaanon_active_rows','C_kaanon_pair_rules'))
      engine[[symbol]] <- get(symbol,envir=native,inherits=FALSE)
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
  callbacks <- list(progress=progress,cancel=cancel)
  if(job$method=='kaanon_generate') {
    callbacks$save_partial <- function(value) write_atomic(value,'partial.rds')
    if(job$kind=='main') {
      callbacks$save_checkpoint <- function(state)
        write_atomic(list(version=1L,state=state),'checkpoint.rds')
      if(!is.null(job$resume_from)) {
        previous <- readRDS(file.path(dirname(folder),basename(job$resume_from),'checkpoint.rds'))
        if(!identical(previous$version,1L) || is.null(previous$state))
          stop('Tallennettu hakutila ei sovi tähän ohjelmaversioon.')
        callbacks$resume_checkpoint <- previous$state
      }
    }
  }
  list(result=do.call(get(job$method,envir=engine),c(job$args,callbacks)))
},error=function(e) list(error=conditionMessage(e)))
if(dir.exists(folder)) write_atomic(status,'result.rds')
