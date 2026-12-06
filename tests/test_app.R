old_settings_path <- getOption('kaanon.settings_file')
test_settings_path <- tempfile()
old_archive <- getOption('kaanon.search_archive')
test_archive <- tempfile()
options(kaanon.settings_file=test_settings_path,kaanon.search_archive=test_archive)
stopifnot(is.function(shiny::as.shiny.appobj(getwd())$serverFuncSource()))
source('app.R')
await_search <- function(session,job) {
  deadline <- Sys.time()+10
  while(!is.null(shiny::isolate(job()))) {
    stopifnot(Sys.time()<deadline)
    Sys.sleep(0.02)
    session$elapse(150)
  }
}

shiny::testServer(server, {
  session$setInputs(file=list(name='demo.musicxml',datapath=normalizePath('examples/demo.musicxml')),
    source_voices='1',single=FALSE,bars=4,mode='canon',voices='2',forms=character(),
    factors='1',delay_min=1,delay_max=2,delay_step=1,
    transpositions='-12,0,12',low=36,high=96,overlap=1,
    errors=0,parallels=TRUE,crossing=FALSE,leap=12,repair=FALSE,
    repair_mode='strict',shift=2,changes=4,nodes=100,seconds=3,candidates=100,results=3)
  stopifnot(nrow(loaded()$notes)>0)
  session$setInputs(run=1)
  await_search(session,search_job)
  r <- result()
  stopifnot(inherits(r,'kaanon_result'),length(r$results)>0)
  session$setInputs(selected='1')
  stopifnot(selected()$evaluation$valid)
  session$setInputs(gap=1,out_num=4,out_den='4',tempo=60)
  session$setInputs(playback_tempo=96)
  stopifnot(jsonlite::fromJSON(output$canon_play_data)$tempo==96,input$tempo==60)
  # Aja oikea latauskasittelija: vastauksen on oltava XML:aa, ei HTML-sivu.
  downloaded <- output$xml
  stopifnot(file.exists(downloaded),basename(downloaded)=='kaanon.musicxml')
  xml <- readLines(downloaded,warn=FALSE)
  stopifnot(any(grepl('<score-partwise',xml,fixed=TRUE)),!any(grepl('<html',xml,fixed=TRUE)))
  stopifnot(nrow(kaanon_read(downloaded)$notes)>0)
  session$setInputs(save_xml_local=1)
  local_file <- saved_xml()
  stopifnot(file.exists(local_file),tools::file_ext(local_file)=='musicxml')
  stopifnot(nrow(kaanon_read(local_file)$notes)>0)
  unlink(local_file)
  session$setInputs(export_best=1)
  best_download <- output$xml
  stopifnot(nrow(kaanon_read(best_download)$notes)==nrow(result()$results[[1]]$notes),
            length(export_result()$results)==1)
  # Virheellinen tai edellisen haun liian suuri valinta ei saa indeksoida listaa.
  for(value in c('99999','0','-1','1.5','bad','')) {
    session$setInputs(selected=value)
    error <- tryCatch(selected(),error=identity)
    stopifnot(inherits(error,'shiny.silent.error'))
  }
  session$setInputs(selected='1')
  stopifnot(selected()$evaluation$valid)
  # Uusi haku palauttaa tyhjan listan, vaikka vanha valinta on yha selaimessa.
  session$setInputs(min_sonorities=100000,run=2)
  await_search(session,search_job)
  stopifnot(length(result()$results)==0)
  error <- tryCatch(selected(),error=identity)
  stopifnot(inherits(error,'shiny.silent.error'),
            !grepl('subscript out of bounds',conditionMessage(error),fixed=TRUE))
  stopifnot(grepl('ei löytynyt',output$status,fixed=TRUE))
  report <- output$debug_download
  stopifnot(file.exists(report),any(grepl('Liian vahan yhteissointeja',readLines(report),fixed=TRUE)))
  for(id in c('settings','changes','errors_table','piano')) {
    value <- tryCatch(output[[id]],error=identity)
    stopifnot(!inherits(value,'error') || inherits(value,'shiny.silent.error'))
  }
})
cat('Shiny input and search OK\n')

folder <- tempfile()
dir.create(folder)
melody <- file.path(folder,'chain-input.musicxml')
write.csv(data.frame(onset=0:15,duration=1,pitch=rep(c(60,64,67,60),each=4),
  voice=1,solution=1),file.path(folder,'notes.csv'),row.names=FALSE)
write.csv(data.frame(onset=0,text='Ketjutesti'),file.path(folder,'labels.csv'),row.names=FALSE)
writeLines('4 4 60',file.path(folder,'settings.txt'))
.notation_run('write',melody,folder)
shiny::testServer(server, {
  session$setInputs(file=list(name='chain-input.musicxml',datapath=melody),
    source_voices='1',single=FALSE,bars=1,mode='canon',voices='2',phrase_chain=TRUE,
    counterpoint_chain=TRUE,chain_bank_size=500,chain_segments=3,chain_per_transition=6,distinct_themes=TRUE,
    onset_harmony=FALSE,factors='1',delay_min=1,delay_max=3,delay_step=1,
    transpositions='0',low=36,high=96,overlap=1,errors=0,parallels=FALSE,crossing=FALSE,
    leap=12,repair=FALSE,repair_mode='strict',shift=2,changes=4,nodes=100,
    seconds=10,candidates=1000,results=2,stop_after_results=TRUE)
  session$setInputs(run=1)
  await_search(session,search_job)
  bank <- result()
  stopifnot(bank$options$voices==4L,bank$options$mode=='counterpoint',length(bank$results)>0L,
    is.null(bank$chain),all(vapply(bank$results,function(r) setequal(r$notes$voice,1:4),logical(1))))
  stopifnot(identical(bank$stats$opening_phases,'balanced'),
    grepl('Ratkaisupankin teemavariantit',output$bank_variant_coverage$html,fixed=TRUE))
  session$setInputs(build_chain=1,chain_direction='any',join_in_rests=TRUE)
  await_search(session,search_job)
  r <- result()
  stopifnot(r$status=='counterpoint_chain_complete',r$chain$longest==3L,isTRUE(r$options$join_in_rests))
  session$setInputs(selected='1')
  stopifnot(selected()$segment_count==3L,grepl('Ketjuhaussa',output$status,fixed=TRUE))
  session$setInputs(extend_bank=1)
  await_search(session,search_job)
  stopifnot(length(active_bank()$results)>=length(bank$results),
    identical(bank_result()$results,bank$results))
  session$setInputs(chain_direction='decreasing',build_chain=2)
  await_search(session,search_job)
  stopifnot(result()$chain$showing_singles,result()$chain$direction=='decreasing')
  session$setInputs(show_chain_bank=1)
  stopifnot(identical(result()$results,active_bank()$results))
  session$setInputs(chain_direct=TRUE,chain_direction='increasing',random_theme_order=TRUE,run=2)
  await_search(session,search_job)
  direct <- result()
  stopifnot(identical(direct$chain$mode,'direct'),direct$chain$longest==3L,
    is.null(direct$chain_themes),length(direct$results)>0L,
    setequal(direct$stats$opening_theme_order,paste0('T',1:4)))
  session$setInputs(search_no_limit=TRUE,forms=c('I','R','RI'),
    factors=c('0.5','1','2'),candidates=1000000,run=3)
  stopifnot(!is.null(search_job()))
  progress_path <- file.path(search_job()$folder,'progress.rds')
  deadline <- Sys.time()+5
  while(!file.exists(progress_path)) {
    stopifnot(Sys.time()<deadline)
    Sys.sleep(0.02)
  }
  session$setInputs(stop_search=1)
  await_search(session,search_job)
  stopped <- result()
  stopifnot(stopped$status=='user_stop',stopped$diagnostics$termination=='user_stop',
    is.infinite(stopped$options$seconds))
})
# Closing the first browser session leaves the worker and its archive alive.
live_folder <- NULL
reconnect_archive <- tempfile()
options(kaanon.search_archive=reconnect_archive)
shiny::testServer(server, {
  session$setInputs(file=list(name='chain-input.musicxml',datapath=melody),
    source_voices='1',single=FALSE,bars=1,mode='canon',voices='2',
    phrase_chain=FALSE,counterpoint_chain=FALSE,search_no_limit=TRUE,
    factors='1',delay_min=1,delay_max=300,delay_step=1,
    transpositions=paste(c(7,-100:100),collapse=','),low=0,high=127,overlap=0,
    errors=100,parallels=FALSE,crossing=FALSE,leap=127,repair=FALSE,
    repair_mode='strict',shift=2,changes=4,nodes=100,seconds=3,candidates=1000000,results=10)
  session$setInputs(run=1)
  live_folder <<- search_job()$folder
  stopifnot(length(live_folder)==1L)
  deadline <- Sys.time()+8
  while(!file.exists(file.path(live_folder,'partial.rds'))) {
    final <- file.path(live_folder,'result.rds')
    if(file.exists(final)) stop('Expected a partial result. ',readRDS(final)$error)
    if(Sys.time()>=deadline) stop('No checkpoint. Last progress: ',
      paste(capture.output(str(readRDS(file.path(live_folder,'progress.rds')))),collapse=' '))
    Sys.sleep(0.02)
  }
})
stopifnot(dir.exists(live_folder),!file.exists(file.path(live_folder,'stop')))
shiny::testServer(server, {
  session$flushReact()
  stopifnot(identical(search_job()$folder,live_folder),nrow(loaded()$notes)>0L)
  session$setInputs(stop_search=1)
  await_search(session,search_job)
  stopifnot(result()$status=='user_stop',length(result()$results)>0L)
})
shiny::testServer(server, {
  session$flushReact()
  saved <- readRDS(file.path(live_folder,'result.rds'))$result
  stopifnot(is.null(search_job()),identical(result()$results,saved$results),nrow(loaded()$notes)>0L,
    identical(resumable_folder(),live_folder))
  session$setInputs(resume_search=1)
  resumed_folder <- search_job()$folder
  stopifnot(resumed_folder!=live_folder)
  deadline <- Sys.time()+8
  repeat {
    path <- file.path(resumed_folder,'progress.rds')
    if(file.exists(path) && readRDS(path)$tested>saved$tested) break
    final <- file.path(resumed_folder,'result.rds')
    if(file.exists(final)) {
      finished <- readRDS(final)
      stop('Continuation finished before advancing. ',finished$error,finished$result$status)
    }
    if(Sys.time()>=deadline) stop('Continuation did not advance from ',saved$tested,
      '. Last progress: ',paste(capture.output(str(if(file.exists(path)) readRDS(path))),collapse=' '))
    Sys.sleep(0.02)
  }
  session$setInputs(stop_search=1)
  await_search(session,search_job)
  stopifnot(result()$tested>saved$tested,result()$found_total>=saved$found_total,
    file.exists(file.path(live_folder,'checkpoint.rds')))
})
# Recover the real worker checkpoint when the final result is unavailable.
saveRDS(list(error='Interrupted'),file.path(live_folder,'result.rds'))
shiny::testServer(server, {
  session$flushReact()
  session$setInputs(saved_search=basename(live_folder),restore_search=1)
  await_search(session,search_job)
  stopifnot(result()$diagnostics$termination=='interrupted',length(result()$results)>0L)
  session$setInputs(clear_results=1)
  stopifnot(is.null(active_bank()),is.null(resumable_folder()),
    file.exists(file.path(live_folder,'partial.rds')))
})
kaanon_save_settings(list(restore_latest_search=FALSE))
shiny::testServer(server, {
  session$flushReact()
  stopifnot(is.null(active_bank()),is.null(search_job()))
  session$setInputs(saved_search=basename(live_folder),restore_search=1)
  await_search(session,search_job)
  stopifnot(length(result()$results)>0L)
})
unlink(folder,recursive=TRUE)

unlink(test_settings_path)
unlink(c(test_archive,reconnect_archive),recursive=TRUE)
options(kaanon.settings_file=old_settings_path,kaanon.search_archive=old_archive)
