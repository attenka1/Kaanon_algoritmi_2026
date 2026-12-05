source('R/kaanoni.R')

input <- kaanoni_input(kaanoni_notes(0:15,rep(1,16),rep(c(60,64,67,72),each=4)))
themes <- kaanoni_themes(input,bars=1)
options <- kaanoni_options(voices=4,mode='counterpoint',distinct_themes=TRUE,
  delays=1:3,transpositions=0,allowed_intervals=0:11,forbid_parallels=FALSE,
  seconds=15,max_results=2,stop_after_results=TRUE)
events <- character()
result <- kaanoni_counterpoint_chain(themes,options,segments=5,per_transition=8,
  beam_width=12,progress=function(p) events <<- c(events,p$stage))
stopifnot(result$status=='counterpoint_chain_complete',length(result$results)==2L,
  result$chain$longest==5L,result$chain$transitions==12L,
  all(result$chain$coverage$retained<=8L),
  all(c('counterpoint_bank','counterpoint_join','done') %in% events))
for(solution in result$results) {
  n <- solution$notes
  s <- solution$settings
  stopifnot(nrow(n)==16L+4L*12L,setequal(n$voice,1:4),
    kaanoni_evaluate(n,options)$valid)
  for(v in 1:4) {
    voice <- n[n$voice==v,]
    stopifnot(all(head(voice$onset+voice$duration,-1)<=tail(voice$onset,-1)+1e-8))
  }
  for(j in 2:5) {
    before <- s[s$segment==j-1L,]
    exit <- before[which.max(before$delay),]
    entry <- s[s$segment==j,][1L,]
    shared <- n[n$segment==j-1L & n$voice==exit$voice,]
    stopifnot(entry$theme==exit$theme,entry$voice==exit$voice,nrow(shared)==4L,
      min(shared$onset)==entry$segment_start,
      !any(n$segment==j & n$voice==entry$voice))
  }
}

direct <- kaanoni_search_counterpoint_chain(themes,options,segments=4,direction='increasing')
stopifnot(direct$status=='counterpoint_chain_complete',direct$chain$longest==4L,
  length(direct$chain$opening_targets)>0L,direct$tested<=options$max_candidates,
  direct$chain$linked>0L,
  all(vapply(direct$results,function(r) {
    length(r$segment_note_counts)==4L && all(r$segment_note_counts==16L) &&
      nrow(r$notes)==52L && kaanoni_evaluate(r$notes,options)$valid
  },logical(1))),
  any(grepl('Haetut jatkoaloitukset',kaanoni_debug(direct),fixed=TRUE)))

# A pitch shift is legal when the shared motif agrees, while a changed
# duration, an impossible range, and occupied destination voices bar a join.
make_piece <- function(indices,themes_for_piece=themes,forms=rep('O',4),factors=rep(1,4)) {
  n <- do.call(rbind,lapply(1:4,function(i)
    .variation(themes_for_piece[[indices[i]]],form=forms[i],factor=factors[i],delay=i-1L,voice=i)))
  result <- list(notes=n,settings=data.frame(voice=1:4,theme=paste0('T',indices),
    form=forms,factor=factors,delay=0:3,transposition=0),evaluation=kaanoni_evaluate(n,options),
    consonance=1,changed_sources=0L,changed_occurrences=0L,movement=0L,boundary_movement=0)
  .counterpoint_piece(result)
}
first <- make_piece(1:4)
first$result$notes$segment <- 1L
first$result$settings$segment <- 1L
first$result$settings$segment_start <- 0
path <- list(result=first$result,exit=first$exit,last=first$last,end=first$end,
  segments=1L,meter=themes[[1L]]$measures,ends=first$ends,last_pitch=first$last_pitch)
shifted <- make_piece(c(4,1:3))$result
shifted$notes$pitch <- shifted$notes$pitch-1L
shifted$notes$base <- shifted$notes$base-1L
shifted$settings$transposition <- -1L
next_piece <- .counterpoint_piece(shifted)
deadline <- proc.time()[3]+10
joined <- .join_counterpoint(path,next_piece,options,deadline)
stopifnot(!is.null(joined),all(tail(joined[[1L]]$result$settings$transposition,4L)==0))
bad_duration <- next_piece
bad_duration$entry$duration[1L] <- .5
stopifnot(is.null(.join_counterpoint(path,bad_duration,options,deadline)))
bad_range <- options
bad_range$ranges <- rep(list(c(61,96)),4L)
stopifnot(is.null(.join_counterpoint(path,next_piece,bad_range,deadline)))
occupied <- path
rows <- occupied$result$notes$voice!=4L & occupied$result$notes$onset==3L
occupied$result$notes$duration[rows] <- 6
occupied$ends[1:3] <- 9
stopifnot(is.null(.join_counterpoint(occupied,next_piece,options,deadline)))

opening_options <- kaanoni_options(voices=2,mode='counterpoint',forms='RI',factors=c(1,2),
  delays=1,transpositions=0,forbid_parallels=FALSE,allowed_intervals=0:11,max_results=100,
  seconds=5)
progress_end <- NULL
varied <- kaanoni_generate(themes,opening_options,opening_variants=TRUE,
  progress=function(p) if(p$stage=='done') progress_end <<- p)
stopifnot(any(vapply(varied$results,function(r) r$settings$variant[1L]=='T3 / RI / 2x',logical(1))))
stopifnot(varied$status=='exhaustive',
  identical(head(varied$stats$roots_visited,4L),1:4),
  identical(head(varied$stats$opening_phases,2L),c('originals','continuations')),
  varied$stats$continuation_found>0L,varied$stats$continuation_found<varied$found_total,
  identical(progress_end$continuation_found,varied$stats$continuation_found),
  any(grepl(' / RI / 2x$',varied$stats$continuation_openings)))
targeted <- kaanoni_generate(themes,opening_options,opening_variants=TRUE,
  opening_targets='T3 / RI / 2x')
stopifnot(targeted$status=='exhaustive',length(targeted$results)>0L,
  targeted$stats$continuation_found==targeted$found_total,
  identical(targeted$stats$roots_visited,1L),
  identical(unique(vapply(targeted$results,`[[`,character(1),'opening')),'T3 / RI / 2x'))
normal <- kaanoni_generate(themes,opening_options)
stopifnot(all(vapply(normal$results,function(r) r$settings$form[1L]=='O' &&
  r$settings$factor[1L]==1,logical(1))))

bridge_bank <- result
bridge_bank$results <- list(
  make_piece(1:4,forms=c('O','O','O','RI'),factors=c(1,1,1,2))$result,
  make_piece(c(4,1:3),forms=c('RI','O','O','O'),factors=c(2,1,1,2))$result,
  make_piece(c(4,1:3))$result)
bridge <- kaanoni_counterpoint_chain(themes,options,segments=2,bank=bridge_bank)
stopifnot(bridge$status=='counterpoint_chain_complete',bridge$chain$theme_matches==1L,
  any(bridge$chain$coverage$from=='T4 / RI / 2x'),
  any(bridge$chain$coverage$to=='T4 / RI / 2x'))
partial <- kaanoni_counterpoint_chain(themes,options,segments=4,bank=bridge_bank)
stopifnot(partial$status=='counterpoint_chain_partial',partial$chain$structural_max==2L,
  all(vapply(partial$results,`[[`,character(1),'ending')=='T3 / O / 2x'))

no_bank <- kaanoni_counterpoint_chain(themes,modifyList(options,list(delays=0)),segments=2)
stopifnot(no_bank$status=='counterpoint_chain_no_join',no_bank$chain$bank_size==0L,
  !length(no_bank$results),length(kaanoni_debug(no_bank))>0L)

simultaneous <- kaanoni_themes(kaanoni_input(kaanoni_notes(0:15,rep(1,16),
  rep(c(60,64,67,71),each=4))),bars=1)
singles <- kaanoni_counterpoint_chain(simultaneous,modifyList(options,list(delays=0)),segments=2)
stopifnot(singles$status=='counterpoint_chain_no_join',isTRUE(singles$chain$showing_singles),
  length(singles$results)>0L,
  all(vapply(singles$results,function(r) setequal(r$notes$voice,1:4),logical(1))))

for(direction in c('increasing','decreasing')) {
  dense <- if(direction=='increasing') c(5,8:10) else c(1:3,5)
  variations <- lapply(1:10,function(i) {
    step <- if(i %in% dense) .5 else 1
    me <- kaanoni_themes(kaanoni_input(kaanoni_notes(seq(0,4-step,by=step),step,60)))[[1L]]
    me$name <- paste0('T',i)
    me
  })
  plain_bank <- result
  plain_bank$status <- 'search_limit'
  plain_bank$diagnostics$termination <- 'candidate_limit'
  plain_bank$results <- lapply(list(1:4,4:7,7:10),function(ids) make_piece(ids,variations)$result)
  chain <- kaanoni_counterpoint_chain(variations,options,segments=3,bank=plain_bank,direction=direction)
  sizes <- chain$results[[1L]]$segment_note_counts
  stopifnot(chain$status=='counterpoint_chain_complete',length(sizes)==3L,
    all(if(direction=='increasing') diff(sizes)>0 else diff(sizes)<0))
  opposite <- if(direction=='increasing') 'decreasing' else 'increasing'
  rejected <- kaanoni_counterpoint_chain(variations,options,segments=3,bank=plain_bank,direction=opposite)
  stopifnot(rejected$status=='counterpoint_chain_no_join',rejected$chain$showing_singles,
    rejected$diagnostics$bank_termination=='candidate_limit',rejected$chain$theme_matches==2L,
    rejected$chain$direction_matches==0L,rejected$chain$joins==0L)
}

folder <- tempfile()
dir.create(folder)
for(ext in c('mid','musicxml')) {
  file <- file.path(folder,paste0('chain.',ext))
  kaanoni_write(result,file,best_n=1)
  readback <- kaanoni_read(file)$notes
  stopifnot(length(unique(readback$voice))==4L,
    nrow(readback)==nrow(result$results[[1L]]$notes),max(readback$onset)==18)
}
unlink(folder,recursive=TRUE)
cat('Nelikoiden teemasiirtymät, ketjun liitokset ja vienti OK\n')
