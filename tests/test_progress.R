source('R/kaanon.R')
t <- kaanon_themes(kaanon_input(kaanon_notes(0:3,rep(1,4),rep(60,4))))
events <- list()
r <- kaanon_generate(t,kaanon_options(delays=1:2,transpositions=c(0,12),seconds=2),
  progress=function(p) { events[[length(events)+1L]] <<- p })
stopifnot(events[[1]]$stage=='start',tail(events,1)[[1]]$stage=='done')
last <- tail(events,1)[[1]]
stopifnot(last$tested==r$tested,last$found==r$found_total,
 all(diff(vapply(events,function(p)p$elapsed,numeric(1)))>=0),
 all(vapply(events,function(p)p$budget_fraction>=0 && p$budget_fraction<=1,logical(1))))
stopifnot(any(vapply(events,function(p)p$stage=='scan' && p$theme==1,logical(1))))
stopifnot(kaanon_options()$seconds==240)

events <- list()
r <- kaanon_generate(t,kaanon_options(voices=4,mode='counterpoint',delays=1:2,
  transpositions=c(0,7),forbid_parallels=FALSE,max_harmony_errors=100,seconds=3),
  progress=function(p) { events[[length(events)+1L]] <<- p })
last <- tail(events,1)[[1]]
tested <- vapply(events,function(p)p$pair_tested,numeric(1))
accepted <- vapply(events,function(p)p$pair_accepted,numeric(1))
stopifnot(r$status=='exhaustive',last$track_pairs,last$pair_tested==4L,
          last$pair_tested==r$stats$pair_tested,last$pair_accepted==r$stats$pair_accepted,
          last$pair_accepted==last$pair_tested-sum(r$diagnostics$by_voice['2',]),
          all(diff(tested)>=0),all(diff(accepted)>=0),all(accepted<=tested))

events <- list()
survey <- kaanon_generate(t,modifyList(r$options,list(survey_pairs_first=TRUE)),
  progress=function(p) {events[[length(events)+1L]] <<- p})
keys <- function(x) sort(vapply(x$results,function(s) .solution_key(s$notes),character(1)))
cartography <- Filter(function(p) p$surveying_pairs,events)
continuation <- Filter(function(p) !p$surveying_pairs,events)[[1L]]
stopifnot(survey$status=='exhaustive',survey$stats$pair_survey_complete,
          survey$stats$pair_tested==4L,identical(keys(r),keys(survey)),
          all(vapply(cartography,function(p) p$tested==0L,logical(1))),
          continuation$pair_tested==continuation$pair_total,continuation$continuation_elapsed==0)
none <- kaanon_generate(t,kaanon_options(voices=4,mode='counterpoint',delays=0,
  transpositions=0,seconds=1,survey_pairs_first=TRUE))
stopifnot(none$status=='exhaustive',none$stats$pair_survey_complete,
          none$stats$pair_tested==1L,none$stats$pair_accepted==0L)

themes <- c(t,t)
themes[[2L]]$name <- 'T2'
unlimited <- kaanon_options(delays=1:2,transpositions=c(0,7),
  forbid_parallels=FALSE,max_harmony_errors=100,seconds=Inf)
complete <- kaanon_generate(themes,unlimited)
closed <- FALSE
partial <- kaanon_generate(themes,unlimited,
  progress=function(p) if(p$stage=='scan' && p$found>0L) closed <<- TRUE,
  cancel=function() closed)
stopifnot(complete$status=='exhaustive',partial$status=='user_stop',
  partial$diagnostics$termination=='user_stop',length(partial$results)>0L,
  partial$tested<complete$tested,all(keys(partial) %in% keys(complete)))
cat('Haun edistymismittarin testit OK\n')
