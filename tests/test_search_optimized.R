source('R/kaanon.R')
hash <- .solution_key
# Vertailu: kaikki kokonaiset yhdistelmat suoraan, ilman pari- tai aikakarsintaa.
brute <- function(themes,o) {
  found <- character()
  walk <- function(n,root,voice) {
    if(voice>o$voices) {
      if(kaanon_evaluate(n,o)$valid) found <<- union(found,hash(n))
      return()
    }
    for(t in if(o$mode=='canon') root else seq_along(themes))
      for(f in o$forms) for(a in o$factors) for(d in o$delays) for(p in o$transpositions) {
        x <- .variation(themes[[t]],f,a,d,p,voice)
        duplicate <- any(vapply(unique(n$voice),function(v) {
          q <- n[n$voice==v,]
          nrow(q)==nrow(x) && all(abs(q$onset-x$onset)<1e-8) &&
            all(abs(q$duration-x$duration)<1e-8) && all(q$pitch==x$pitch)
        },logical(1)))
        if(!duplicate) walk(rbind(n,x),root,voice+1L)
      }
  }
  for(t in seq_along(themes)) {
    o$meter <- themes[[t]]$measures
    walk(.variation(themes[[t]]),t,2L)
  }
  sort(found)
}
t <- kaanon_themes(kaanon_input(kaanon_notes(0:3,rep(1,4),rep(60,4))))
for(v in 2:4) {
  o <- kaanon_options(voices=v,delays=1:2,transpositions=c(0,7),forbid_parallels=FALSE,
      max_harmony_errors=5,seconds=20,max_results=10000)
  expected <- brute(t,o); actual <- kaanon_generate(t,o)
  stopifnot(actual$status=='exhaustive',identical(sort(vapply(actual$results,function(x) hash(x$notes),character(1))),expected))
  if(v==4) stopifnot(actual$stats$pair_cache_hits>0,actual$stats$variant_cache_hits>0,
    actual$stats$pair_timing_cache_hits>0)
}
# Eri teemat, inversiot, epaiskuja salliva saanto ja kokonaisjoukkoraja.
t2 <- kaanon_themes(kaanon_input(kaanon_notes(0:7,rep(1,8),c(60,62,64,65,60,60,60,60))),bars=1)
for(sets in list(NULL,c(kaanon_pc_key(c(60,64)),kaanon_pc_key(60)))) {
  o <- kaanon_options(voices=3,mode='counterpoint',forms='I',delays=1,
    transpositions=c(0,4),forbid_parallels=FALSE,allow_weak_steps=TRUE,
    max_harmony_errors=2,allowed_sets=sets,seconds=20,max_results=10000)
  expected <- brute(t2,o); actual <- kaanon_generate(t2,o)
  stopifnot(actual$status=='exhaustive',identical(sort(vapply(actual$results,function(x) hash(x$notes),character(1))),expected))
}
# Pair sweep agrees with the general sweep on touching notes and when
# overlapping notes within one voice require the fallback.
for(d in c(0.5,1.25)) {
  pair <- list(onset=c(0,.5,1,.25,.75,1.25),duration=rep(d,6),
    pitch=c(67L,69L,71L,60L,62L,64L),voice=rep(2:3,each=3))
  timing <- .pair_timeline(pair$onset,pair$onset+pair$duration,3L,count_overlap=TRUE)
  for(weak in c(FALSE,TRUE)) for(hard in c(FALSE,TRUE)) for(minimum in c(0L,3L,4L)) {
    o <- kaanon_options(voices=3,allow_weak_steps=weak,forbid_crossing=TRUE,min_pair_notes=minimum)
    for(shift in c(0L,5L,12L)) {
      moved <- pair
      moved$pitch[4:6] <- moved$pitch[4:6]+shift
      general <- .evaluate(moved,o,pair_only=TRUE,hard_only=hard)
      compact <- .evaluate(moved,o,pair_only=TRUE,left_count=3L,hard_only=hard,
        compact_error=TRUE,pair_timing=timing)
      example <- compact$example
      if(!is.null(example)) example$notes <- paste(example$notes,collapse=',')
      stopifnot(identical(general,.evaluate(moved,o,pair_only=TRUE,left_count=3L,hard_only=hard)),
        identical(compact$hard,general$hard),identical(compact$harmony,general$harmony),
        identical(if(is.null(example)) .empty_errors else as.data.frame(example),general$errors))
    }
  }
}
# Repeated parameter values are redundant, while different transpositions
# at the same onset remain separate candidates.
o <- kaanon_options(delays=c(0,0,1),factors=c(1,1),transpositions=c(0,7,7),
  forbid_parallels=FALSE,seconds=3)
r <- kaanon_generate(t,o)
ref <- kaanon_generate(t,modifyList(o,list(delays=0:1,factors=1,transpositions=c(0,7))))
stopifnot(r$stats$expanded==4L,identical(r$results,ref$results))
# Aikakarsinta ja nopean haun erillinen lopetustila.
o <- kaanon_options(voices=3,delays=c(1,2,20),transpositions=c(0,12),
  forbid_parallels=FALSE,stop_after_results=TRUE,max_results=1,seconds=3)
r <- kaanon_generate(t,o)
stopifnot(r$status=='result_limit',r$found_total==1)
o$stop_after_results <- FALSE
r <- kaanon_generate(t,o)
stopifnot(r$stats$temporal_rejects>0,r$stats$timing_cache_hits>0,
          r$stats$timing_exact_checks<r$stats$expanded)
# Kaikki lahtoteemat saavat oman hakuvuoron ennen ensimmaisen loppuun tutkimista.
base <- t[[1]]
many <- lapply(1:5,function(i) {x<-base;x$name<-paste0('T',i);x$notes$source<-paste0(x$name,':',1:4);x})
o <- kaanon_options(voices=4,forms=c('I','R','RI'),factors=c(0.5,1,2),
 delays=1:8,transpositions=-12:12,seconds=1,max_candidates=100000)
r <- kaanon_generate(many,o)
stopifnot(length(r$stats$roots_visited)==5)
cat('Optimoitu haku vastaa suoraa hakua; vuorottelu ja pysaytys OK\n')
