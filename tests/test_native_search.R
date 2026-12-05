source('R/kaanon.R')
input <- kaanon_input(kaanon_notes(0:15,rep(1,16),rep(c(55,60,64,69),each=4)))
themes <- kaanon_themes(input,1)
o <- kaanon_options(voices=4,mode='counterpoint',forms=c('R','RI'),factors=c(1,2/3),
  delays=c(1,2,10),transpositions=c(0,7,12),distinct_themes=TRUE,allowed_intervals=0:11,
  max_candidates=600,max_results=20,seconds=Inf)
scan <- function(generate,options) generate(themes,options,opening_variants=TRUE,
  opening_targets='T1 / O / 1x')
plain <- scan(kaanon_generate,o)
timing_o <- modifyList(o,list(timing_class_pruning=TRUE))
timing <- scan(kaanon_generate,timing_o)
stopifnot(plain$tested==timing$tested,plain$found_total==timing$found_total,
  identical(plain$results,timing$results),timing$stats$timing_class_skipped>0L)

if(Sys.getenv('KAANON_TEST_NATIVE')=='1') {
  engine <- asNamespace('kaanon')
  stopifnot(isNamespace(environment(engine$kaanon_generate)),'kaanon' %in% names(getLoadedDLLs()))
  native <- scan(engine$kaanon_generate,timing_o)
  stopifnot(identical(timing$results,native$results),identical(timing$diagnostics,native$diagnostics))
  set.seed(42)
  for(i in 1:32) {
    onset <- rep(c(0,.5,1.5,2),4)+rep(runif(4,0,.4),each=4)
    notes <- data.frame(onset=onset,duration=rep(c(.5,1e-10,.5,1),4),
      pitch=sample(48:72,16,replace=TRUE),voice=rep(1:4,each=4))
    pair <- notes[1:8,]
    for(weak in c(FALSE,TRUE)) {
      rules <- modifyList(o,list(allow_weak_steps=weak,forbid_crossing=TRUE,
        allowed_intervals=c(0,3,4,7,8,9),min_pair_notes=2L))
      sweep <- .repair_sweep(notes$onset,notes$onset+notes$duration)
      expected <- .evaluate(notes,rules)
      stopifnot(identical(expected,engine$.evaluate(notes,rules)),
        identical(expected,.evaluate(notes,rules,repair_timing=sweep)),
        identical(.evaluate(pair,rules,pair_only=TRUE,left_count=4L),
          engine$.evaluate(pair,rules,pair_only=TRUE,left_count=4L)))
    }
  }
  stopifnot(nrow(engine$kaanon_read('examples/demo.musicxml')$notes)>0)
}
if(.Platform$OS.type!='windows') {
  bank_o <- modifyList(o,list(forms='O',factors=1,delays=1:3,transpositions=0,
    forbid_parallels=FALSE,max_candidates=10000,max_results=200))
  bank <- kaanon_generate(themes,bank_o)
  chain <- function(workers) kaanon_counterpoint_chain(themes,bank_o,bank=bank,
    segments=3,beam_width=6,workers=workers)
  one <- chain(1L); two <- chain(2L)
  stopifnot(one$chain$joins>0L,identical(one$chain,two$chain),identical(one$results,two$results))
}
cat('Ajoitusluokat, liitosten rinnakkaisuus ja valinnainen natiivihaku OK\n')
