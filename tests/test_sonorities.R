source('R/kaanon.R')
# Toistuva savelkin lasketaan uutena nuottiparina, mutta pitka sointi vain kerran.
make <- function(onset,duration,pitch,voice) {
  data.frame(onset=onset,duration=duration,pitch=pitch,voice=voice)
}
long <- rbind(make(0,4,60,1),make(0,4,64,2))
o <- kaanon_options(forbid_parallels=FALSE,min_sonorities=2)
e <- kaanon_evaluate(long,o)
stopifnot(e$interval_count==1,!e$valid)
a <- rbind(make(0,4,60,1),make(0:3,1,64,2))
o$min_sonorities <- 4L
stopifnot(kaanon_evaluate(a,o)$valid,kaanon_evaluate(a,o)$sonority_count==4)
o$min_sonorities <- 5L
stopifnot(!kaanon_evaluate(a,o)$valid)
# Kolmi- ja neliaanisessa lasketaan joko parit tai kaikkien aanten soinnut.
for(v in 3:4) {
  a <- do.call(rbind,lapply(seq_len(v),function(j) make(0:3,1,c(60,64,67,71)[j],j)))
  o <- kaanon_options(voices=v,forbid_parallels=FALSE,allowed_intervals=0:11,
    min_sonorities=4,sonority_mode='chords')
  e <- kaanon_evaluate(a,o)
  stopifnot(e$valid,e$chord_count==4,e$interval_count==4*choose(v,2))
  o$sonority_mode <- 'intervals';o$min_sonorities <- 4*choose(v,2)
  stopifnot(kaanon_evaluate(a,o)$valid)
  o$min_sonorities <- o$min_sonorities+1
  stopifnot(!kaanon_evaluate(a,o)$valid)
}
# Pelkka nuotin loppuminen ei kasvata jaljelle jaavan intervallin lukumaaraa.
a <- rbind(make(0,4,60,1),make(0,4,64,2),make(0,1,67,3))
o <- kaanon_options(voices=3,forbid_parallels=FALSE,allowed_intervals=0:11)
e <- kaanon_evaluate(a,o)
stopifnot(e$interval_count==3,e$chord_count==1)
# Generointi karsii liian vahaisen yhteissoinnin myos korjaustilassa.
t <- kaanon_themes(kaanon_input(kaanon_notes(0:3,rep(1,4),rep(60,4))))
o <- kaanon_options(delays=1,transpositions=0,min_sonorities=3,seconds=1)
stopifnot(length(kaanon_generate(t,o)$results)==1)
o$min_sonorities <- 4L;o$repair <- TRUE
r <- kaanon_generate(t,o)
stopifnot(length(r$results)==0,r$repair_attempted==0)
stopifnot(inherits(tryCatch(kaanon_options(min_sonorities=1.5),error=identity),'error'))

# Count each participating note on its own side, not the number of pairs.
held <- rbind(make(0,4,60,1),make(0:3,1,64,2))
o <- kaanon_options(forbid_parallels=FALSE,min_pair_notes=2L)
e <- kaanon_evaluate(held,o)
stopifnot(e$sonority_count==4L,!e$valid,any(e$errors$type=='pair_note_overlap'),
  identical(.pair_overlap_note_counts(0,1,1,2),c(0L,0L)))
o$min_pair_notes <- 1L
stopifnot(kaanon_evaluate(held,o)$valid)
for(repair in c(FALSE,TRUE)) {
  o <- kaanon_options(delays=1,transpositions=0,min_pair_notes=3L,repair=repair)
  stopifnot(length(kaanon_generate(t,o)$results)==1L)
  o$min_pair_notes <- 4L
  rejected <- kaanon_generate(t,o)
  stopifnot(!length(rejected$results),rejected$diagnostics$counts['pair_note_overlap']>0L,
    rejected$repair_attempted==0L)
}
four <- rbind(make(0:3,1,60,1),make(0:3,1,64,2),make(0:3,1,67,3),make(0,4,72,4))
o <- kaanon_options(voices=4,allowed_intervals=0:11,forbid_parallels=FALSE,min_pair_notes=2L)
e <- kaanon_evaluate(four,o)
stopifnot(!e$valid,setequal(e$errors$voices[e$errors$type=='pair_note_overlap'],c('1,4','2,4','3,4')))
cat('Yhteissointien lukumaaran testit OK\n')
