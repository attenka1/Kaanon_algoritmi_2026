source('R/kaanon.R')
t <- kaanon_themes(kaanon_input(kaanon_notes(0:3,rep(1,4),c(60,62,64,65))))
run <- function(...) kaanon_generate(t,kaanon_options(seconds=2,...))
a <- run(delays=0,transpositions=0)
stopifnot(a$diagnostics$counts['doubling']>0)
a <- run(delays=0,transpositions=7)
stopifnot(a$diagnostics$counts['parallel']>0,
  a$diagnostics$by_voice['2','parallel']==a$diagnostics$counts['parallel'],
  identical(colSums(a$diagnostics$by_voice),a$diagnostics$counts),
  any(nzchar(a$diagnostics$examples$voices)),
  any(grepl('Rinnakkaiset',kaanon_debug(a),fixed=TRUE)))
a <- run(delays=0,transpositions=1,forbid_parallels=FALSE)
stopifnot(a$diagnostics$counts['harmony_limit']>0)
a <- run(delays=20,transpositions=0)
stopifnot(a$diagnostics$counts['overlap']>0)
a <- run(delays=1,transpositions=24,ranges=list(c(36,70),c(36,70)))
stopifnot(a$diagnostics$counts['range']>0)
a <- run(delays=1,transpositions=0,min_sonorities=100,forbid_parallels=FALSE,max_harmony_errors=100)
stopifnot(a$diagnostics$counts['sonority']>0)
# Mittarit eivat vaita karsintalukuja kokonaisiksi ehdokkaiksi.
stopifnot(any(grepl('karsittuja haaroja',kaanon_debug(a),fixed=TRUE)))
x <- kaanon_input(kaanon_notes(c(0:2,20:22),rep(1,6),rep(c(60,62,64),2)),end=40)
a <- kaanon_phrase_chain(x,5,kaanon_options(delays=0,transpositions=1,forbid_parallels=FALSE,seconds=2))
stopifnot(length(a$results)==0,nrow(a$diagnostics$phrase_attempts)>=1,
  a$diagnostics$phrase_attempts$found[1]==0,length(kaanon_debug(a))>0)
# Esimerkit pysyvat rajattuina.
stopifnot(nrow(a$diagnostics$children[[1]]$examples)<=20)
cat('Hylkayssyyt ja tyhjan saekaanonhaun diagnostiikka OK\n')
# Pelkka sointujoukkovirhe erotetaan intervallivirheista.
flat <- kaanon_input(kaanon_notes(0:7,rep(1,8),rep(60,8)))
o <- kaanon_options(delays=1,transpositions=4,allowed_sets=kaanon_pc_key(60))
a <- kaanon_generate(kaanon_themes(flat),o)
stopifnot(a$diagnostics$counts['set']==1L,a$diagnostics$counts['harmony_limit']==0L,
          a$diagnostics$examples$reason[1]=='set')

# The fourth voice is judged by onset classes, while each of the three
# partners must pass the fixed anchor's own pair budget.
catalog <- rep(NA_character_,4096L)
catalog[c(2L,1L+sum(bitwShiftL(1L,c(4L,7L,9L))),
          1L+sum(bitwShiftL(1L,c(0L,4L,7L,9L))))] <- c('1-1','triad','tetrad')
solo <- kaanon_themes(kaanon_input(kaanon_notes(0,2,60)))
o <- kaanon_options(voices=4,mode='counterpoint',delays=0,transpositions=c(0,4,7,9),
  forbid_parallels=FALSE,max_harmony_errors=0,seconds=3)
stopifnot(length(kaanon_generate(solo,o)$results)==0)
o$onset_classes <- 'tetrad'
o$onset_catalog <- catalog
a <- kaanon_generate(solo,o)
stopifnot(a$status=='exhaustive',length(a$results)==1L,a$results[[1L]]$evaluation$harmony==0)
o$onset_classes <- '1-1'
a <- kaanon_generate(solo,o)
stopifnot(length(a$results)==0L,a$diagnostics$counts['set']>0L)
o$max_onset_errors <- 1L
a <- kaanon_generate(solo,o)
stopifnot(length(a$results)==1L,a$results[[1L]]$evaluation$harmony==1L,
          a$results[[1L]]$evaluation$errors$type=='onset_set')
held_root <- kaanon_notes(c(0,1,1,1),c(2,1,1,1),c(60,64,67,69),1:4)
o$onset_classes <- c('1-1','triad')
o$max_onset_errors <- 0L
stopifnot(kaanon_evaluate(held_root,o)$valid)
o$onset_classes <- c('1-1','tetrad')
e <- kaanon_evaluate(held_root,o)
stopifnot(!e$valid,e$harmony==1L,e$errors$start==1,
          grepl('triad',e$errors$detail,fixed=TRUE))

# MIDI onset tolerance includes its last tick and does not chain groups
# through adjacent attacks into a wider window.
staggered <- kaanon_notes((0:3)/480,rep(2,4),c(60,64,67,69),1:4)
tolerant <- modifyList(o,list(onset_classes='tetrad',onset_tolerance=2/480))
stopifnot(!kaanon_evaluate(staggered,tolerant)$valid)
tolerant$onset_tolerance <- 3/480
stopifnot(kaanon_evaluate(staggered,tolerant)$valid,
  identical(.group_onsets((0:3)*2/480,3/480),c(0,0,4,4)/480))
tolerant$onset_classes <- '1-1'
tolerant$onset_strong_only <- TRUE
tolerant$metric_mode <- 'manual'
staggered$onset <- staggered$onset+2+1/480
stopifnot(kaanon_evaluate(staggered,tolerant)$harmony==1L)

# Only the first and third quarter-note beats are checked in 4/4.
metrical <- kaanon_notes(0:3,rep(4,4),c(60,64,67,69),1:4)
o$onset_classes <- 'tetrad'
o$meter <- data.frame(start=0,length=4,numerator=4,denominator=4)
stopifnot(identical(kaanon_evaluate(metrical,o)$errors$start,as.numeric(0:3)))
o$onset_strong_only <- TRUE
stopifnot(identical(kaanon_evaluate(metrical,o)$errors$start,c(0,2)))
o$metric_mode <- 'manual'
o$strong_beat_period <- 3
stopifnot(identical(kaanon_evaluate(metrical,o)$errors$start,c(0,3)))

# Held C and overlapping B/C-sharp form 3-1 even on a weak beat and
# under a permissive onset budget. G does not hide the chromatic subset.
o$metric_mode <- 'auto'
o$max_onset_errors <- 20L
o$min_overlap <- 0
cluster <- kaanon_notes(c(0,.5,1,0),c(4,1,.75,4),c(60,59,61,67),1:4)
e <- kaanon_evaluate(cluster,o)
hit <- e$errors[e$errors$type=='cluster_3_1',]
stopifnot(!e$valid,e$hard==1L,nrow(hit)==1L,hit$start==1,hit$end==1.5,
          grepl('11,0,1',hit$detail,fixed=TRUE))
cluster$duration[cluster$voice==2L] <- .5
stopifnot(kaanon_evaluate(cluster,o)$valid)
legacy <- kaanon_options(voices=4,mode='counterpoint',delays=0,
  transpositions=c(-1,1,7),max_harmony_errors=100,forbid_parallels=FALSE,seconds=3)
a <- kaanon_generate(solo,legacy)
stopifnot(a$tested>0L,length(a$results)==0L,a$diagnostics$counts['cluster_3_1']==a$tested)

# The earlier endpoint has already stopped. The intervening pitch class
# in another octave still blocks the whole-tone step in either direction.
for(melody in list(c(59,61),c(61,59))) {
  passing <- kaanon_notes(c(0,1,0,0,0),c(1,1,2,2,2),
    c(melody,72,67,76),c(1,1,2,3,4))
  e <- kaanon_evaluate(passing,o)
  stopifnot(!e$valid,e$hard==1L,sum(e$errors$start==1 & e$errors$type=='chromatic_step')==1L,
            !any(e$errors$type=='cluster_3_1'))
  passing$duration[passing$voice==2L] <- 1
  stopifnot(kaanon_evaluate(passing,o)$valid)
}

# The same shape conflicts only when its rhythm and start coincide.
motion_theme <- kaanon_themes(kaanon_input(kaanon_notes(0:2,rep(1,3),c(60,64,67))))
o <- kaanon_options(forms='I',factors=c(1,.5),delays=c(0,.5),transpositions=7,
  forbid_parallels=FALSE,max_harmony_errors=100,seconds=3,forbid_same_motion=TRUE)
a <- kaanon_generate(motion_theme,o)
second <- do.call(rbind,lapply(a$results,function(r)r$settings[2L,]))
stopifnot(a$diagnostics$counts['same_motion']==1L,
          any(second$form=='O' & second$factor==1 & second$delay==.5),
          any(second$form=='O' & second$factor==.5 & second$delay==0),
          any(second$form=='I' & second$factor==1 & second$delay==0))
o$repair <- TRUE
parallel_theme <- kaanon_notes(rep(0:2,2),rep(1,6),
  c(60,64,67,67,71,74),rep(1:2,each=3))
stopifnot(any(kaanon_evaluate(parallel_theme,o)$errors$type=='same_motion'))
parallel_theme$onset[parallel_theme$voice==2L] <- (0:2)+.5
stopifnot(!any(kaanon_evaluate(parallel_theme,o)$errors$type=='same_motion'))

four_themes <- kaanon_themes(kaanon_input(kaanon_notes(c(0,4,8,12),rep(1,4),c(60,64,67,69))),bars=1)
o <- kaanon_options(voices=4,mode='counterpoint',delays=0,transpositions=c(0,4),
  forbid_parallels=FALSE,max_harmony_errors=100,seconds=3,distinct_themes=TRUE)
a <- kaanon_generate(four_themes,o)
stopifnot(a$status=='exhaustive',length(a$results)>0L,a$diagnostics$counts['same_theme']>0L,
  all(vapply(a$results,function(r) length(unique(r$settings$theme))==4L,logical(1))))
