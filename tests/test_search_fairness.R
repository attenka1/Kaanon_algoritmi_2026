source('R/kaanoni.R')
# Lyhyt asteikko. Korjaustilan ei saa estaa myohempien ehjien ehdokkaiden loytymista.
t <- kaanoni_themes(kaanoni_input(kaanoni_notes(0:7/2,rep(0.5,8),c(60,62,64,65,67,69,71,72))))
o <- kaanoni_options(delays=1:3,transpositions=c(-12,-7,0,7,12),
   seconds=3,max_results=100)
plain <- kaanoni_generate(t,o)
stopifnot(length(plain$results)>1)
o$repair <- TRUE
fixed <- kaanoni_generate(t,o)
hash <- function(x) paste(x$notes$voice,x$notes$onset,x$notes$pitch,collapse=';')
stopifnot(all(vapply(plain$results,hash,character(1)) %in%
              vapply(fixed$results,hash,character(1))))
stopifnot(fixed$unchanged_found==length(plain$results))
# Keskeytetty korjaushaku jatkuu seuraavasta tilasta, ei alusta.
x <- t[[1]]
a <- rbind(.variation(x),.variation(x,form='I',transposition=1,voice=2))
o$forbid_parallels <- FALSE
first <- .repair(a,o,proc.time()[3]+2,batch_nodes=1)
if(!first$evaluation$valid && first$status=='repair_limit') {
 next_part <- .repair(a,o,proc.time()[3]+2,resume=first$resume,batch_nodes=1)
 stopifnot(next_part$nodes==first$nodes+1)
}
cat('Asteikon hakujarjestyksen regressiotestit OK\n')

# Rotating pairs must visit the same search space, including after a checkpoint.
four <- kaanoni_options(voices=4,mode='counterpoint',delays=0:2,transpositions=c(0,4,7,9),
  forbid_parallels=FALSE,max_harmony_errors=100,seconds=15,max_results=10000,anchor_pairs=FALSE)
full <- kaanoni_generate(t,four)
legacy <- kaanoni_generate(t,modifyList(four,list(rotate_pairs=FALSE)))
keys <- function(x) sort(vapply(x$results,function(r) .solution_key(r$notes),character(1)))
stopifnot(full$status=='exhaustive',legacy$status=='exhaustive',full$stats$pair_resumed>0L,
  identical(keys(full),keys(legacy)),identical(full$diagnostics$by_voice,legacy$diagnostics$by_voice))
partial <- .generate(t,modifyList(four,list(max_candidates=21L)),progress=NULL,keep_checkpoint=TRUE)
checkpoint <- attr(partial,'checkpoint')
stopifnot(partial$diagnostics$termination=='candidate_limit',!is.null(checkpoint))
resumed <- .generate(t,four,progress=NULL,checkpoint=checkpoint)
stopifnot(resumed$status=='exhaustive',identical(keys(resumed),keys(full)))
cat('Parien vuorottelu ja jatkaminen vastaavat syvyyshakua\n')

# The anchor index may reject earlier, but must preserve every valid result.
# Different ranges and crossing rules exercise the ordered voice-role keys.
for(ranges in list(four$ranges,list(c(57,78),c(51,74),c(48,72),c(49,71)))) {
  reference <- modifyList(four,list(ranges=ranges,forbid_crossing=TRUE,
    max_harmony_errors=3,allow_weak_steps=TRUE))
  regular <- kaanoni_generate(t,reference)
  anchored <- kaanoni_generate(t,modifyList(reference,list(anchor_pairs=TRUE)))
  stopifnot(regular$status=='exhaustive',anchored$status=='exhaustive',
    anchored$stats$anchor_indexed>0L,anchored$stats$anchor_cache_hits>0L,
    identical(keys(regular),keys(anchored)))
}
anchor_options <- modifyList(four,list(anchor_pairs=TRUE))
partial <- .generate(t,modifyList(anchor_options,list(max_candidates=21L)),progress=NULL,keep_checkpoint=TRUE)
resumed <- .generate(t,anchor_options,progress=NULL,checkpoint=attr(partial,'checkpoint'))
stopifnot(partial$diagnostics$termination=='candidate_limit',resumed$status=='exhaustive',
  resumed$stats$anchor_cache_hits>0L,identical(keys(resumed),keys(full)))
cat('Ankkurihaun tulokset ja jatkaminen vastaavat tavallista hakua\n')
