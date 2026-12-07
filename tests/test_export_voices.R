source('R/kaanon.R')
a <- data.frame(onset=0:3,duration=1,pitch=c(60,62,64,65),voice=1)
b <- transform(a,pitch=pitch-12,voice=2)
c <- transform(b,pitch=pitch+12,voice=3)
d <- transform(a,onset=onset+1,voice=4)
n <- rbind(a,b,c,d)
# Aanet 1 ja 3 ovat tarkkoja unisonokopioita. Viiveella tuleva aani sailyy.
r <- kaanon_export_voices(n)
stopifnot(length(unique(r$notes$voice))==3,r$mapping$representative[3]==1)
# Myos oktaavikahdennus voidaan kirjoittaa vain kerran.
r <- kaanon_export_voices(n,octaves=TRUE)
stopifnot(length(unique(r$notes$voice))==2,identical(unique(r$notes$voice),1:2))
# Osittainen yhtalaisyys tai yksikin muuttunut savel ei oikeuta yhdistamista.
bad <- n;bad$pitch[bad$voice==3][4] <- 66
stopifnot(length(unique(kaanon_export_voices(bad,TRUE)$notes$voice))==3)
# Molemmat tiedostomuodot sailyttavat itsenaiset aanet ja yhdistamiskartan.
t <- kaanon_themes(kaanon_input(kaanon_notes(0:3,rep(1,4),rep(60,4))))
result <- kaanon_generate(t,kaanon_options(delays=0,transpositions=4,forbid_parallels=FALSE,seconds=2))
stopifnot(length(result$results)==1)
# Vanha hakutulos, jossa on oktaavikahdennus: vienti osaa edelleen yhdistaa sen.
q <- result$results[[1]]$notes
q$pitch[q$voice==2] <- q$pitch[q$voice==2]+8
result$results[[1]]$notes <- q
# The limit counts unique exported scores even if early entries collapse.
alternatives <- result
different <- alternatives$results[[1L]]
different$notes$pitch[1L] <- different$notes$pitch[1L]+1L
alternatives$results <- list(first=result$results[[1L]],duplicate=result$results[[1L]],different=different)
for(merge in c(FALSE,TRUE)) for(octaves in c(FALSE,TRUE)) {
  full <- kaanon_prepare_export(alternatives,merge,octaves)
  limited <- kaanon_prepare_export(alternatives,merge,octaves,best_n=2L)
  stopifnot(identical(limited,full),identical(names(limited$results),c('first','different')))
}
folder <- tempfile();dir.create(folder)
for(ext in c('mid','musicxml')) {
 path <- file.path(folder,paste0('merged.',ext))
 kaanon_write(result,path,merge_octaves=TRUE)
 raw_path <- file.path(folder,paste0('prepared.',ext))
 .write_prepared_export(kaanon_prepare_export(result,merge_octaves=TRUE),raw_path,
   gap_bars=1,time=c(4,4),tempo=60,write_reports=FALSE)
 read_bytes <- function(file) readBin(file,'raw',n=file.info(file)$size)
 stopifnot(identical(read_bytes(raw_path),read_bytes(path)),
   !any(file.exists(paste0(raw_path,c('.txt','.rds')))))
 loaded <- kaanon_read(path)
 saved <- readRDS(paste0(path,'.rds'))
 stopifnot(length(unique(loaded$notes$voice))==1,nrow(loaded$notes)==4,
   saved$results[[1]]$written_voices==1,nrow(saved$results[[1]]$notes)==8)
}
unlink(folder,recursive=TRUE)
cat('Unisonojen ja oktaavikahdennusten vientitestit OK\n')
