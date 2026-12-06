# Kayttajan asetukset sailyvat paikallisessa JSON-tiedostossa, eivat selainistunnossa.
kaanon_setting_defaults <- function() list(
  restore_latest_search=TRUE,source_voices='',single=TRUE,bars=4,random_theme_order=FALSE,random_pair_order=FALSE,
  phrase_chain=FALSE,phrase_bars=5,phrase_errors=5,phrase_same_interval=TRUE,mode='canon',voices='2',forms=character(),
  factors='1',delay_min=1,delay_max=8,delay_step=1,
  transpositions='-12,-7,-5,0,5,7,12',low=36,high=96,overlap=1,
  min_sonorities=0,min_pair_notes=0,sonority_mode='intervals',allow_weak_steps=FALSE,strong_beat_period=2,metric_mode='auto',parallels=TRUE,crossing=FALSE,leap=12,errors=0,repair=FALSE,
  onset_harmony=TRUE,onset_classes='c(1,4:6,19,24:26,64:67)',onset_errors=0,onset_strong_only=FALSE,
  onset_tolerance_ticks='0',
  repair_mode='strict',shift=2,changes=4,nodes=500,seconds=240,search_no_limit=FALSE,
  candidates=10000,results=30,ranking='balanced',export_best=10,merge_duplicates=TRUE,merge_octaves=TRUE,stop_after_results=FALSE,
  survey_pairs_first=FALSE,timing_class_pruning=FALSE,forbid_same_motion=FALSE,distinct_themes=FALSE,
  counterpoint_chain=FALSE,chain_direct=FALSE,chain_segments=4,chain_per_transition=24,
  chain_bank_size=500,chain_workers=1,join_in_rests=FALSE,variable_chain_voices=FALSE,chain_direction='any',
  out_num=4,out_den='4',tempo=60,playback_tempo=60,gap=1)

kaanon_rhythm_factors <- function() c('1/3'=1/3,'0.5'=1/2,'2/3'=2/3,'1'=1,'3/2'=3/2,'2'=2)

.kaanon_legacy_name <- function(name) sub('kaanon',paste0('kaanon','i'),name,fixed=TRUE)

.kaanon_option <- function(name,default=NULL) getOption(name,getOption(.kaanon_legacy_name(name),default))

.kaanon_existing_settings <- function(path) {
  if(file.exists(path)) return(path)
  legacy <- file.path(dirname(path),.kaanon_legacy_name(basename(path)))
  if(file.exists(legacy)) legacy else path
}

kaanon_settings_path <- function() .kaanon_option('kaanon.settings_file',
  file.path(.kaanon_root,'kaanon-asetukset.json'))

kaanon_clean_settings <- function(values,previous=kaanon_setting_defaults()) {
  choices <- list(ranking=c('balanced','consonance','overlap'),metric_mode=c('auto','manual'),sonority_mode=c('intervals','chords'),mode=c('canon','counterpoint'),voices=as.character(2:4),
    forms=c('I','R','RI'),factors=names(kaanon_rhythm_factors()),repair_mode=c('strict','free'),
    out_den=c('2','4','8','16'),chain_direction=c('any','increasing','decreasing'),
    onset_tolerance_ticks=as.character(0:3))
  numeric_min <- c(phrase_bars=1,phrase_errors=0,chain_segments=2,chain_per_transition=1,chain_bank_size=1,chain_workers=1,
    bars=1,delay_min=0,delay_max=0,delay_step=0.00001,low=0,high=0,
    overlap=0,min_sonorities=0,min_pair_notes=0,strong_beat_period=0.00001,leap=0,errors=0,onset_errors=0,shift=1,changes=1,nodes=1,seconds=1,
    candidates=1,results=1,export_best=1,out_num=1,tempo=10,playback_tempo=10,gap=0)
  numeric_max <- c(chain_workers=32,low=127,high=127,seconds=600,tempo=300,playback_tempo=300)
  for(id in intersect(names(previous),names(values))) {
    v <- values[[id]]
    if(id %in% c('forms','factors')) {
      v <- as.character(unlist(v)); if(all(v %in% choices[[id]])) previous[[id]] <- v
    } else if(id %in% names(choices)) {
      if(length(v)==1 && !is.na(v) && as.character(v) %in% choices[[id]]) previous[[id]] <- as.character(v)
    } else if(is.logical(previous[[id]])) {
      if(is.logical(v) && length(v)==1 && !is.na(v)) previous[[id]] <- v
    } else if(id %in% names(numeric_min)) {
      if(is.numeric(v) && length(v)==1 && is.finite(v) && v>=numeric_min[id] &&
         (!id %in% names(numeric_max) || v<=numeric_max[id])) previous[[id]] <- as.numeric(v)
    } else if(is.character(v) && length(v)==1 && !is.na(v)) previous[[id]] <- v
  }
  previous
}

kaanon_load_settings <- function(path=kaanon_settings_path()) {
  defaults <- kaanon_setting_defaults()
  path <- .kaanon_existing_settings(path)
  if(!file.exists(path)) return(defaults)
  tryCatch({
    data <- jsonlite::fromJSON(path,simplifyVector=TRUE)
    if(!is.list(data) || !identical(data$version,1L) || !is.list(data$inputs)) return(defaults)
    kaanon_clean_settings(data$inputs,defaults)
  },error=function(e) defaults)
}

kaanon_save_settings <- function(values,path=kaanon_settings_path()) {
  values <- kaanon_clean_settings(values,kaanon_load_settings(path))
  tmp <- tempfile(pattern='.kaanon-settings-',tmpdir=dirname(path))
  on.exit(unlink(tmp))
  jsonlite::write_json(list(version=1L,inputs=values),tmp,auto_unbox=TRUE,pretty=TRUE)
  if(!file.rename(tmp,path)) stop('Asetustiedoston tallennus ei onnistunut.')
  invisible(values)
}
