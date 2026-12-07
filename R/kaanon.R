# Kaanon: aika mitataan neljasosina. Ei sivuvaikutuksia source-kutsussa.
.kaanon_root <- local({
  files <- vapply(sys.frames(),function(e) {
    f <- e$ofile
    if(is.null(f)) '' else as.character(f)[1]
  },character(1))
  f <- tail(files[basename(files)=='kaanon.R'],1)
  if(!length(f)) getwd() else dirname(dirname(normalizePath(f)))
})

kaanon_notes <- function(onset, duration, pitch, voice=1L) {
  n <- data.frame(onset=as.numeric(onset), duration=as.numeric(duration),
                  pitch=as.integer(pitch), voice=as.integer(voice))
  if (!nrow(n) || anyNA(n) || any(!is.finite(as.matrix(n))) ||
      any(n$onset < 0 | n$duration <= 0 | n$pitch < 0 | n$pitch > 127))
    stop('Nuotit tarvitsevat ei-negatiivisen alkuajan, positiivisen keston ja MIDI-korkeuden 0–127.')
  n <- n[order(n$voice,n$onset),]; rownames(n) <- NULL
  for (v in unique(n$voice)) {
    a <- n[n$voice==v,]
    if(nrow(a)>1 && any(head(a$onset+a$duration,-1)>tail(a$onset,-1)+1e-8))
      stop('Syotteen on oltava yksiääninen kussakin aanessa. Valitse melodiastemmat.')
  }
  n$id <- seq_len(nrow(n)); n
}

kaanon_input <- function(notes, measures=NULL, end=NULL) {
  notes <- kaanon_notes(notes$onset,notes$duration,notes$pitch,notes$voice)
  if(is.null(end)) end <- max(notes$onset+notes$duration)
  if(is.null(measures)) {
    starts <- seq(0,max(end-1e-8,0),by=4)
    measures <- data.frame(start=starts,length=4,numerator=4,denominator=4)
  }
  if(end+1e-8 < max(notes$onset+notes$duration)) stop('Loppuaika on ennen nuottien loppua.')
  list(notes=notes, measures=measures, end=end)
}

.notation_run <- function(action,path,folder) {
  python <- Sys.which('python3')
  if(!nzchar(python)) stop('Notaation tiedostokasittely tarvitsee Python 3:n.')
  script <- if(isNamespace(environment(.notation_run))) system.file('notation_io.py',package='kaanon')
    else file.path(.kaanon_root,'inst','notation_io.py')
  log <- suppressWarnings(system2(python,c(shQuote(script),
      action,shQuote(path),shQuote(folder)),stdout=TRUE,stderr=TRUE))
  status <- attr(log,'status')
  if(!is.null(status) && status!=0) {
    stop(paste(c('Notaation tiedostokasittely epäonnistui:',log),collapse='\n'),call.=FALSE)
  }
  invisible(NULL)
}

kaanon_read <- function(path, voices=NULL) {
  tmp <- tempfile(); dir.create(tmp); on.exit(unlink(tmp,recursive=TRUE))
  .notation_run('read',normalizePath(path),tmp)
  n <- read.csv(file.path(tmp,'notes.csv')); m <- read.csv(file.path(tmp,'measures.csv'))
  if(!is.null(voices)) n <- n[n$voice %in% voices,]
  input <- kaanon_input(n,m,as.numeric(readLines(file.path(tmp,'end.txt'))))
  ppq_path <- file.path(tmp,'midi_ppq.txt')
  if(file.exists(ppq_path)) input$midi_ppq <- as.integer(readLines(ppq_path))
  input
}

kaanon_themes <- function(input, bars=NULL) {
  if(!is.null(bars) && (length(bars)!=1 || bars<1 || bars!=as.integer(bars))) stop('Teematahtimaara on positiivinen kokonaisluku.')
  m <- input$measures
  if(is.null(bars)) bounds <- c(0,input$end) else {
    bounds <- c(m$start[seq(1,nrow(m),by=bars)],max(input$end,tail(m$start+m$length,1)))
  }
  themes <- list()
  for(v in unique(input$notes$voice)) for(i in seq_len(length(bounds)-1)) {
    a <- bounds[i]; b <- bounds[i+1]
    n <- input$notes[input$notes$voice==v & input$notes$onset<b-1e-8 &
                       input$notes$onset+input$notes$duration>a+1e-8,]
    if(!nrow(n)) next
    # Teemarajan ylittava nuotti katkaistaan rajalle; tyhja loppu sailyy span-arvossa.
    ends <- pmin(n$onset+n$duration,b)
    n$onset <- pmax(n$onset,a); n$duration <- ends-n$onset; n$onset <- n$onset-a
    k <- length(themes)+1L
    n$source <- paste0('T',k,':',seq_len(nrow(n)))
    themes[[k]] <- list(name=paste0('T',k), notes=n, span=b-a,
                        measures=transform(m[m$start>=a-1e-8 & m$start<b-1e-8,,drop=FALSE],start=start-a),
                        source_voice=v, first_measure=which.min(abs(m$start-a)))
  }
  if(!length(themes)) stop('Ei melodiateemoja.')
  themes
}

kaanon_options <- function(voices=2L, mode='canon', forms='O', factors=1,
    delays=0:8, transpositions=0:11, ranges=rep(list(c(36,96)),voices),
    allowed_intervals=c(0,3,4,7,8,9), allowed_sets=NULL,
    max_harmony_errors=0L, forbid_parallels=TRUE, forbid_crossing=FALSE,
    max_leap=12L, min_overlap=1, repair=FALSE, repair_mode='strict',
    max_shift=2L, max_changes=4L, repair_nodes=500L,
    max_candidates=10000L, max_results=30L, seconds=240,
    dissonances=FALSE, min_sonorities=0L, sonority_mode=c('intervals','chords'),
    allow_weak_steps=FALSE, strong_beat_period=2,
    metric_mode=c('auto','manual'), meter=NULL, stop_after_results=FALSE,
    ranking=c('balanced','consonance','overlap'), parallel_gap_tolerance=0.125,
    rotate_pairs=TRUE, anchor_pairs=TRUE, onset_classes=NULL,
    onset_catalog=NULL, max_onset_errors=0L, onset_strong_only=FALSE, survey_pairs_first=FALSE,
    forbid_same_motion=FALSE, distinct_themes=FALSE, onset_tolerance=0,
    min_pair_notes=0L,timing_class_pruning=FALSE,join_in_rests=FALSE,variable_chain_voices=FALSE) {
  if(!is.logical(variable_chain_voices) || length(variable_chain_voices)!=1L || is.na(variable_chain_voices))
    stop('Virheellinen vaihtuvan äänimäärän asetus.')
  if(!is.logical(join_in_rests) || length(join_in_rests)!=1L || is.na(join_in_rests))
    stop('Virheellinen taukoihin liittämisen asetus.')
  if(!is.logical(timing_class_pruning) || length(timing_class_pruning)!=1L || is.na(timing_class_pruning))
    stop('Virheellinen ajoitusluokkakarsinnan asetus.')
  if(!voices %in% 2:4 || length(voices)!=1) stop('Aanimaara on 2–4.')
  mode <- match.arg(mode,c('canon','counterpoint')); repair_mode <- match.arg(repair_mode,c('strict','free'))
  if(!all(vapply(list(forbid_same_motion,distinct_themes),function(flag)
    is.logical(flag) && length(flag)==1L && !is.na(flag),logical(1))))
    stop('Virheellinen teemojen erotteluasetus.')
  if(distinct_themes && mode!='counterpoint') stop('Eri teemajaksot voi vaatia vain kontrapunktihaussa.')
  if(!is.logical(allow_weak_steps) || length(allow_weak_steps)!=1 || is.na(allow_weak_steps) ||
     length(strong_beat_period)!=1 || !is.finite(strong_beat_period) || strong_beat_period<=0)
    stop('Tarkista epaiskujen asteikkoliikkeen asetukset.')
  if(!is.logical(stop_after_results) || length(stop_after_results)!=1 || is.na(stop_after_results)) stop('Virheellinen pysaytysasetus.')
  if(length(onset_tolerance)!=1L || !is.finite(onset_tolerance) || onset_tolerance<0)
    stop('Alukkeiden aikatoleranssin on oltava ei-negatiivinen.')
  if(!is.null(onset_classes)) {
    if(voices!=4L || !is.character(onset_catalog) || length(onset_catalog)!=4096L ||
       !length(onset_classes) || anyNA(onset_classes) || any(!onset_classes %in% onset_catalog))
      stop('Samanaikaisten alukkeiden joukkoluokat vaativat neliäänisen haun ja tunnetut tunnukset.')
    if(length(max_onset_errors)!=1L || !is.finite(max_onset_errors) ||
       max_onset_errors<0 || max_onset_errors!=floor(max_onset_errors))
      stop('Nelikon virherajan pitää olla ei-negatiivinen kokonaisluku.')
  }
  if(!is.logical(anchor_pairs) || length(anchor_pairs)!=1 || is.na(anchor_pairs)) stop('Virheellinen ankkurihakuasetus.')
  if(!is.logical(survey_pairs_first) || length(survey_pairs_first)!=1L || is.na(survey_pairs_first))
    stop('Virheellinen parikartoituksen asetus.')
  if(!is.logical(rotate_pairs) || length(rotate_pairs)!=1 || is.na(rotate_pairs)) stop('Virheellinen parien vuorotteluasetus.')
  if(length(parallel_gap_tolerance)!=1 || !is.finite(parallel_gap_tolerance) || parallel_gap_tolerance<0)
    stop('Rinnakkaisliikkeiden katkotoleranssin on oltava ei-negatiivinen.')
  ranking <- match.arg(ranking)
  metric_mode <- match.arg(metric_mode)
  sonority_mode <- match.arg(sonority_mode)
  if(voices==2L) sonority_mode <- 'intervals'
  if(length(min_sonorities)!=1 || !is.finite(min_sonorities) || min_sonorities<0 || min_sonorities!=floor(min_sonorities))
    stop('Yhteissointien vahimmaismaara on ei-negatiivinen kokonaisluku.')
  if(length(min_pair_notes)!=1L || !is.finite(min_pair_notes) ||
     min_pair_notes<0 || min_pair_notes!=floor(min_pair_notes))
    stop('Ääniparin yhteissoivien nuottien vähimmäismäärän on oltava ei-negatiivinen kokonaisluku.')
  forms <- unique(c('O',forms)); if(!all(forms %in% c('O','I','R','RI'))) stop('Tuntematon teemamuoto.')
  if(any(!is.finite(c(factors,delays,transpositions))) || !length(factors) ||
     !length(delays) || !length(transpositions) || any(factors<=0) || any(delays<0) ||
     any(transpositions!=round(transpositions))) stop('Virheelliset muunnosparametrit.')
  if(length(ranges)!=voices || any(vapply(ranges,function(x) length(x)!=2 || any(!is.finite(x)) || x[1]>x[2] || x[1]<0 || x[2]>127,logical(1)))) stop('Virheelliset aanialat.')
  if(length(seconds)!=1L || is.na(seconds) ||
     any(!is.finite(c(max_harmony_errors,max_leap,min_overlap,max_shift,max_changes,repair_nodes,max_candidates,max_results))) ||
     any(c(max_harmony_errors,max_leap,min_overlap,max_shift,max_changes)<0) ||
     any(c(repair_nodes,max_candidates,max_results,seconds)<=0)) stop('Virheelliset hakurajat.')
  as.list(environment())
}

.variation <- function(theme, form='O', factor=1, delay=0, transposition=0, voice=1) {
  n <- theme$notes
  sign <- if(form %in% c('I','RI')) -1 else 1
  axis <- theme$notes$pitch[1] # Kiintea akseli, ei muutu korjausten aikana.
  if(form %in% c('R','RI')) n$onset <- theme$span-n$onset-n$duration
  n$base <- if(sign==-1) 2*axis-n$pitch else n$pitch
  n$base <- n$base+transposition; n$sign <- sign
  n$pitch <- n$base; n$onset <- n$onset*factor+delay; n$duration <- n$duration*factor
  n$voice <- voice; n$form <- form; n$theme <- theme$name
  n[order(n$onset),]
}

# Sallittu joukko ilmaistaan transpositiosta riippumattomana PC-avaimena.
kaanon_pc_key <- function(p) {
  p <- sort(unique(p%%12)); if(!length(p)) return('')
  min(vapply(p,function(a) paste(sort((p-a)%%12),collapse=','),character(1)))
}

# First chromatic three-note window contained in each pitch-class mask.
.kaanon_3_1 <- local({
  masks <- 0:4095
  first <- rep(NA_integer_,length(masks))
  for(pc in 0:11) {
    window <- sum(bitwShiftL(1L,(pc+0:2)%%12L))
    first[is.na(first) & bitwAnd(masks,window)==window] <- pc
  }
  first
})

# Epaiskun lomasavel: molemmat viereiset liikkeet 1–2 puolisavelaskelta samaan suuntaan.
# Ajallinen jatkuvuus vaaditaan. Nuotti ei saa jatkua seuraavan vahvan iskun yli.
# Metrinen ruudukko ensimmaisen aanen alkuperaisista tahtirajoista.
# Vajaa alkutahti tulkitaan kohotahdiksi; viimeista tahtilajia jatketaan tarvittaessa.
.metric_strong_times <- function(meter,end) {
  if(is.null(meter) || !nrow(meter)) return(NULL)
  m <- meter[order(meter$start),]
  while(tail(m$start+m$length,1)<=end+1e-8) {
    last <- tail(m,1); last$start <- last$start+last$length
    last$length <- last$numerator*4/last$denominator
    m <- rbind(m,last)
  }
  strong <- numeric()
  for(i in seq_len(nrow(m))) {
    unit <- 4/m$denominator[i]; num <- m$numerator[i]
    nominal <- num*unit
    period <- if(num==3 || num==9) nominal else if(num==4) 2*unit else
      if(num>3 && num%%3==0) 3*unit else if(num==2) nominal else unit
    offset <- max(0,nominal-m$length[i])
    points <- m$start[i]-offset+seq(0,nominal,by=period)
    strong <- c(strong,points[points>=m$start[i]-1e-8 & points<=m$start[i]+m$length[i]+1e-8])
  }
  sort(unique(round(strong,9)))
}

.weak_scale_note <- function(on, en, pitch, r, prev, next_note, t, period, strong_times) {
  weak <- function(x) if(is.null(strong_times)) abs(x/period-round(x/period))>1e-8 else
    !any(abs(strong_times-x)<1e-8)
  if(is.na(prev) || is.na(next_note) || !weak(t) || !weak(on[r])) return(FALSE)
  if(abs(en[prev]-on[r])>1e-8 || abs(en[r]-on[next_note])>1e-8) return(FALSE)
  next_strong <- if(is.null(strong_times)) (floor(on[r]/period+1e-8)+1)*period else
    min(c(strong_times[strong_times>on[r]+1e-8],Inf))
  if(en[r]>next_strong+1e-8) return(FALSE)
  a <- pitch[r]-pitch[prev]; b <- pitch[next_note]-pitch[r]
  abs(a) %in% 1:2 && abs(b) %in% 1:2 && a*b>0
}

# Hakumuunnokset ovat valmiiksi aikajarjestyksessa.
.same_octave_voice <- function(a,b) {
  if(!nrow(a) || nrow(a)!=nrow(b)) return(FALSE)
  d <- a$pitch-b$pitch
  d[1]%%12==0 && all(d==d[1]) && all(abs(a$onset-b$onset)<=1e-8) &&
    all(abs(a$duration-b$duration)<=1e-8)
}

.octave_match <- function(on, duration, pitch, a, b) {
  if(!length(a) || length(a)!=length(b)) return(FALSE)
  if(any(abs(on[a]-on[b])>1e-8) || any(abs(duration[a]-duration[b])>1e-8)) return(FALSE)
  d <- pitch[a]-pitch[b]
  d[1]%%12==0 && all(d==d[1])
}

.parallel_theme <- function(a,b,rows_a=seq_along(a$pitch),rows_b=seq_along(b$pitch)) {
  if(length(rows_a)<2L || length(rows_a)!=length(rows_b)) return(FALSE)
  difference <- a$pitch[rows_a]-b$pitch[rows_b]
  # Unison and octave doublings are already checked separately.
  difference[1L]%%12L!=0L && all(difference==difference[1L]) &&
    all(abs(a$onset[rows_a]-b$onset[rows_b])<=1e-8) &&
    all(abs(a$duration[rows_a]-b$duration[rows_b])<=1e-8)
}

kaanon_evaluate <- function(n, o) .evaluate(n,o)

.empty_errors <- data.frame(type=character(),start=numeric(),end=numeric(),
                            voices=character(),notes=character(),detail=character())

.group_onsets <- function(onset,tolerance) {
  if(tolerance<=0 || length(onset)<2L) return(onset)
  rows <- order(onset)
  anchor <- onset[rows[1L]]
  for(row in rows[-1L]) {
    # Bound the distance from the first onset, not from its nearest neighbor.
    if(onset[row]-anchor>tolerance+1e-8) anchor <- onset[row]
    onset[row] <- anchor
  }
  onset
}

.pair_overlap_note_counts <- function(on_a,en_a,on_b,en_b) {
  count <- function(on,en,other_on,other_en) {
    # Ends touching starts do not create a sounding overlap.
    starts <- findInterval(en,sort(other_on),left.open=TRUE)
    ends <- findInterval(on,sort(other_en))
    sum(starts>ends)
  }
  on_a <- round(on_a,9L); en_a <- round(en_a,9L)
  on_b <- round(on_b,9L); en_b <- round(en_b,9L)
  a <- en_a>on_a; b <- en_b>on_b
  c(count(on_a[a],en_a[a],on_b[b],en_b[b]),
    count(on_b[b],en_b[b],on_a[a],en_a[a]))
}

.pair_timeline <- function(on,en,left_count,raw_times=NULL,count_overlap=FALSE) {
  times <- sort.int(unique(round(c(on,en),9)),method='radix')
  timeline <- if(is.null(raw_times) || identical(times,raw_times)) times else sort(unique(c(times,raw_times)))
  thresholds <- timeline+1e-8
  # In each monophonic block the last start identifies the sounding note.
  active <- lapply(list(seq_len(left_count),seq.int(left_count+1L,length(on))),function(rows) {
    if(is.unsorted(en[rows])) return(NULL)
    starts <- findInterval(thresholds,on[rows])
    count <- starts-findInterval(thresholds,en[rows])
    if(any(count>1L)) return(NULL)
    ifelse(count==1L,starts+rows[1L]-1L,0L)
  })
  rows <- if(all(lengths(active)>0L)) active
  events <- seq_along(timeline)
  if(!is.null(rows)) events <- which(rows[[1L]]>0L & rows[[2L]]>0L & events<length(times))
  note_counts <- if(count_overlap) {
    left <- seq_len(left_count)
    right <- seq.int(left_count+1L,length(on))
    .pair_overlap_note_counts(on[left],en[left],on[right],en[right])
  }
  list(times=times,rows=rows,events=events,note_counts=note_counts)
}

.repair_sweep <- function(on,en) {
  raw_times <- sort(unique(c(on,en)))
  times <- sort.int(unique(round(c(on,en),9)),method='radix')
  timeline <- if(identical(times,raw_times)) times else sort(unique(c(times,raw_times)))
  starts <- order(on); ends <- order(en)
  started <- findInterval(timeline+1e-8,on[starts])
  ended <- findInterval(timeline+1e-8,en[ends])
  rows <- if(exists('C_kaanon_active_rows',inherits=TRUE))
    .Call(C_kaanon_active_rows,starts,ends,started,ended)
  if(is.null(rows)) {
    rows <- vector('list',length(timeline))
    active <- logical(length(on))
    start_at <- end_at <- 0L
    for(k in seq_along(timeline)) {
      if(started[k]>start_at) {
        active[starts[seq.int(start_at+1L,started[k])]] <- TRUE
        start_at <- started[k]
      }
      if(ended[k]>end_at) {
        active[ends[seq.int(end_at+1L,ended[k])]] <- FALSE
        end_at <- ended[k]
      }
      rows[[k]] <- which(active)
    }
  }
  list(times=times,raw_times=raw_times,timeline=timeline,rows=rows)
}

.evaluate <- function(n, o, pair_only=FALSE, left_count=NULL, hard_only=FALSE,
    compact_error=FALSE, pair_timing=NULL, repair_timing=NULL,boundary_rows=NULL) {
  compact_error <- pair_only && compact_error
  onset_harmony <- !pair_only && !is.null(o$onset_classes)
  interval_harmony <- !onset_harmony && !hard_only
  check_chromatic <- !pair_only && o$voices>=4L
  variable_overlap <- !is.null(o$overlap_voices)
  overlap_voices <- if(variable_overlap) o$overlap_voices else o$voices
  peak_voices <- 0L
  on <- n$onset; duration <- n$duration; en <- on+duration
  pitch <- n$pitch; voice <- n$voice
  if(is.null(left_count)) {
    by_voice <- split(seq_along(voice),voice)
    ordered <- lapply(by_voice,function(rows) rows[order(on[rows])])
  } else {
    by_voice <- list(seq_len(left_count),seq.int(left_count+1L,length(on)))
    names(by_voice) <- as.character(voice[c(1L,left_count+1L)])
    ordered <- by_voice
  }
  if(check_chromatic) {
    step_from <- integer(length(on))
    for(rs in ordered) {
      steps <- which(abs(diff(pitch[rs]))==2L)
      step_from[rs[steps+1L]] <- rs[steps]
    }
    onset_ticks <- round(on,9)
  }
  if(interval_harmony && (o$dissonances || isTRUE(o$allow_weak_steps))) {
    prev <- following <- weak_prev <- weak_next <- rep(NA_integer_,length(on))
    for(rows in by_voice) {
      prev[rows] <- c(NA_integer_,head(rows,-1L))
      following[rows] <- c(tail(rows,-1L),NA_integer_)
    }
    for(rows in ordered) {
      weak_prev[rows] <- c(NA_integer_,head(rows,-1L))
      weak_next[rows] <- c(tail(rows,-1L),NA_integer_)
    }
  }
  err <- list()
  add <- function(type,a,b,vs,rs,detail) {
    record <- list(type=type,start=a,end=b,voices=paste(vs,collapse=','),
      notes=if(compact_error) rs else paste(rs,collapse=','),detail=detail)
    if(!is.null(boundary_rows)) {
      arriving <- boundary_rows[rs]
      record$mixed <- any(arriving) && !all(arriving)
    }
    err[[length(err)+1L]] <<- record
  }
  minimum_pair <- if(is.null(o$min_pair_notes)) 0L else o$min_pair_notes
  if(length(ordered)>1L) for(pair in combn(seq_along(ordered),2,simplify=FALSE)) {
    a <- ordered[[pair[1]]]; b <- ordered[[pair[2]]]
    if(minimum_pair>0L) {
      sounding <- if(pair_only && !is.null(left_count)) pair_timing$note_counts
      if(is.null(sounding)) sounding <- .pair_overlap_note_counts(on[a],en[a],on[b],en[b])
      if(any(sounding<minimum_pair)) {
        rows <- sort(c(a,b))
        add('pair_note_overlap',min(on[rows]),max(en[rows]),voice[c(a[1L],b[1L])],rows,
          sprintf('Yhteissoivia nuotteja äänissä %d ja %d, vähintään %d kummassakin',
            sounding[1L],sounding[2L],minimum_pair))
      }
    }
    if(!pair_only && isTRUE(o$forbid_same_motion) && .parallel_theme(n,n,a,b))
      add('same_motion',min(on[c(a,b)]),max(en[c(a,b)]),c(voice[a[1]],voice[b[1]]),
        sort(c(a,b)),'Sama teema soi samanaikaisesti eri sävelkorkeuksilta')
    if(.octave_match(on,duration,pitch,a,b)) add('doubling',min(on[a]),max(en[a]),
      c(voice[a[1]],voice[b[1]]),sort(c(a,b)),'Sama teema samanaikaisesti unisonossa tai oktaavissa')
  }
  if(is.null(repair_timing)) {
    raw_times <- if(!pair_only) sort(unique(c(on,en))) else NULL
    if(!is.null(left_count) && is.null(pair_timing)) pair_timing <- .pair_timeline(on,en,left_count,raw_times)
    times <- if(is.null(pair_timing)) sort.int(unique(round(c(on,en),9)),method='radix') else pair_timing$times
    # Pidä konsonanssin alkuperäinen pyöristämätön aikaruudukko.
    timeline <- if(pair_only || identical(times,raw_times)) times else sort(unique(c(times,raw_times)))
  } else {
    raw_times <- repair_timing$raw_times
    times <- repair_timing$times
    timeline <- repair_timing$timeline
  }
  strong_times <- if(interval_harmony && length(times) && isTRUE(o$allow_weak_steps) && identical(o$metric_mode,'auto'))
    .metric_strong_times(o$meter,max(times)) else NULL
  overlap <- good <- total <- 0
  gap_tolerance <- if(is.null(o$parallel_gap_tolerance)) 0.125 else o$parallel_gap_tolerance
  if(!pair_only) {
    counted_pairs <- new.env(hash=TRUE,parent=emptyenv())
    counted_chords <- new.env(hash=TRUE,parent=emptyenv())
  }
  allowed <- (0:11) %in% o$allowed_intervals
  # Compact keys preserve the same note-pair identity across event boundaries.
  pair_stride <- as.double(length(on))
  compact_pairs <- pair_stride*(pair_stride+1)<=.Machine$integer.max
  pair_rows <- pair_timing$rows
  events <- if(is.null(pair_timing)) seq_along(timeline) else pair_timing$events
  fast_pair <- !is.null(pair_rows) && (!interval_harmony ||
    (!o$dissonances && !isTRUE(o$allow_weak_steps)))
  if(o$forbid_parallels && !fast_pair)
    parallel_history <- new.env(hash=TRUE,parent=emptyenv())
  if(fast_pair && length(events)) {
    left <- pair_rows[[1L]][events]; right <- pair_rows[[2L]][events]
    if(voice[left[1L]]>voice[right[1L]]) {
      tmp <- left; left <- right; right <- tmp
    }
    p <- pitch[left]; q <- pitch[right]
    intervals <- abs(q-p)%%12L
    vs <- voice[c(left[1L],right[1L])]
    if(exists('C_kaanon_pair_rules',inherits=TRUE) &&
        all(is.finite(pitch)) && all(pitch==trunc(pitch)) && all(abs(pitch)<=127)) {
      violations <- .Call(C_kaanon_pair_rules,left,right,pitch,as.double(en),events,times,allowed,
        as.logical(c(interval_harmony,o$forbid_crossing,o$forbid_parallels)),gap_tolerance)
      harmony_at <- which(bitwAnd(violations,1L)!=0L)
      crossing_at <- which(bitwAnd(violations,2L)!=0L)
      parallel_at <- which(bitwAnd(violations,4L)!=0L)
    } else {
      harmony_at <- if(interval_harmony) which(!allowed[intervals+1L])
      crossing_at <- if(o$forbid_crossing) which(p<q)
      parallel_at <- if(o$forbid_parallels && length(events)>1L) {
        ends_at <- pmin(en[left],en[right])
        i <- seq.int(2L,length(events))
        i[times[events[i]]-ends_at[i-1L]<=gap_tolerance+1e-8 &
          diff(p)*diff(q)>0 & intervals[i]==intervals[i-1L] & intervals[i] %in% c(0,7)]
      }
    }
    for(i in harmony_at) {
      k <- events[i]
      add('harmony',times[k],times[k+1L],vs,c(left[i],right[i]),paste0('interval=',intervals[i]))
    }
    for(i in crossing_at) {
      k <- events[i]
      add('crossing',times[k],times[k+1L],vs,c(left[i],right[i]),'Aanten jarjestys rikkoutuu')
    }
    for(i in parallel_at) {
      k <- events[i]
      add('parallel',times[k],times[k+1L],vs,c(left[i],right[i]),
        'Rinnakkainen kvintti tai oktaavi (myos lyhyen artikulaatiokatkon yli)')
    }
    events <- integer()
  }
  active_rows <- repair_timing$rows
  if(is.null(pair_rows) && is.null(active_rows)) {
    thresholds <- timeline+1e-8
    starts <- order(on); ends <- order(en)
    started <- findInterval(thresholds,on[starts])
    ended <- findInterval(thresholds,en[ends])
    if(exists('C_kaanon_active_rows',inherits=TRUE))
      active_rows <- .Call(C_kaanon_active_rows,starts,ends,started,ended)
    start_at <- end_at <- 0L
    rows <- integer()
  }
  rule_at <- if(!pair_only) match(timeline,times,nomatch=0L)
  raw_at <- if(!pair_only) match(timeline,raw_times,nomatch=0L)
  for(k in events) {
    i <- if(pair_only) k else rule_at[k]
    j <- if(pair_only) 0L else raw_at[k]
    rules <- i>0L && i<length(times)
    consonance <- j>0L && j<length(raw_times)
    if(!rules && !consonance) next
    t <- timeline[k]
    if(!is.null(pair_rows)) {
      rows <- c(pair_rows[[1L]][k],pair_rows[[2L]][k])
    } else if(!is.null(active_rows)) {
      rows <- active_rows[[k]]
    } else {
      if(started[k]>start_at) {
        rows <- c(rows,starts[seq.int(start_at+1L,started[k])])
        if(is.unsorted(rows)) rows <- sort.int(rows,method='radix')
        start_at <- started[k]
      }
      if(ended[k]>end_at) {
        rows <- rows[!rows %in% ends[seq.int(end_at+1L,ended[k])]]
        end_at <- ended[k]
      }
    }
    size <- length(rows)
    if(rules && check_chromatic && size>=3L) {
      pcs <- pitch[rows]%%12L
      first <- .kaanon_3_1[1L+sum(bitwShiftL(1L,unique(pcs)))]
      if(!is.na(first)) {
        cluster <- (first+0:2)%%12L
        offenders <- rows[pcs %in% cluster]
        add('cluster_3_1',t,times[i+1L],voice[offenders],offenders,
          paste0('Kielletty joukkoluokka 3-1 · sävelluokat ',paste(cluster,collapse=',')))
      }
    }
    if(rules && check_chromatic && size>=2L) {
      arrivals <- rows[step_from[rows]>0L & onset_ticks[rows]==t]
      for(r in arrivals) {
        previous <- step_from[r]
        middle <- ((pitch[previous]+pitch[r])/2)%%12L
        sounding <- rows[voice[rows]!=voice[r] & pitch[rows]%%12L==middle]
        if(length(sounding)) add('chromatic_step',t,t,c(voice[r],voice[sounding]),
          c(previous,r,sounding),paste0('Kokosävelaskelen välinen sävelluokka ',middle,' soi toisessa äänessä'))
      }
    }
    if(consonance && variable_overlap) peak_voices <- max(peak_voices,size)
    if(rules && !pair_only && (size==overlap_voices || (variable_overlap && size>overlap_voices))) {
      overlap <- overlap+times[i+1L]-t
      if(o$voices>=3L) assign(paste(rows,collapse=','),TRUE,counted_chords)
    }
    if(size<2L) next
    end <- if(rules) times[i+1L]
    good_pairs <- pair_count <- 0L
    for(a in seq_len(size-1L)) for(b in seq.int(a+1L,size)) {
      rs <- rows[c(a,b)]
      if(voice[rs[1]]>voice[rs[2]]) rs <- rev(rs)
      p <- pitch[rs]; vs <- voice[rs]
      int <- abs(p[2]-p[1])%%12
      ok <- allowed[int+1L]
      if(consonance) {
        pair_count <- pair_count+1L
        good_pairs <- good_pairs+ok
      }
      if(!rules) next
      if(!pair_only) {
        key <- if(compact_pairs) as.character(as.integer(rows[a]*pair_stride+rows[b]))
          else paste(rows[a],rows[b],sep=',')
        counted_pairs[[key]] <- TRUE
      }
      if(interval_harmony && !ok && isTRUE(o$allow_weak_steps)) for(r in rs) {
        if(.weak_scale_note(on,en,pitch,r,weak_prev[r],weak_next[r],t,o$strong_beat_period,strong_times)) {
          ok <- TRUE
          break
        }
      }
      if(interval_harmony && !ok && o$dissonances) for(r in rs) {
        before <- prev[r]; after <- following[r]
        if(!is.na(before) && !is.na(after) && abs(t-round(t))>1e-8 && abs(on[r]-t)<1e-8) {
          left <- pitch[r]-pitch[before]; right <- pitch[after]-pitch[r]
          other <- rs[if(r==rs[1]) 2L else 1L]
          held <- on[other]<=on[before]+1e-8 && en[other]>on[after]+1e-8
          neighbors <- (left*right>0 || left == -right) && abs(left) %in% 1:2 && abs(right) %in% 1:2
          endpoints <- all(allowed[abs(pitch[c(before,after)]-pitch[other])%%12+1L])
          if(held && neighbors && endpoints) ok <- TRUE
        }
      }
      if(interval_harmony && !ok) add('harmony',t,end,vs,rs,paste0('interval=',int))
      if(o$forbid_crossing && p[1]<p[2]) add('crossing',t,end,vs,rs,'Aanten jarjestys rikkoutuu')
      if(o$forbid_parallels) {
        key <- paste(vs,collapse=',')
        old <- get0(key,parallel_history,inherits=FALSE)
        if(!is.null(old)) {
          movement <- p-old$pitch
          if(t-old$until<=gap_tolerance+1e-8 && all(movement!=0) &&
             prod(movement)>0 && int %in% c(0,7) && old$interval==int)
            add('parallel',t,end,vs,rs,'Rinnakkainen kvintti tai oktaavi (myos lyhyen artikulaatiokatkon yli)')
        }
        assign(key,list(pitch=p,interval=int,until=min(en[rs])),parallel_history)
      }
    }
    if(consonance) {
      w <- raw_times[j+1L]-t
      total <- total+w; good <- good+w*(good_pairs/pair_count)
    }
    if(rules && !pair_only && !is.null(o$allowed_sets)) {
      set <- kaanon_pc_key(pitch[rows])
      if(!set %in% o$allowed_sets) add('set',t,end,voice[rows],rows,set)
    }
  }
  if(onset_harmony) {
    tolerance <- if(is.null(o$onset_tolerance)) 0 else o$onset_tolerance
    onset <- .group_onsets(round(on,9L),tolerance)
    rows_to_check <- seq_along(on)
    if(isTRUE(o$onset_strong_only)) {
      strong <- if(identical(o$metric_mode,'auto')) .metric_strong_times(o$meter,max(onset))
      if(is.null(strong)) {
        beat <- onset/o$strong_beat_period
        rows_to_check <- which(abs(beat-round(beat))<=tolerance/o$strong_beat_period+1e-8)
      } else {
        rows_to_check <- which(vapply(onset,function(t) any(abs(strong-t)<tolerance+1e-8),logical(1)))
      }
    }
    groups <- split(rows_to_check,match(onset[rows_to_check],unique(onset[rows_to_check])))
    for(rows in groups) {
      pcs <- sort(unique(pitch[rows]%%12L))
      forte <- o$onset_catalog[1L+sum(bitwShiftL(1L,pcs))]
      if(is.na(forte) || !forte %in% o$onset_classes) {
        time <- onset[rows[1L]]
        add('onset_set',time,time,voice[rows],rows,
          paste0(if(is.na(forte)) 'Tuntematon joukkoluokka' else forte,
            ' · sävelluokat ',paste(pcs,collapse=',')))
      }
    }
  }
  for(v in seq_len(o$voices)) {
    rs <- by_voice[[as.character(v)]]
    p <- pitch[rs]
    bad <- rs[p<o$ranges[[v]][1] | p>o$ranges[[v]][2]]
    for(r in bad) add('range',on[r],en[r],v,r,'Aaniala')
    for(j in which(abs(diff(p))>o$max_leap)) {
      r <- rs[j+1L]
      add('leap',on[r],en[r],v,rs[c(j,j+1L)],'Liian suuri hyppy')
    }
  }
  # Yhtenainen sama rikkomus lasketaan kerran.
  errors <- .empty_errors
  boundary_harmony <- 0L
  if(length(err)) {
    chr <- function(key) vapply(err,`[[`,character(1),key)
    num <- function(key) vapply(err,`[[`,numeric(1),key)
    type <- chr('type'); voices <- chr('voices'); detail <- chr('detail')
    start <- num('start'); end <- num('end')
    if(!compact_error) notes <- chr('notes')
    if(!is.null(boundary_rows)) mixed <- vapply(err,`[[`,logical(1),'mixed')
    ix <- order(type,voices,detail,start)
    keep <- rep(TRUE,length(ix)); last <- ix[1L]
    for(i in ix[-1L]) {
      if(type[i]!='parallel' && type[i]==type[last] && voices[i]==voices[last] &&
         detail[i]==detail[last] && abs(start[i]-end[last])<1e-8) {
        end[last] <- end[i]
        if(!pair_only) notes[last] <- paste(unique(unlist(strsplit(notes[c(last,i)],',',fixed=TRUE))),collapse=',')
        if(!is.null(boundary_rows)) mixed[last] <- mixed[last] || mixed[i]
        keep[i] <- FALSE
      } else last <- i
    }
    ix <- ix[keep[ix]]
    if(!is.null(boundary_rows))
      boundary_harmony <- sum(mixed[ix] & type[ix] %in% c('harmony','set','onset_set'))
    if(pair_only) {
      hard <- type[ix]!='harmony'
      first <- if(any(hard)) ix[which(hard)[1L]] else ix[1L]
      ix <- first
      if(compact_error) {
        example <- err[[first]]
        example$end <- end[first]
        return(list(example=example,harmony=sum(!hard),hard=sum(hard)))
      }
    }
    errors <- data.frame(type=type[ix],start=start[ix],end=end[ix],
      voices=voices[ix],notes=notes[ix],detail=detail[ix])
    if(pair_only) return(list(errors=errors,harmony=sum(!hard),hard=sum(hard)))
  }
  if(pair_only) return(if(compact_error) list(example=NULL,harmony=0L,hard=0L) else
    list(errors=errors,harmony=0L,hard=0L))
  harmony <- sum(errors$type %in% c('harmony','set','onset_set')); hard <- nrow(errors)-harmony
  interval_count <- length(counted_pairs); chord_count <- length(counted_chords)
  sonority_mode <- if(is.null(o$sonority_mode) || o$voices==2L) 'intervals' else o$sonority_mode
  minimum <- if(is.null(o$min_sonorities)) 0L else o$min_sonorities
  sonority_count <- if(sonority_mode=='intervals') interval_count else chord_count
  result <- list(errors=errors,harmony=harmony,hard=hard,overlap=overlap,
       interval_count=interval_count,chord_count=chord_count,sonority_count=sonority_count,
       valid=hard==0 && harmony<=(if(onset_harmony) o$max_onset_errors else o$max_harmony_errors) && overlap+1e-8>=o$min_overlap && sonority_count>=minimum,
       consonance=if(total>0) good/total else NA_real_)
  if(!is.null(boundary_rows)) result$boundary_harmony <- boundary_harmony
  if(variable_overlap) result$peak_voices <- peak_voices
  result
}

.repair <- function(n,o,deadline,resume=NULL,batch_nodes=Inf,initial=NULL) {
  n$key <- if(o$repair_mode=='strict') n$source else paste(n$voice,n$source,sep='/')
  keys <- unique(n$key); zero <- setNames(rep(0,length(keys)),keys)
  key_index <- match(n$key,keys)
  direction <- if(o$repair_mode=='strict') n$sign else 1
  pitches <- function(d) n$base+direction*d[key_index]
  evaluation_notes <- as.list(n[c('onset','duration','pitch','voice')])
  repair_timing <- .repair_sweep(n$onset,n$onset+n$duration)
  limit <- if(is.null(o$onset_classes)) o$max_harmony_errors else o$max_onset_errors
  score <- function(e,d) c(e$hard,max(0,e$harmony-limit),sum(d!=0),sum(abs(d)),max(abs(d)))
  anchor_rows <- if(!is.null(o$onset_classes))
    lapply(2:4,function(v) which(n$voice %in% c(1L,v)))
  evaluate_repair <- function(pitch) {
    a <- evaluation_notes
    a$pitch <- pitch
    e <- .evaluate(a,o,repair_timing=repair_timing)
    for(rows in anchor_rows) {
      pair <- .evaluate(lapply(a,`[`,rows),o,pair_only=TRUE)
      if(pair$hard>0 || pair$harmony>o$max_harmony_errors) {
        err <- pair$errors[1L,,drop=FALSE]
        err$type <- 'anchor_pair'
        err$notes <- paste(rows[as.integer(strsplit(err$notes,',',fixed=TRUE)[[1L]])],collapse=',')
        e$errors <- rbind(e$errors,err)
        e$hard <- e$hard+1L
        e$valid <- FALSE
      }
    }
    e
  }
  if(is.null(initial)) initial <- if(is.null(resume)) evaluate_repair(n$pitch) else resume$initial
  # A mixed-radix key is exact only while it fits in an R integer. Longer
  # phrases retain the existing unbounded string representation.
  shift_limit <- floor(o$max_shift)
  radix <- 2*shift_limit+1
  numeric_hash <- if(is.null(resume)) radix^length(keys)<=.Machine$integer.max
    else isTRUE(resume$numeric_hash)
  weights <- if(numeric_hash) radix^(seq_along(keys)-1L)
  state_key <- if(numeric_hash) function(d) as.character(as.integer(sum((d+shift_limit)*weights)))
    else function(d) {
      changed <- which(d!=0L)
      if(!length(changed)) '0' else paste(changed,d[changed],sep=':',collapse=',')
    }
  if(is.null(resume)) {
    d <- zero; ev <- initial
    queue <- new.env(parent=emptyenv(),hash=TRUE)
    order_ids <- integer()
    capacity <- max(32L,min(128L,o$repair_nodes,2*batch_nodes))
    ranks <- matrix(0,ncol=5L,nrow=capacity); inserted <- 0L
    seen <- new.env(hash=TRUE,parent=emptyenv())
    seen[[state_key(d)]] <- TRUE
    visited <- 0L
  } else {
    queue <- resume$queue; seen <- resume$seen; visited <- resume$visited
    order_ids <- resume$order_ids; ranks <- resume$ranks; inserted <- resume$inserted
  }
  before <- function(a,b) {
    for(column in 1:5) {
      left <- ranks[a,column]; right <- ranks[b,column]
      if(left!=right) return(left<right)
    }
    a<b
  }
  size <- length(order_ids)
  push <- function(d,e) {
    inserted <<- inserted+1L
    id <- inserted
    if(id>nrow(ranks)) ranks <<- rbind(ranks,matrix(0,ncol=5L,nrow=nrow(ranks)))
    ranks[id,] <<- score(e,d)
    assign(as.character(id),list(d=d,e=e),queue)
    size <<- size+1L
    at <- size
    while(at>1L) {
      parent <- at%/%2L
      if(!before(id,order_ids[parent])) break
      order_ids[at] <<- order_ids[parent]
      at <- parent
    }
    order_ids[at] <<- id
  }
  pop <- function() {
    id <- order_ids[1L]
    last <- order_ids[size]
    size <<- size-1L
    at <- 1L
    while(2L*at<=size) {
      child <- 2L*at
      if(child<size && before(order_ids[child+1L],order_ids[child])) child <- child+1L
      if(!before(order_ids[child],last)) break
      order_ids[at] <<- order_ids[child]
      at <- child
    }
    if(size) order_ids[at] <<- last
    key <- as.character(id)
    state <- get(key,queue,inherits=FALSE)
    rm(list=key,envir=queue)
    state
  }
  batch_end <- visited+batch_nodes
  if(is.null(resume)) push(d,ev)
  while(size && visited<o$repair_nodes && visited<batch_end && proc.time()[3]<deadline) {
    state <- pop()
    visited <- visited+1L; d <- state$d; ev <- state$e
    if(ev$valid) {
      n$pitch <- pitches(d)
      return(list(notes=n,evaluation=ev,delta=d,nodes=visited,status='found_heuristic'))
    }
    offender <- unique(as.integer(unlist(strsplit(ev$errors$notes,',',fixed=TRUE))))
    if(!length(offender)) break
    for(key in unique(key_index[offender])) for(step in c(-1,1)) {
      nextd <- d; nextd[key] <- nextd[key]+step
      if(abs(nextd[key])>o$max_shift || sum(nextd!=0)>o$max_changes) next
      hash <- state_key(nextd)
      if(!is.null(seen[[hash]])) next
      seen[[hash]] <- TRUE
      pitch <- pitches(nextd)
      if(any(pitch<0 | pitch>127)) next
      push(nextd,evaluate_repair(pitch))
    }
  }
  list(notes=n,evaluation=initial,delta=zero,nodes=visited,
       status=if(size) 'repair_limit' else 'repair_exhausted_local',
       resume=list(queue=queue,seen=seen,visited=visited,initial=initial,numeric_hash=numeric_hash,
         order_ids=head(order_ids,size),ranks=ranks,inserted=inserted))
}

# Leksikografinen hyvyysjarjestys: jokainen aiempi kriteeri ratkaisee ennen seuraavaa.
.rank_order <- function(harmony,changed,movement,consonance,overlap,boundary,ranking) {
  consonance[!is.finite(consonance)] <- -Inf
  switch(ranking,
    balanced=order(harmony,changed,movement,-consonance,-overlap,boundary),
    consonance=order(harmony,-consonance,changed,movement,-overlap,boundary),
    overlap=order(harmony,-overlap,changed,movement,-consonance,boundary))
}

kaanon_rank <- function(results,ranking='balanced') {
  ranking <- match.arg(ranking,c('balanced','consonance','overlap'))
  if(!length(results)) return(results)
  keys <- vapply(results,function(x) c(x$evaluation$harmony,x$changed_sources,x$movement,
    x$consonance,if(is.null(x$evaluation$overlap)) 0 else x$evaluation$overlap,
    if(is.null(x$boundary_movement)) 0 else x$boundary_movement),numeric(6))
  results[.rank_order(keys[1L,],keys[2L,],keys[3L,],keys[4L,],keys[5L,],keys[6L,],ranking)]
}

# Sama soiva ratkaisu voi syntyä eri ääninumeroilla tai alkuhiljaisuudella.
.solution_key <- function(notes) {
  relative_onset <- round(notes$onset - min(notes$onset), 8)
  duration <- round(notes$duration, 8)
  voice_keys <- vapply(split(seq_len(nrow(notes)), notes$voice), function(rows) {
    rows <- rows[order(relative_onset[rows], duration[rows], notes$pitch[rows])]
    paste(relative_onset[rows], duration[rows], notes$pitch[rows], sep=',', collapse=';')
  }, character(1))
  paste(sort(voice_keys), collapse='|')
}

.never_stop <- function() FALSE

.initial_theme_order <- function(themes,random_theme_order) {
  if(isTRUE(random_theme_order) && length(themes)>1L) sample.int(length(themes))
  else seq_along(themes)
}

kaanon_generate <- function(themes, options=kaanon_options(), progress=NULL, opening_variants=FALSE,
    opening_targets=NULL,cancel=.never_stop,random_theme_order=FALSE,random_pair_order=FALSE,
    balanced_openings=FALSE,save_partial=NULL,resume_checkpoint=NULL,save_checkpoint=NULL) {
  theme_order <- if(!is.null(resume_checkpoint)) resume_checkpoint$theme_order else
    .initial_theme_order(themes,is.null(opening_targets) && isTRUE(random_theme_order))
  result <- .generate(themes,options,progress,checkpoint=resume_checkpoint,
    keep_checkpoint=!is.null(save_checkpoint),opening_variants=opening_variants,
    opening_targets=opening_targets,cancel=cancel,theme_order=theme_order,
    random_pair_order=random_pair_order,balanced_openings=balanced_openings,
    save_partial=save_partial,durable_checkpoint=!is.null(save_checkpoint))
  state <- attr(result,'checkpoint')
  if(!is.null(state) && !is.null(save_checkpoint)) save_checkpoint(state)
  attr(result,'checkpoint') <- NULL
  result
}

.variant_label <- function(theme,form,factor) {
  label <- as.character(factor)
  fractions <- match(factor,c(1/3,2/3,3/2))
  fractional <- !is.na(fractions)
  label[fractional] <- c('1/3','2/3','3/2')[fractions[fractional]]
  paste(theme,form,paste0(label,'x'),sep=' / ')
}

.counterpoint_evaluations <- function(themes) {
  # Private to one search: its tasks only vary budgets and chain context.
  cache <- new.env(parent=emptyenv())
  cache$pairs <- new.env(hash=TRUE,parent=emptyenv())
  cache$quartets <- new.env(hash=TRUE,parent=emptyenv())
  cache$pair_hits <- cache$quartet_hits <- 0L
  meters <- lapply(themes,`[[`,'measures')
  cache$meter_ids <- vapply(meters,function(meter)
    which(vapply(meters,identical,logical(1),y=meter))[1L],integer(1))
  cache
}

.generate <- function(themes,options,progress,checkpoint=NULL,keep_checkpoint=FALSE,collect=NULL,
    opening_variants=FALSE,opening_targets=NULL,stop_collect=NULL,cancel=.never_stop,
    continuation_path=NULL,theme_order=seq_along(themes),evaluations=NULL,random_pair_order=FALSE,
    keep_examples=TRUE,balanced_openings=FALSE,save_partial=NULL,durable_checkpoint=FALSE) {
  o <- options; started <- proc.time()[3]
  prior <- if(durable_checkpoint) checkpoint$totals
  previous <- function(name,default=0L) {
    value <- prior[[name]]
    if(is.null(value)) default else value
  }
  tested <- previous('tested')
  candidate_limit <- as.double(tested)+o$max_candidates
  prior_elapsed <- previous('elapsed')
  resumed_root <- previous('root')
  forbid_motion <- isTRUE(o$forbid_same_motion)
  survey_mode <- isTRUE(o$survey_pairs_first) && !identical(o$rotate_pairs,FALSE) &&
    o$voices==4L && !o$repair && (o$mode=='counterpoint' || !is.null(o$onset_classes))
  surveying <- survey_mode && !isTRUE(checkpoint$survey_complete)
  continuation_started <- started
  survey_seconds <- if(is.null(checkpoint$survey_seconds)) 0 else checkpoint$survey_seconds
  deadline <- if(surveying) Inf else started+o$seconds
  # Varaa korjauksille osa kokonaisajasta, mutta etsi ensin korjaamattomat ratkaisut.
  scan_deadline <- if(o$repair) started+o$seconds*0.6 else deadline
  pending <- list(); repair_attempted <- previous('repair_attempted')
  results <- list(); seen <- new.env(hash=TRUE,parent=emptyenv()); repair_limited <- 0L
  exhausted <- TRUE
  if(!is.null(progress) && !is.function(progress)) stop('progress on funktio tai NULL.')
  expanded <- previous('expanded'); current_theme <- 0L; last_progress <- -Inf
  pair_tested <- previous('pair_tested'); pair_accepted <- previous('pair_accepted')
  if(survey_mode && isTRUE(checkpoint$survey_complete)) {
    pair_tested <- checkpoint$pair_tested
    pair_accepted <- checkpoint$pair_accepted
  }
  forms <- unique(o$forms); factors <- unique(o$factors)
  delays <- unique(o$delays); transpositions <- unique(o$transpositions)
  varied_roots <- isTRUE(opening_variants) && o$mode=='counterpoint'
  root_grid <- expand.grid(t=theme_order,f=if(varied_roots) forms else 'O',
    a=if(varied_roots) factors else 1,KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
  theme_names <- vapply(themes,`[[`,character(1),'name')
  root_names <- theme_names[root_grid$t]
  if(varied_roots) root_names <- .variant_label(root_names,root_grid$f,root_grid$a)
  if(!is.null(opening_targets)) {
    keep <- root_names %in% opening_targets
    if(!varied_roots || !any(keep)) stop('Pyydettyjä aloitusvariantteja ei löydy hakuasetuksista.')
    root_grid <- root_grid[keep,,drop=FALSE]
    root_names <- root_names[keep]
  }
  seed_roots <- which(root_grid$f=='O' & root_grid$a==1)
  balanced_roots <- varied_roots && isTRUE(balanced_openings) && is.null(opening_targets)
  focused_roots <- !balanced_roots && is.null(opening_targets) && varied_roots && length(seed_roots)>0L &&
    length(seed_roots)<nrow(root_grid) && !survey_mode
  target_roots <- if(is.null(checkpoint$target_roots)) rep(FALSE,nrow(root_grid)) else checkpoint$target_roots
  # Unlimited searches still rotate from seed openings to the wider domain.
  phase_budget <- if(is.finite(scan_deadline)) scan_deadline-started else 30
  seed_until <- started+phase_budget*0.60
  focus_until <- started+phase_budget*0.90
  opening_phase <- 'all'
  opening_phases <- previous('opening_phases',character())
  if(length(opening_phases)) opening_phase <- tail(opening_phases,1L)
  count_continuations <- focused_roots || !is.null(opening_targets)
  continuation_found <- if(is.null(checkpoint$continuation_found)) 0L else checkpoint$continuation_found
  pair_total <- nrow(root_grid)*length(forms)*length(factors)*length(delays)*
    length(transpositions)*(if(o$mode=='counterpoint') length(themes) else 1L)
  search_voice <- 0L
  track_pairs <- o$voices==4L && (!o$repair || !is.null(o$onset_classes))
  ranked_results <- function(results) {
    if(!length(results)) return(results)
    results <- kaanon_rank(results,if(is.null(o$ranking)) 'balanced' else o$ranking)
    if(varied_roots && length(results)>o$max_results) {
      opening <- vapply(results,`[[`,character(1),'opening')
      # Preserve the best result for each represented opening before filling
      # the remaining bank slots by score.
      slots <- if(balanced_roots) {
        ending <- vapply(results,`[[`,character(1),'bank_ending')
        # Diversify endings within each opening, then rotate across openings.
        priority <- order(duplicated(data.frame(opening,ending)))
        round <- integer(length(results))
        for(group in split(priority,opening[priority])) round[group] <- seq_along(group)
        order(round)
      } else order(duplicated(opening))
      results <- results[sort(head(slots,o$max_results))]
    } else results <- head(results,o$max_results)
    results
  }
  saved_count <- 0L
  saved_at <- -Inf
  snapshot <- function(now) {
    if(is.null(save_partial) || length(results)<=saved_count || now-saved_at<5) return()
    by_theme <- apply(rejected,c(1L,3L),sum)
    partial <- structure(list(results=ranked_results(results),options=o,tested=tested,
      found_total=length(results),unchanged_found=sum(vapply(results,function(r) r$status=='unchanged',logical(1))),
      elapsed=unname(prior_elapsed+now-started),status='search_limit',
      diagnostics=list(counts=colSums(by_theme),by_theme=by_theme,by_voice=apply(rejected,c(2L,3L),sum),
        termination='interrupted'),
      stats=list(visited_openings=if(balanced_roots) root_names[roots_visited],
        eligible_openings=if(balanced_roots) length(root_names),
        continuation_found=if(count_continuations) continuation_found)),class='kaanon_result')
    save_partial(partial)
    saved_at <<- now
    saved_count <<- length(results)
  }
  emit_progress <- function(stage,force=FALSE,now=NULL) {
    if(is.null(progress) && is.null(save_partial)) return(invisible(NULL))
    now <- if(is.null(now)) proc.time()[3] else now
    if(!force && now-last_progress<0.2) return(invisible(NULL))
    last_progress <<- now
    if(stage %in% c('scan','repair')) snapshot(now)
    if(is.null(progress)) return(invisible(NULL))
    progress(list(stage=stage,elapsed=unname(now-started),seconds=o$seconds,
      budget_fraction=if(surveying) min(1,pair_tested/max(1,pair_total)) else
        min(1,(now-continuation_started)/o$seconds),
      continuation_elapsed=unname(now-continuation_started),
      surveying_pairs=surveying,pair_total=pair_total,survey_seconds=survey_seconds,
      theme=current_theme,themes=nrow(root_grid),expanded=expanded,opening_phase=opening_phase,
      opening_variant=if(varied_roots && current_theme>0L) root_names[current_theme],
      tested=tested,candidate_limit=candidate_limit,found=if(stage=='done') found_total else length(results),
      continuation_found=if(count_continuations) continuation_found,
      track_pairs=track_pairs,pair_tested=pair_tested,pair_accepted=pair_accepted,search_voice=search_voice,
      repair_attempted=repair_attempted,repair_candidates=length(pending),
      rejection_counts=if(current_theme>0L) colSums(rejected[current_theme,,]) else numeric()))
    invisible(NULL)
  }
  if(!is.null(checkpoint)) {
    results <- checkpoint$results; seen <- checkpoint$seen
    pending <- checkpoint$pending
  }
  emit_progress('start',TRUE)
  add_result <- function(n,ev,delta,settings,status,starts=NULL) {
    endpoints <- if(varied_roots) {
      if(is.null(starts)) starts <- tapply(n$onset,n$voice,min)
      settings$variant[c(1L,which.max(starts))]
    }
    if(is.null(collect)) {
      hash <- .solution_key(n)
      if(varied_roots) hash <- paste(hash,paste(endpoints,collapse=' > '),sep='|')
      if(exists(hash,seen,inherits=FALSE)) return(invisible(NULL))
      assign(hash,TRUE,seen)
    }
    ending <- NA_character_
    if(varied_roots) {
      latest <- which(abs(starts-max(starts))<=1e-8)
      if(length(latest)==1L && starts[latest]>starts[1L]+1e-8 &&
         all(starts[1L]<=starts+1e-8)) {
        ending <- endpoints[2L]
        if(focused_roots) {
          target <- match(ending,root_names)
          if(!is.na(target)) target_roots[target] <<- TRUE
        }
      }
    }
    changed <- if(length(delta)) sum(delta!=0) else 0L
    occurrences <- sum(n$pitch!=n$base)
    movement <- if(length(delta)) sum(abs(delta)) else 0
    result <- list(notes=n,settings=settings,evaluation=ev,
      kind=if(o$mode=='canon' && o$repair_mode=='free' && occurrences>0) 'modified_counterpoint' else o$mode,
      changes=data.frame(source=names(delta)[delta!=0],semitones=unname(delta[delta!=0])),
      changed_sources=changed,changed_occurrences=occurrences,movement=movement,
      consonance=ev$consonance,status=status)
    if(varied_roots) {
      result$opening <- endpoints[1L]
      result$bank_ending <- ending
    }
    if(count_continuations && (opening_phase=='continuations' || !is.null(opening_targets)))
      continuation_found <<- continuation_found+1L
    if(is.null(collect)) {
      results[[length(results)+1L]] <<- result
      if(!is.null(save_partial) && saved_count==0L) snapshot(proc.time()[3L])
    } else collect(result)
  }
  # Muunnokset muodostetaan laiskasti kerran kutakin aanipaikkaa varten.
  grid <- if(is.null(checkpoint)) expand.grid(p=transpositions,d=delays,a=factors,f=forms,
    t=theme_order,KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE) else checkpoint$grid
  # Pysaytettava haku kokeilee ensin alkuperaisia, lahella olevia muunnoksia.
  if(is.null(checkpoint) && isTRUE(o$stop_after_results)) grid <- grid[with(grid,
    order(match(f,c('O','I','R','RI')),abs(log(a)),d,abs(p))),,drop=FALSE]
  if(is.null(checkpoint) && isTRUE(random_pair_order) && nrow(grid)>1L)
    grid <- grid[sample.int(nrow(grid)),,drop=FALSE]
  # Position-independent transformation IDs preserve slots across shuffled
  # grids and focused searches with a different set of opening roots.
  theme_stride <- as.double(length(themes))
  form_stride <- theme_stride*length(forms)
  factor_stride <- form_stride*length(factors)
  template_ids <- with(grid,t+theme_stride*(match(f,forms)-1L)+
    form_stride*(match(a,factors)-1L)+factor_stride*(match(d,delays)-1L))
  template_keys <- as.character(match(template_ids,unique(template_ids)))
  if(!is.null(evaluations)) {
    variant_stride <- factor_stride*length(delays)
    variant_domain <- variant_stride*length(transpositions)
    shared_variants <- template_ids+variant_stride*(match(grid$p,transpositions)-1L)
    shared_roots <- with(root_grid,t+theme_stride*(match(f,forms)-1L)+form_stride*(match(a,factors)-1L))
    shared_meters <- evaluations$meter_ids[root_grid$t]
    shared_pair_stride <- variant_domain+factor_stride
    compact_shared_pairs <- (max(evaluations$meter_ids)*16+16)*shared_pair_stride*
      variant_domain<=.Machine$integer.max
  }
  # Inversion and transposition change pitches only.
  clock_ids <- with(grid,t+theme_stride*((f %in% c('R','RI'))+
    2*((match(a,factors)-1L)+length(factors)*(match(d,delays)-1L))))
  timing_classes <- unique(clock_ids)
  timing_ids <- match(clock_ids,timing_classes)
  timing_keys <- as.character(timing_ids)
  timing_stride <- as.double(length(timing_classes))
  cache_pair_timing <- (timing_stride+nrow(root_grid)+1)*timing_stride<=.Machine$integer.max
  pair_timelines <- new.env(hash=TRUE,parent=emptyenv())
  pair_timing_hits <- 0L
  min_pair_notes_enabled <- isTRUE(o$min_pair_notes>0L)
  prune_timing_classes <- isTRUE(o$timing_class_pruning) && o$min_overlap>0
  if(prune_timing_classes || !is.null(continuation_path)) {
    representatives <- match(timing_classes,clock_ids)
    class_grid <- grid[representatives,,drop=FALSE]
    forward_starts <- vapply(themes,function(t) min(t$notes$onset),numeric(1))
    reverse_starts <- vapply(themes,function(t) min(t$span-t$notes$onset-t$notes$duration),numeric(1))
    class_starts <- with(class_grid,ifelse(f %in% c('R','RI'),reverse_starts[t],forward_starts[t])*a+d)
  }
  if(prune_timing_classes) {
    class_ends <- vapply(seq_len(nrow(class_grid)),function(k) {
      theme <- themes[[class_grid$t[k]]]
      on <- theme$notes$onset
      duration <- theme$notes$duration
      if(class_grid$f[k] %in% c('R','RI')) on <- theme$span-on-duration
      max(on*class_grid$a[k]+class_grid$d[k]+duration*class_grid$a[k])
    },numeric(1))
    run_lengths <- rle(timing_ids)$lengths
    timing_run_end <- rep(cumsum(run_lengths),run_lengths)
  }
  geometry <- new.env(hash=TRUE,parent=emptyenv())
  templates <- new.env(hash=TRUE,parent=emptyenv())
  variants <- if(is.null(checkpoint)) replicate(o$voices,
    new.env(hash=TRUE,parent=emptyenv()),simplify=FALSE) else checkpoint$variants
  # Separate roots retain their own metric rules. Sparse buckets avoid
  # allocating a variant-by-variant matrix for every pair of voice positions.
  pair_stride <- as.double(nrow(grid))
  compact_keys <- pair_stride*(pair_stride+1)<=.Machine$integer.max
  pairs_per_root <- choose(o$voices,2)
  pair_slots <- outer(seq_len(o$voices),seq_len(o$voices),function(left,right)
    (right-1L)*(right-2L)/2L+left)
  pairs <- if(is.null(checkpoint)) replicate(nrow(root_grid)*pairs_per_root,
    new.env(hash=TRUE,parent=emptyenv()),simplify=FALSE) else checkpoint$pairs
  onset_harmony <- !is.null(o$onset_classes)
  anchor_pairs <- !identical(o$anchor_pairs,FALSE) && o$voices==4L &&
    (o$mode=='counterpoint' || onset_harmony) && !o$repair
  anchor_index <- if(!anchor_pairs) NULL else if(!is.null(checkpoint$anchor_index))
    checkpoint$anchor_index else replicate(nrow(root_grid),
      new.env(hash=TRUE,parent=emptyenv()),simplify=FALSE)
  variant_keys <- as.character(seq_len(nrow(grid)))
  anchor_stride <- pair_stride+1
  compact_anchor_keys <- anchor_stride*o$voices^2-1<=.Machine$integer.max
  range_keys <- if(anchor_pairs) do.call(rbind,o$ranges)
  same_ranges <- if(anchor_pairs) vapply(seq_len(o$voices),function(v)
    which(range_keys[,1L]==range_keys[v,1L] & range_keys[,2L]==range_keys[v,2L])[1L],
    integer(1))
  anchors_indexed <- anchors_pruned <- anchor_hits <- 0L
  variant_hits <- pair_hits <- temporal_rejects <- 0L
  timing_hits <- timing_checks <- timing_class_skipped <- 0L
  reason_names <- c('same_motion','same_theme','doubling','range','overlap','parallel','crossing','leap','harmony_limit','sonority','set','cluster_3_1','chromatic_step','other')
  if(isTRUE(o$min_pair_notes>0L)) reason_names <- c('pair_note_overlap',reason_names)
  if(!is.null(continuation_path))
    reason_names <- c('chain_voice_busy','chain_boundary_leap',reason_names)
  rejected <- array(0L,dim=c(nrow(root_grid),o$voices,length(reason_names)),
    dimnames=list(root_names,seq_len(o$voices),reason_names))
  rejected <- previous('rejected',rejected)
  examples <- previous('examples',list())
  example_counts <- matrix(0L,nrow=o$voices,ncol=length(reason_names),
    dimnames=list(NULL,reason_names))
  example_counts <- previous('example_counts',example_counts)
  reject <- function(reason,id,voice,error=NULL,detail=NULL) {
    code <- match(reason,reason_names,nomatch=length(reason_names))
    rejected[current_theme,voice,code] <<- rejected[current_theme,voice,code]+1L
    if(!keep_examples || example_counts[voice,code]>=2L) return(invisible(NULL))
    g <- grid[id,]
    examples[[length(examples)+1L]] <<- data.frame(theme=root_names[current_theme],
      reason=reason_names[code],voice=voice,form=g$f,factor=g$a,delay=g$d,transposition=g$p,
      time=if(is.null(error) || !nrow(error)) NA_real_ else error$start[1],
      voices=if(is.null(error) || !nrow(error)) '' else error$voices[1],
      detail=if(!is.null(detail)) detail else if(is.null(error) || !nrow(error)) '' else error$detail[1])
    example_counts[voice,code] <<- example_counts[voice,code]+1L
    invisible(NULL)
  }
  roots_visited <- previous('roots_visited',integer())
  stopped_results <- FALSE
  result_goal <- o$max_results + if(durable_checkpoint) length(checkpoint$results) else 0L
  enough <- function() if(is.null(stop_collect))
    isTRUE(o$stop_after_results) && length(results)>=result_goal else stop_collect()
  get_variant <- function(id,voice) {
    bucket <- variants[[voice]]
    key <- variant_keys[id]
    cached <- bucket[[key]]
    if(!is.null(cached)) {
      variant_hits <<- variant_hits+1L
      return(cached)
    }
    template_key <- template_keys[id]
    template <- templates[[template_key]]
    if(is.null(template)) {
      notes <- .variation(themes[[grid$t[id]]],grid$f[id],grid$a[id],grid$d[id])
      template <- list(notes=notes,shape=as.double(notes$pitch)-notes$pitch[1L],limits=range(notes$pitch))
      templates[[template_key]] <- template
    }
    x <- template$notes
    shift <- grid$p[id]
    x$base <- x$pitch <- x$pitch+shift
    # Match the type used by .variation, including when the root uses integer voices.
    x$voice <- voice
    variant <- list(notes=x,shape=template$shape,limits=template$limits+shift)
    bucket[[key]] <- variant
    variant
  }
  # Pino sailyttaa tahanastisten aanten yhteiset soivat jaksot.
  intersect_playing <- function(on,off,other_on,other_off) {
    ts <- sort(unique(c(on,off,other_on,other_off)))
    active <- findInterval(ts,on)-findInterval(ts,off)+
      findInterval(ts,other_on)-findInterval(ts,other_off)==2L
    list(on=ts[active & !c(FALSE,head(active,-1L))],
         off=ts[!active & c(FALSE,head(active,-1L))])
  }
  overlap_for <- function(frame,x,key) {
    cached <- frame$timing[[key]]
    if(!is.null(cached)) {
      timing_hits <<- timing_hits+1L
      return(cached)
    }
    clock <- geometry[[key]]
    if(is.null(clock)) {
      off <- x$onset+x$duration
      clock <- list(on=x$onset,off=off,end=max(off))
      geometry[[key]] <- clock
    }
    upper <- if(length(frame$on)) max(0,min(frame$off[length(frame$off)],clock$end)-
      max(frame$on[1L],clock$on[1L])) else 0
    playing <- FALSE
    if(upper+1e-8>=o$min_overlap) {
      timing_checks <<- timing_checks+1L
      intersection <- intersect_playing(frame$on,frame$off,clock$on,clock$off)
      if(sum(intersection$off-intersection$on)+1e-8>=o$min_overlap) playing <- intersection
    }
    frame$timing[[key]] <- playing
    playing
  }
  # Each fixed melodic variant has sparse rows for the possible voice roles.
  # Within one root meter, positions with identical ranges impose the same
  # pair rules. Keep the left/right order because crossing is directional.
  anchor_rows_for <- function(root,ids) {
    voice <- length(ids)+1L
    index <- anchor_index[[root]]
    lapply(seq_along(ids),function(v) {
      key <- if(compact_anchor_keys) {
        role <- (same_ranges[v]-1L)*o$voices+same_ranges[voice]-1L
        as.character(as.integer(role*anchor_stride+ids[v]))
      } else paste(same_ranges[v],same_ranges[voice],ids[v],sep='/')
      row <- index[[key]]
      if(is.null(row)) {
        row <- new.env(hash=TRUE,parent=emptyenv())
        index[[key]] <- row
      }
      row
    })
  }
  pair_example <- function(score,lv,rv) {
    e <- attr(score,'example')
    if(is.null(e) || (is.data.frame(e) && !nrow(e))) return(.empty_errors)
    original <- attr(score,'positions')
    if(!is.null(original) && !identical(original,c(lv,rv))) {
      labels <- as.character(c(lv,rv))
      e$voices <- vapply(strsplit(e$voices,',',fixed=TRUE),function(v)
        paste(labels[match(v,as.character(original))],collapse=','),character(1))
    }
    data.frame(type=e$type,start=e$start,end=e$end,voices=e$voices,
      notes=paste(e$notes,collapse=','),detail=e$detail)
  }
  pair_score <- function(left,right,left_id,right_id,lv,rv,root,row=NULL) {
    if(is.null(row)) {
      bucket <- pairs[[(root-1L)*pairs_per_root+pair_slots[lv,rv]]]
      key <- if(compact_keys) as.character(as.integer(left_id*pair_stride+right_id)) else
        paste(left_id,right_id,sep='/')
      cached <- bucket[[key]]
      if(!is.null(cached)) {
        pair_hits <<- pair_hits+1L
        return(cached)
      }
    } else {
      bucket <- row
      key <- variant_keys[right_id]
    }
    if(!is.null(evaluations)) {
      left_key <- if(left_id==0L) variant_domain+shared_roots[root] else shared_variants[left_id]
      right_key <- shared_variants[right_id]
      shared_key <- if(compact_shared_pairs) {
        role <- (shared_meters[root]-1L)*16+(lv-1L)*4+rv-1L
        as.character(as.integer((role*shared_pair_stride+left_key-1)*variant_domain+right_key))
      } else paste(shared_meters[root],lv,rv,left_key,right_key,sep=':')
      shared_value <- evaluations$pairs[[shared_key]]
      if(!is.null(shared_value)) {
        evaluations$pair_hits <- evaluations$pair_hits+1L
        bucket[[key]] <- shared_value
        return(shared_value)
      }
    }
    n <- list(onset=c(left$onset,right$onset),duration=c(left$duration,right$duration),
              pitch=c(left$pitch,right$pitch),voice=c(left$voice,right$voice))
    left_count <- length(left$onset)
    timing <- NULL
    if(cache_pair_timing) {
      # Use a bounded cache: the timing class pair is independent of pitch.
      # Root IDs use a separate range because each root has its own timing.
      left_timing <- if(left_id==0L) timing_stride+root else timing_ids[left_id]
      timing_key <- as.integer(left_timing*timing_stride+timing_ids[right_id])
      slot <- as.character(timing_key%%4096L)
      entry <- pair_timelines[[slot]]
      if(!is.null(entry) && entry$key==timing_key) {
        timing <- entry$timing
        pair_timing_hits <<- pair_timing_hits+1L
      } else {
        timing <- .pair_timeline(n$onset,n$onset+n$duration,left_count,
          count_overlap=min_pair_notes_enabled)
        pair_timelines[[slot]] <- list(key=timing_key,timing=timing)
      }
    }
    e <- .evaluate(n,o,pair_only=TRUE,left_count=left_count,hard_only=onset_harmony && lv!=1L,
      compact_error=TRUE,pair_timing=timing)
    value <- c(hard=e$hard,harmony=e$harmony)
    attr(value,'reason') <- if(e$hard>0) e$example$type else 'harmony_limit'
    attr(value,'example') <- e$example
    if(!is.null(row)) {
      attr(value,'positions') <- c(lv,rv)
      anchors_indexed <<- anchors_indexed+1L
    }
    if(!is.null(evaluations) && length(evaluations$pairs)<100000L) {
      # Positions are needed if a local anchor bucket reuses this score.
      attr(value,'positions') <- c(lv,rv)
      evaluations$pairs[[shared_key]] <- value
    }
    bucket[[key]] <- value
    value
  }
  rotate_pairs <- !identical(o$rotate_pairs,FALSE) && o$voices==4L &&
    (o$mode=='counterpoint' || onset_harmony) && !o$repair
  pair_quantum <- 64L
  pair_queue_limit <- 32L
  pair_resumed <- 0L
  pair_task <- function(stack,turns) {
    pair <- stack[[1L]]
    list(stack=stack,turns=turns,harmony=pair$harmony,overlap=sum(pair$off-pair$on))
  }
  enqueue_survey_pair <- function(state,task) {
    state$survey_tail <- state$survey_tail+1L
    state$survey_queue[[as.character(state$survey_tail)]] <- task
    state
  }
  schedule_survey_pair <- function(state) {
    if(length(state$stack)>1L) {
      state <- enqueue_survey_pair(state,pair_task(state$stack[-1L],state$pair_turns))
      state$stack <- state$stack[1L]
    }
    if(state$survey_head<=state$survey_tail) {
      key <- as.character(state$survey_head)
      task <- state$survey_queue[[key]]
      rm(list=key,envir=state$survey_queue)
      state$survey_head <- state$survey_head+1L
      state$stack <- c(state$stack,task$stack)
      state$pair_steps <- 0L
      state$pair_turns <- task$turns+1L
      if(task$turns>0L) pair_resumed <<- pair_resumed+1L
    }
    state
  }
  schedule_pair <- function(state) {
    if(survey_mode) return(schedule_survey_pair(state))
    if(length(state$stack)>1L) {
      state$pair_queue[[length(state$pair_queue)+1L]] <-
        pair_task(state$stack[-1L],state$pair_turns)
      state$stack <- state$stack[1L]
    }
    queue <- state$pair_queue
    ready <- length(queue)>0L && (state$discovery_steps>=pair_quantum ||
      length(queue)>=pair_queue_limit || state$stack[[1L]]$next_id>length(state$choices))
    if(ready) {
      # Give each pair a turn before revisiting it. Prefer the stronger pairs
      # among those with equally many previous turns.
      at <- order(vapply(queue,`[[`,integer(1),'turns'),
        vapply(queue,`[[`,numeric(1),'harmony'),
        -vapply(queue,`[[`,numeric(1),'overlap'))[1L]
      task <- queue[[at]]
      state$pair_queue <- queue[-at]
      state$stack <- c(state$stack,task$stack)
      state$discovery_steps <- 0L
      state$pair_steps <- 0L
      state$pair_turns <- task$turns+1L
      if(task$turns>0L) pair_resumed <<- pair_resumed+1L
    }
    state
  }
  # Each theme and paused pair retain their DFS stack and next variant index.
  roots <- if(!is.null(checkpoint)) checkpoint$roots else lapply(seq_len(nrow(root_grid)),function(root) {
    t <- root_grid$t[root]
    n <- .variation(themes[[t]],form=root_grid$f[root],factor=root_grid$a[root],voice=1)
    boundary <- if(!is.null(continuation_path) && !isTRUE(o$variable_chain_voices)) {
      exit <- continuation_path$exit
      voices <- setdiff(1:4,exit$voice[1L])
      list(offset=exit$onset[1L]-n$onset[1L],shift=exit$pitch[1L]-n$pitch[1L],
        ends=continuation_path$ends[voices],pitches=continuation_path$last_pitch[voices],
        parts=if(isTRUE(o$join_in_rests)) split(continuation_path$result$notes,
          continuation_path$result$notes$voice)[as.character(voices)])
    }
    list(stack=list(list(parts=list(n),shapes=list(as.double(n$pitch)-n$pitch[1L]),
      timed_orders=if(!is.null(boundary)) seq_len(nrow(.counterpoint_voice_orders)),
      playable_orders=if(!is.null(boundary)) seq_len(nrow(.counterpoint_voice_orders)),
      on=n$onset,off=n$onset+n$duration,ids=0L,next_id=1L,
      timing=new.env(hash=TRUE,parent=emptyenv()))),
      boundary=boundary,
      choices=if(o$mode=='canon') which(grid$t==t) else seq_len(nrow(grid)),
      pair_queue=list(),discovery_steps=0L,pair_steps=0L,pair_turns=0L,
      survey_queue=if(survey_mode) new.env(hash=TRUE,parent=emptyenv()),
      survey_head=1L,survey_tail=0L)
  })
  build_settings <- function(root,ids) {
    g <- grid[ids,,drop=FALSE]
    settings <- data.frame(voice=as.numeric(seq_len(length(ids)+1L)),theme=theme_names[c(root_grid$t[root],g$t)],
      form=c(root_grid$f[root],g$f),factor=c(root_grid$a[root],g$a),delay=c(0,g$d),transposition=c(0,g$p))
    if(varied_roots) settings$variant <- with(settings,.variant_label(theme,form,factor))
    settings
  }
  now <- started
  while(now<scan_deadline && !cancel()) {
    active_roots <- which(vapply(roots,function(x) length(x$stack)>0,logical(1)))
    if(!length(active_roots)) break
    if(surveying && pair_tested>=pair_total) {
      # Sort each completed queue once. Further turns go to the back.
      for(root in seq_along(roots)) {
        state <- roots[[root]]
        if(state$survey_tail>1L) {
          keys <- as.character(seq_len(state$survey_tail))
          tasks <- mget(keys,state$survey_queue,inherits=FALSE)
          priority <- order(vapply(tasks,`[[`,numeric(1),'harmony'),
            -vapply(tasks,`[[`,numeric(1),'overlap'))
          list2env(setNames(tasks[priority],keys),envir=state$survey_queue)
        }
      }
      continuation_started <- proc.time()[3]
      survey_seconds <- unname(continuation_started-started)
      deadline <- scan_deadline <- continuation_started+o$seconds
      surveying <- FALSE
      search_voice <- 3L
      emit_progress('scan',TRUE,now=continuation_started)
    }
    if(tested>=candidate_limit || enough()) break
    root_order <- active_roots
    phase_deadline <- scan_deadline
    phase <- 'all'
    if(focused_roots) {
      active_seeds <- intersect(seed_roots,active_roots)
      active_targets <- setdiff(active_roots[target_roots[active_roots]],seed_roots)
      if(now<seed_until && length(active_seeds)) {
        root_order <- active_seeds
        phase_deadline <- seed_until
        phase <- 'originals'
      } else if(now<focus_until && length(active_targets)) {
        root_order <- active_targets
        phase_deadline <- focus_until
        phase <- 'continuations'
      } else if(now<focus_until) {
        root_order <- union(active_seeds,active_roots)
        phase_deadline <- focus_until
      }
    } else if(balanced_roots) phase <- 'balanced'
    if(focused_roots || balanced_roots) {
      if(!length(opening_phases) || phase!=opening_phase) {
        opening_phase <- phase
        opening_phases <- c(opening_phases,phase)
        emit_progress('scan',TRUE,now=now)
      }
    }
    if(resumed_root>0L) {
      root_order <- c(root_order[root_order>=resumed_root],root_order[root_order<resumed_root])
      resumed_root <- 0L
    }
    for(root in root_order) {
      now <- proc.time()[3]
      if(now>=phase_deadline || tested>=candidate_limit || enough() || cancel()) break
      if(!length(roots[[root]]$stack)) next
      current_theme <- root
      first_visit <- !root %in% roots_visited
      roots_visited <- union(roots_visited,root)
      if(first_visit) {
        search_voice <- 2L
        emit_progress('scan',TRUE,now=now)
      }
      boundary <- roots[[root]]$boundary
      root_theme <- root_grid$t[root]
      o$meter <- themes[[root_theme]]$measures
      slice_end <- min(phase_deadline,now+0.10)
      steps <- 0L
      step_limit <- if(balanced_roots && first_visit) 16L else 100L
      while(length(roots[[root]]$stack) && steps<step_limit && tested<candidate_limit && !enough()) {
        if(surveying && roots[[root]]$stack[[1L]]$next_id>length(roots[[root]]$choices)) break
        if(steps%%16L==0L) {
          if(steps>0L) now <- proc.time()[3]
          if(now>=slice_end || cancel()) break
          emit_progress('scan',now=now)
        }
        depth <- length(roots[[root]]$stack)
        queued_pairs <- if(survey_mode) roots[[root]]$survey_head<=roots[[root]]$survey_tail else
          length(roots[[root]]$pair_queue)>0L
        if(rotate_pairs && !surveying && ((depth==1L && queued_pairs) ||
            (depth>1L && roots[[root]]$pair_steps>=pair_quantum))) {
          roots[[root]] <- schedule_pair(roots[[root]])
          depth <- length(roots[[root]]$stack)
        }
        frame <- roots[[root]]$stack[[depth]]
        ids <- roots[[root]]$choices
        if(frame$next_id>length(ids)) {
          roots[[root]]$stack <- roots[[root]]$stack[-depth]
          next
        }
        id <- ids[frame$next_id]
        roots[[root]]$stack[[depth]]$next_id <- frame$next_id+1L
        steps <- steps+1L; expanded <- expanded+1L
        if(rotate_pairs) {
          if(depth==1L) roots[[root]]$discovery_steps <- roots[[root]]$discovery_steps+1L
          else roots[[root]]$pair_steps <- roots[[root]]$pair_steps+1L
        }
        voice <- length(frame$ids)+1L
        if(track_pairs) {
          search_voice <- voice
          if(voice==2L) pair_tested <- pair_tested+1L
        }
        if(isTRUE(o$distinct_themes) && grid$t[id] %in% c(root_theme,grid$t[frame$ids[-1L]])) {
          reject('same_theme',id,voice)
          next
        }
        if(prune_timing_classes) {
          timing_class <- timing_ids[id]
          upper <- if(length(frame$on)) max(0,
            min(frame$off[length(frame$off)],class_ends[timing_class])-
              max(frame$on[1L],class_starts[timing_class])) else 0
          if(upper+1e-8<o$min_overlap) {
            # Count each skipped row, keeping the normal polling and pair turn boundaries.
            extra <- min(timing_run_end[id]-id,length(ids)-frame$next_id,
              step_limit-steps,(16L-steps%%16L)%%16L)
            if(rotate_pairs && depth>1L)
              extra <- min(extra,max(0L,pair_quantum-roots[[root]]$pair_steps))
            if(extra>0L) {
              roots[[root]]$stack[[depth]]$next_id <- frame$next_id+1L+extra
              steps <- steps+extra
              expanded <- expanded+extra
              timing_class_skipped <- timing_class_skipped+extra
              if(track_pairs && voice==2L) pair_tested <- pair_tested+extra
              if(rotate_pairs) {
                if(depth==1L) roots[[root]]$discovery_steps <- roots[[root]]$discovery_steps+extra
                else roots[[root]]$pair_steps <- roots[[root]]$pair_steps+extra
              }
            }
            temporal_rejects <- temporal_rejects+1L+extra
            for(uid in seq.int(id,id+min(extra,1L))) reject('overlap',uid,voice)
            if(extra>1L) {
              code <- match('overlap',reason_names)
              rejected[current_theme,voice,code] <- rejected[current_theme,voice,code]+extra-1L
            }
            next
          }
        }
        known <- NULL
        if(anchor_pairs) {
          if(is.null(frame$anchor_rows)) {
            frame$anchor_rows <- anchor_rows_for(root,frame$ids)
            roots[[root]]$stack[[depth]]$anchor_rows <- frame$anchor_rows
          }
          # Intersect the known compatible domains. Unknown entries remain
          # eligible and are evaluated only after the geometric checks.
          key <- variant_keys[id]
          known <- lapply(frame$anchor_rows,function(row) row[[key]])
          known_harmony <- if(depth>1L) frame$harmony else 0
          for(v in seq_along(known)) {
            e <- known[[v]]
            if(is.null(e)) next
            anchor_hits <- anchor_hits+1L
            if(!onset_harmony) known_harmony <- known_harmony+e['harmony']
            failed_pair <- if(onset_harmony) v==1L && e['harmony']>o$max_harmony_errors
              else known_harmony>o$max_harmony_errors
            if(e['hard']>0 || failed_pair) break
          }
          if(!is.null(e) && (e['hard']>0 || failed_pair)) {
            anchors_pruned <- anchors_pruned+1L
            reject(if(e['hard']>0) attr(e,'reason') else 'harmony_limit',
              id,voice,pair_example(e,v,voice))
            next
          }
        }
        timed_orders <- playable_orders <- NULL
        if(!is.null(boundary) && is.null(boundary$parts)) {
          # Check the earliest entrance of the timing class before building notes.
          destinations <- .counterpoint_voice_orders[,voice-1L]
          fits <- class_starts[timing_ids[id]]+boundary$offset>=boundary$ends[destinations]-1e-8
          timed_orders <- frame$timed_orders[fits[frame$timed_orders]]
          if(!length(timed_orders)) {reject('chain_voice_busy',id,voice);next}
        }
        variant <- get_variant(id,voice)
        x <- variant$notes
        if(!is.null(boundary)) {
          # Pitch repair can change the entrance and the bridge transposition.
          if(is.null(boundary$parts)) {
            playable <- fits
            if(!o$repair) playable <- playable &
              abs(x$pitch[1L]+boundary$shift-boundary$pitches[destinations])<=o$max_leap
          } else {
            destinations <- .counterpoint_voice_orders[,voice-1L]
            placed <- x
            placed$onset <- placed$onset+boundary$offset
            placed$pitch <- placed$pitch+boundary$shift
            gaps <- vapply(boundary$parts,.counterpoint_gap_fit,numeric(2),incoming=placed)
            fits <- !is.na(gaps[1L,destinations])
            timed_orders <- frame$timed_orders[fits[frame$timed_orders]]
            if(!length(timed_orders)) {reject('chain_voice_busy',id,voice);next}
            playable <- fits & (o$repair | gaps[1L,destinations]<=o$max_leap)
          }
          playable_orders <- frame$playable_orders[playable[frame$playable_orders]]
          if(!length(playable_orders)) {reject('chain_boundary_leap',id,voice);next}
        }
        # A constant pitch offset requires the same relative pitch sequence.
        # Keep the exact timing check and the original rejection priority.
        doubled <- repeated_motion <- FALSE
        for(v in seq_along(frame$shapes)) {
          if(!identical(frame$shapes[[v]],variant$shape)) next
          part <- frame$parts[[v]]
          octave <- (part$pitch[1L]-x$pitch[1L])%%12L==0L
          if((octave && doubled) || (!octave && !forbid_motion)) next
          if(octave) doubled <- .same_octave_voice(part,x)
          else if(.parallel_theme(part,x)) {
            repeated_motion <- TRUE
            break
          }
        }
        if(repeated_motion) {reject('same_motion',id,voice);next}
        if(doubled) {reject('doubling',id,voice);next}
        if(!o$repair && (variant$limits[1L]<o$ranges[[voice]][1L] ||
                        variant$limits[2L]>o$ranges[[voice]][2L])) {reject('range',id,voice);next}
        playing <- overlap_for(frame,x,timing_keys[id])
        # Lisattava aani voi vain vahentaa kaikkien aanten yhteista soivaa aikaa.
        if(identical(playing,FALSE)) {
          temporal_rejects <- temporal_rejects+1L;reject('overlap',id,voice);next
        }
        # With repair enabled, regular pair evaluation may be bypassed.
        # Changing pitches cannot fix a failed timing requirement.
        if(o$repair && min_pair_notes_enabled) {
          enough_notes <- function(part) {
            counts <- .pair_overlap_note_counts(part$onset,part$onset+part$duration,
              x$onset,x$onset+x$duration)
            all(counts>=o$min_pair_notes)
          }
          if(!all(vapply(frame$parts,enough_notes,logical(1)))) {
            reject('pair_note_overlap',id,voice)
            next
          }
        }
        if(!o$repair || onset_harmony) {
          harmony <- 0L; bad <- FALSE
          pair_voices <- if(o$repair) 1L else seq_len(voice-1L)
          for(v in pair_voices) {
            e <- known[[v]]
            if(is.null(e)) e <- pair_score(frame$parts[[v]],x,frame$ids[v],id,v,voice,root,
              frame$anchor_rows[[v]])
            if(!onset_harmony || v==1L) harmony <- harmony+e['harmony']
            if(e['hard']>0 || harmony>o$max_harmony_errors) { bad <- TRUE; break }
          }
          if(bad) {reject(if(e['hard']>0) attr(e,'reason') else 'harmony_limit',id,voice,pair_example(e,v,voice));next}
          # Vanhojen aaniparien virheetkin kuluttavat yhteista virhebudjettia.
          total_harmony <- if(onset_harmony) {
            if(depth==1L) harmony else frame$harmony
          } else (if(is.null(frame$harmony)) 0 else frame$harmony)+harmony
          if(total_harmony>o$max_harmony_errors) {
            reject('harmony_limit',id,voice,detail=paste0(
              'Ääniparien harmoniavirheitä yhteensä ',total_harmony,' / ',o$max_harmony_errors))
            next
          }
        } else total_harmony <- 0
        if(voice==o$voices) {
          tested <- tested+1L
          # Lopullinen tarkistus on aina sama kaikissa hakutavoissa.
          parts <- c(frame$parts,list(x))
          ev <- NULL
          if(!is.null(evaluations)) {
            shared_key <- paste(c(shared_meters[root],shared_roots[root],
              shared_variants[c(frame$ids[-1L],id)]),collapse=':')
            ev <- evaluations$quartets[[shared_key]]
          }
          if(is.null(ev)) {
            notes <- list(onset=unlist(lapply(parts,`[[`,'onset'),use.names=FALSE),
              duration=unlist(lapply(parts,`[[`,'duration'),use.names=FALSE),
              pitch=unlist(lapply(parts,`[[`,'pitch'),use.names=FALSE),
              voice=unlist(lapply(parts,`[[`,'voice'),use.names=FALSE))
            ev <- kaanon_evaluate(notes,o)
            if(!is.null(evaluations) && length(evaluations$quartets)<20000L)
              evaluations$quartets[[shared_key]] <- ev
          } else evaluations$quartet_hits <- evaluations$quartet_hits+1L
          if(ev$sonority_count<o$min_sonorities) {reject('sonority',id,voice);next}
          if(ev$valid) {
            add_result(do.call(rbind,parts),ev,numeric(),build_settings(root,c(frame$ids[-1L],id)),'unchanged',
              starts=if(varied_roots) vapply(parts,function(part) part$onset[1L],numeric(1)))
          } else if(o$repair) {
            pending[[length(pending)+1L]] <- list(notes=do.call(rbind,parts),evaluation=ev,
              settings=build_settings(root,c(frame$ids[-1L],id)),meter=o$meter,resume=NULL)
          } else {
            hard_rows <- which(!ev$errors$type %in% c('harmony','set','onset_set'))
            harmony_rows <- which(ev$errors$type=='harmony')
            set_rows <- which(ev$errors$type %in% c('set','onset_set'))
            if(length(hard_rows)) {
              row <- hard_rows[1L]; reason <- ev$errors$type[row]
            } else if(length(harmony_rows)>o$max_harmony_errors) {
              row <- harmony_rows[1L]; reason <- 'harmony_limit'
            } else if(length(set_rows)) {
              row <- set_rows[1L]; reason <- 'set'
            } else {
              row <- integer(); reason <- 'other'
            }
            reject(reason,id,voice,ev$errors[row,,drop=FALSE])
          }
        } else {
          if(track_pairs && voice==2L) pair_accepted <- pair_accepted+1L
          next_frame <- list(parts=c(frame$parts,list(x)),shapes=c(frame$shapes,list(variant$shape)),
            timed_orders=timed_orders,playable_orders=playable_orders,
            on=playing$on,off=playing$off,
            ids=c(frame$ids,id),next_id=1L,harmony=total_harmony,
            timing=new.env(hash=TRUE,parent=emptyenv()))
          if(surveying && depth==1L) {
            roots[[root]] <- enqueue_survey_pair(roots[[root]],pair_task(list(next_frame),0L))
          } else if(rotate_pairs && depth==1L) {
            queue <- roots[[root]]$pair_queue
            queue[[length(queue)+1L]] <- pair_task(list(next_frame),0L)
            roots[[root]]$pair_queue <- queue
          } else roots[[root]]$stack[[depth+1L]] <- next_frame
        }
      }
    }
  }
  stopped_results <- enough()
  scan_root <- if(current_theme>0L) current_theme else previous('root')
  exhausted <- !any(vapply(roots,function(x) length(x$stack)>0,logical(1)))
  # Korjaa ehdokkaita vuorotellen. Vaikea ensimmainen ehdokas ei saa koko aikabudjettia.
  if(length(pending) && !enough() && !cancel()) {
    emit_progress('repair',TRUE)
    rank <- do.call(rbind,lapply(pending,function(x) c(x$evaluation$hard,x$evaluation$harmony)))
    pending <- pending[do.call(order,as.data.frame(rank))]
    active <- which(!vapply(pending,function(x) isTRUE(x$done),logical(1)))
    while(length(active) && proc.time()[3]<deadline && !enough() && !cancel()) {
      next_round <- integer()
      for(i in active) {
        if(proc.time()[3]>=deadline || enough() || cancel()) break
        candidate <- pending[[i]]
      current_theme <- match(if(varied_roots) candidate$settings$variant[1L] else
        candidate$settings$theme[1L],root_names)
        emit_progress('repair')
        if(is.null(candidate$resume)) repair_attempted <- repair_attempted+1L
        repair_options <- o; repair_options$meter <- candidate$meter
        rr <- .repair(candidate$notes,repair_options,min(deadline,proc.time()[3]+0.15),
                      resume=candidate$resume,batch_nodes=10L,initial=candidate$evaluation)
        pending[[i]]$resume <- rr$resume
        if(rr$evaluation$valid) {
          add_result(rr$notes,rr$evaluation,rr$delta,candidate$settings,rr$status)
          pending[[i]]$done <- TRUE
        } else if(rr$status=='repair_limit' && rr$nodes<o$repair_nodes) {
          next_round <- c(next_round,i)
        } else pending[[i]]$done <- TRUE
      }
      active <- next_round
    }
  }
  repair_limited <- sum(!vapply(pending,function(x) isTRUE(x$done),logical(1)))
  stopped_results <- enough()
  stopped_user <- cancel()
  emit_progress('ranking',TRUE)
  found_total <- length(results)
  unchanged_found <- sum(vapply(results,function(x) x$status=='unchanged',logical(1)))
  elapsed <- unname(prior_elapsed+proc.time()[3]-started)
  next_checkpoint <- if(keep_checkpoint && (!exhausted || repair_limited>0L))
    list(roots=roots,grid=grid,variants=variants,pairs=pairs,anchor_index=anchor_index,
      pending=pending,results=results,seen=seen,survey_complete=survey_mode && !surveying,
      survey_seconds=survey_seconds,pair_tested=pair_tested,pair_accepted=pair_accepted,
      target_roots=target_roots,continuation_found=continuation_found)
  if(durable_checkpoint && !is.null(next_checkpoint)) {
    next_checkpoint$theme_order <- theme_order
    next_checkpoint$totals <- list(tested=tested,expanded=expanded,elapsed=elapsed,root=scan_root,
      repair_attempted=repair_attempted,pair_tested=pair_tested,pair_accepted=pair_accepted,
      opening_phases=opening_phases,roots_visited=roots_visited,rejected=rejected,
      examples=examples,example_counts=example_counts)
  }
  results <- ranked_results(results)
  emit_progress('done',TRUE)
  by_theme <- apply(rejected,c(1L,3L),sum)
  by_voice <- apply(rejected,c(2L,3L),sum)
  result <- structure(list(elapsed=elapsed,results=results,tested=tested,found_total=found_total,unchanged_found=unchanged_found,repair_limited=repair_limited,
    diagnostics=list(counts=colSums(by_theme),by_theme=by_theme,by_voice=by_voice,
      examples=if(length(examples)) do.call(rbind,examples) else data.frame(),
      termination=if(stopped_user) 'user_stop' else if(stopped_results) 'result_limit' else if(!exhausted && tested>=candidate_limit) 'candidate_limit' else
        if(!exhausted) 'scan_time_limit' else if(repair_limited>0) 'repair_limit' else 'complete',
      repair_pending=length(pending),repair_attempted=repair_attempted,repair_limited=repair_limited),
    stats=list(expanded=expanded,roots_visited=roots_visited,variant_cache_hits=variant_hits,
      opening_theme_order=theme_names[theme_order],
      visited_openings=if(balanced_roots) root_names[roots_visited],
      eligible_openings=if(balanced_roots) length(root_names),
      opening_phases=opening_phases,continuation_openings=root_names[target_roots],
      continuation_found=if(count_continuations) continuation_found,
      pair_cache_hits=pair_hits,temporal_rejects=temporal_rejects,
      pair_timing_cache_hits=pair_timing_hits,
      timing_cache_hits=timing_hits,timing_exact_checks=timing_checks,
      timing_class_skipped=timing_class_skipped,
      pair_rotation=rotate_pairs,pair_tested=pair_tested,pair_accepted=pair_accepted,pair_resumed=pair_resumed,
      pair_survey_complete=survey_mode && !surveying,pair_survey_seconds=survey_seconds,
      anchor_search=anchor_pairs,anchor_indexed=anchors_indexed,
      anchor_cache_hits=anchor_hits,anchor_pruned=anchors_pruned),
    status=if(stopped_user) 'user_stop' else if(stopped_results) 'result_limit' else if(exhausted && !o$repair) 'exhaustive' else if(exhausted && repair_limited==0) 'geometry_exhausted_heuristic_repair' else 'search_limit',
    repair_attempted=repair_attempted,options=o),class='kaanon_result')
  if(keep_checkpoint) attr(result,'checkpoint') <- next_checkpoint
  result
}

.counterpoint_voice_orders <- rbind(c(1L,2L,3L),c(1L,3L,2L),c(2L,1L,3L),
  c(2L,3L,1L),c(3L,1L,2L),c(3L,2L,1L))
.counterpoint_order_cells <- 3L*(.counterpoint_voice_orders-1L)+rep(1:3,each=nrow(.counterpoint_voice_orders))
.counterpoint_join_reasons <- c('shared_theme','no_extension','pitch_range','voice_busy',
  'boundary_leap','doubling','boundary_harmony','music_rules','time')

.counterpoint_piece <- function(result) {
  parts <- split(result$notes,result$notes$voice)
  starts <- vapply(parts,function(n) min(n$onset),numeric(1))
  last <- which(abs(starts-max(starts))<=1e-8)
  # A bridge must have a unique entrance and advance the chain in time.
  if(length(last)!=1L || starts[last]<=starts[1L]+1e-8 ||
     any(starts[-1L]<starts[1L]-1e-8)) return(NULL)
  ends <- vapply(parts,function(n) max(n$onset+n$duration),numeric(1))
  first_pitch <- vapply(parts,function(n) n$pitch[which.min(n$onset)],numeric(1))
  last_pitch <- vapply(parts,function(n) n$pitch[which.max(n$onset)],numeric(1))
  s <- result$settings
  variants <- with(s,.variant_label(theme,form,factor))
  result$settings$variant <- variants
  comparison_parts <- lapply(parts,function(n) n[c('onset','duration','pitch')])
  list(result=result,first=variants[1L],last=variants[last],first_theme=s$theme[1L],
    exit_voice=last,exit=parts[[last]],entry=parts[[1L]],comparison_parts=comparison_parts,
    first_on=starts[-1L],first_pitch=first_pitch[-1L],ends=ends,last_pitch=last_pitch,
    incoming=result$notes[result$notes$voice!=1L,,drop=FALSE],
    pitch_range=range(result$notes$pitch[result$notes$voice!=1L]),
    geometry=paste(c(sort(starts-starts[1L]),sort(ends[-last]-starts[last])),collapse='/'),
    end=max(ends))
}

# Return the maximum leap and total movement across the two segments.
# NA indicates overlapping sounding notes in a single voice.
.counterpoint_gap_fit <- function(old,incoming) {
  old <- old[order(old$onset),,drop=FALSE]
  last_start <- findInterval(incoming$onset+incoming$duration-1e-8,old$onset,left.open=TRUE)
  last_end <- c(-Inf,cummax(old$onset+old$duration))[last_start+1L]
  if(any(last_end>incoming$onset+1e-8)) return(c(NA_real_,NA_real_))
  previous <- c(rep(TRUE,nrow(old)),rep(FALSE,nrow(incoming)))
  rows <- order(c(old$onset,incoming$onset))
  across <- diff(as.integer(previous[rows]))!=0
  leaps <- abs(diff(c(old$pitch,incoming$pitch)[rows]))[across]
  c(max(c(0,leaps)),sum(leaps))
}

.join_counterpoint <- function(path,piece,options,deadline,reject=function(reason) NULL,
    cancel=.never_stop) {
  flexible <- isTRUE(options$variable_chain_voices)
  entry <- piece$entry; exit <- path$exit
  if(path$last!=piece$first || nrow(entry)!=nrow(exit)) return(reject('shared_theme'))
  offset <- exit$onset[1L]-entry$onset[1L]
  shift <- exit$pitch[1L]-entry$pitch[1L]
  if(any(abs(entry$onset+offset-exit$onset)>1e-8) ||
     any(abs(entry$duration-exit$duration)>1e-8) ||
     any(entry$pitch+shift!=exit$pitch)) return(reject('shared_theme'))
  if(!flexible && piece$end+offset<=path$end+1e-8) return(reject('no_extension'))
  if(piece$pitch_range[1L]+shift<0 || piece$pitch_range[2L]+shift>127) return(reject('pitch_range'))
  shared_voice <- exit$voice[1L]
  other_voices <- setdiff(1:4,shared_voice)
  previous <- path$result$notes
  last_end <- path$ends
  last_pitch <- path$last_pitch
  first_on <- piece$first_on+offset
  first_pitch <- piece$first_pitch+shift
  gap_join <- !flexible && isTRUE(options$join_in_rests)
  original <- piece$result$notes
  incoming <- piece$incoming
  # The standard path can reject before constructing the placed notes.
  if(!gap_join && !flexible) {
    time_fits <- first_on>=rep(last_end[other_voices],each=3L)-1e-8
    lifts <- abs(first_pitch-rep(last_pitch[other_voices],each=3L))
    movement <- lifts
  }
  if(flexible || gap_join || any(rowSums(matrix(time_fits[.counterpoint_order_cells],ncol=3L))==3L)) {
    incoming$onset <- incoming$onset+offset
    incoming$pitch <- incoming$pitch+shift
    incoming$base <- incoming$base+shift
  } else return(reject('voice_busy'))
  new_parts <- split(incoming[c('onset','duration','pitch')],incoming$voice)
  if(gap_join) {
    by_voice <- split(previous[c('onset','duration','pitch')],previous$voice)
    fits <- vapply(other_voices,function(v)
      vapply(new_parts,function(n) .counterpoint_gap_fit(by_voice[[as.character(v)]],n),
        numeric(2)),matrix(0,2L,3L))
    lifts <- as.vector(fits[1L,,])
    movement <- as.vector(fits[2L,,])
    time_fits <- !is.na(lifts)
    timed_orders <- rowSums(matrix(time_fits[.counterpoint_order_cells],ncol=3L))==3L
    if(!any(timed_orders)) return(reject('voice_busy'))
  }
  if(flexible) {
    available <- TRUE
  } else {
    compatible <- time_fits & (lifts<=options$max_leap)
    available <- rowSums(matrix(compatible[.counterpoint_order_cells],ncol=3L))==3L
    if(!any(available)) return(reject('boundary_leap'))
  }
  # The comparison uses time and pitch, independent of the destination voice.
  # Each accepted path retains its existing segments for subsequent joins.
  old_parts <- path$comparison_parts
  if(is.null(old_parts)) old_parts <- split(previous[c('onset','duration','pitch')],
    interaction(previous$segment,previous$voice,drop=TRUE))
  forbid_motion <- isTRUE(options$forbid_same_motion)
  duplicated_theme <- any(vapply(new_parts,function(n) any(vapply(old_parts,function(p)
    .same_octave_voice(p,n) || (forbid_motion && .parallel_theme(p,n)),
    logical(1))),logical(1)))
  if(duplicated_theme) return(reject('doubling'))
  next_ends <- vapply(new_parts,function(n) max(n$onset+n$duration),numeric(1))
  next_pitches <- piece$last_pitch[-1L]+shift
  paths <- list()
  placed <- NULL
  boundary_harmony_failed <- FALSE
  comparison_parts <- lapply(c(old_parts,new_parts),function(n) {
    if(is.unsorted(n$onset)) n[order(n$onset),,drop=FALSE] else n
  })
  for(i in which(available)) {
    if(proc.time()[3]>=deadline || cancel()) break
    map <- c(shared_voice,if(flexible) max(previous$voice)+1:3 else
      other_voices[.counterpoint_voice_orders[i,]])
    next_notes <- incoming
    next_notes$voice <- map[incoming$voice]
    next_notes$segment <- path$segments+1L
    n <- rbind(previous,next_notes)
    n <- n[order(n$voice,n$onset),,drop=FALSE]
    local <- options
    local$meter <- path$meter
    if(flexible) {
      local$voices <- max(n$voice)
      local$ranges <- c(options$ranges,rep(options$ranges[2:4],path$segments))
      local$overlap_voices <- 4L
      # Extra voices have no fixed relative register across the two quartets.
      local$forbid_crossing <- FALSE
      local$min_pair_notes <- 0L
    }
    local$max_harmony_errors <- options$max_harmony_errors*(path$segments+1L)
    local$max_onset_errors <- options$max_onset_errors*(path$segments+1L)
    evaluation <- .evaluate(n,local,
      boundary_rows=if(gap_join) n$segment==path$segments+1L)
    if(gap_join) {
      budget <- if(is.null(options$onset_classes)) options$max_harmony_errors else options$max_onset_errors
      if(evaluation$boundary_harmony>budget) {
        boundary_harmony_failed <- TRUE
        next
      }
    }
    if(!evaluation$valid) next
    if(!flexible) {
      # The incoming segment must satisfy its own budgets at the placed times.
      if(is.null(placed)) {
        placed <- original
        placed$onset <- placed$onset+offset
        placed$pitch <- placed$pitch+shift
      }
      placed$voice <- map[original$voice]
      local$max_harmony_errors <- options$max_harmony_errors
      local$max_onset_errors <- options$max_onset_errors
      if(!kaanon_evaluate(placed,local)$valid) next
      if(!is.null(local$onset_classes)) {
        valid_anchor <- all(vapply(map[-1L],function(v) {
          pair <- .evaluate(placed[placed$voice %in% c(shared_voice,v),],local,pair_only=TRUE)
          pair$hard==0L && pair$harmony<=local$max_harmony_errors
        },logical(1)))
        if(!valid_anchor) next
      }
    }
    settings <- piece$result$settings
    settings$voice <- map[settings$voice]
    settings$transposition <- settings$transposition+shift
    settings$segment <- path$segments+1L
    settings$segment_start <- exit$onset[1L]
    result <- path$result
    result$notes <- n
    result$settings <- rbind(result$settings,settings)
    result$evaluation <- evaluation
    result$consonance <- evaluation$consonance
    changed <- n[n$pitch!=n$base,,drop=FALSE]
    changed$semitones <- changed$pitch-changed$base
    change_source <- if(options$repair_mode=='free') paste(changed$voice,changed$source,sep='/',recycle0=TRUE)
      else changed$source
    result$changes <- unique(data.frame(source=change_source,semitones=changed$semitones))
    result$changed_sources <- length(unique(change_source))
    result$changed_occurrences <- nrow(changed)
    result$movement <- sum(abs(result$changes$semitones))
    result$boundary_movement <- path$result$boundary_movement+
      if(flexible) 0 else sum(movement[.counterpoint_order_cells[i,]])
    result$status <- 'joined'
    result$ending <- piece$last
    result$segment_count <- path$segments+1L
    result$segment_note_counts <- c(path$note_counts,nrow(original))
    ends <- last_end; ends[map[-1L]] <- next_ends
    pitches <- last_pitch; pitches[map[-1L]] <- next_pitches
    if(gap_join || flexible) {
      placed_parts <- split(n,n$voice)
      ends <- vapply(placed_parts,function(p) max(p$onset+p$duration),numeric(1))
      pitches <- vapply(placed_parts,function(p) tail(p$pitch,1L),numeric(1))
    }
    paths[[length(paths)+1L]] <- list(result=result,segments=result$segment_count,meter=path$meter,last=piece$last,
      exit=next_notes[next_notes$voice==map[piece$exit_voice],,drop=FALSE],end=max(path$end,piece$end+offset),
      ends=ends,last_pitch=pitches,note_counts=result$segment_note_counts,comparison_parts=comparison_parts)
  }
  if(length(paths)) paths else reject(if(proc.time()[3]>=deadline) 'time' else
    if(boundary_harmony_failed) 'boundary_harmony' else 'music_rules')
}

.counterpoint_seed <- function(p,meter) {
  r <- p$result
  r$notes$segment <- 1L
  r$settings$segment <- 1L
  r$settings$segment_start <- p$entry$onset[1L]
  r$kind <- 'counterpoint_chain'
  r$segment_count <- 1L
  r$boundary_movement <- 0
  list(result=r,segments=1L,last=p$last,exit=p$exit,end=p$end,
    meter=meter,
    ends=p$ends,last_pitch=p$last_pitch,note_counts=nrow(r$notes),comparison_parts=p$comparison_parts)
}

kaanon_counterpoint_chain <- function(themes,options=kaanon_options(voices=4,mode='counterpoint'),
    segments=4L,per_transition=24L,beam_width=max(60L,floor(options$max_results)),progress=NULL,
    bank=NULL,direction=c('any','increasing','decreasing'),cancel=.never_stop,workers=1L) {
  direction <- match.arg(direction)
  if(length(workers)!=1L || !is.numeric(workers) || !is.finite(workers) ||
     workers!=floor(workers) || workers<1L || workers>32L)
    stop('Liitoshaun prosessimäärän pitää olla kokonaisluku väliltä 1–32.')
  if(.Platform$OS.type=='windows') workers <- 1L
  if(options$voices!=4L || options$mode!='counterpoint')
    stop('Kontrapunktiketju tarvitsee neljän äänen kontrapunktihaun.')
  limits <- c(segments,per_transition,beam_width)
  if(any(lengths(list(segments,per_transition,beam_width))!=1L) ||
     any(!is.finite(limits) | limits!=floor(limits) | limits<1) || segments<2)
    stop('Tarvitaan vähintään kaksi jaksoa ja positiiviset kokonaislukuiset hakurajat.')
  if(!is.null(progress) && !is.function(progress)) stop('progress on funktio tai NULL.')
  if(!length(themes)) stop('Ei melodiateemoja.')
  theme_names <- vapply(themes,`[[`,character(1),'name')
  if(anyDuplicated(theme_names)) stop('Kontrapunktiketju tarvitsee yksilölliset teeman nimet.')
  started <- proc.time()[3]
  deadline <- started+options$seconds
  pools <- new.env(hash=TRUE,parent=emptyenv())
  transitions <- character()
  accepted <- 0L
  building_bank <- is.null(bank)
  singles <- list()
  trim_singles <- function(results) {
    ranked <- kaanon_rank(results,options$ranking)
    keys <- vapply(ranked,function(r) .solution_key(r$notes),character(1))
    head(ranked[!duplicated(keys)],options$max_results)
  }
  ranked_paths <- function(paths,cap=length(paths),bank_order=FALSE) {
    if(!length(paths)) return(paths)
    scores <- lapply(seq_along(paths),function(i) {
      r <- paths[[i]]$result
      r$path_index <- i
      if(bank_order) r$boundary_movement <- sum(abs(r$settings$transposition))
      r
    })
    ranked <- kaanon_rank(scores,options$ranking)
    paths[vapply(head(ranked,cap),`[[`,integer(1),'path_index')]
  }
  trim <- function(pool) {
    pool <- ranked_paths(pool,bank_order=TRUE)
    keys <- vapply(pool,function(p) paste(p$result$notes$pitch,collapse=','),character(1))
    settings <- vapply(pool,function(p) paste(as.matrix(p$result$settings),collapse='/'),character(1))
    pool <- pool[!duplicated(data.frame(keys,settings))]
    shape <- vapply(pool,function(p) paste(nrow(p$result$notes),p$exit_voice,p$result$settings$form[p$exit_voice],
      p$result$settings$factor[p$exit_voice],p$exit$pitch[1L],p$exit$onset[1L],sep='/'),character(1))
    geometry <- vapply(pool,`[[`,character(1),'geometry')
    # Keep both early and late entrances available. Pitch diversity alone
    # can fill the bank with equally good pieces whose voices are still busy.
    head(pool[order(duplicated(geometry),duplicated(paste(geometry,shape)))],per_transition)
  }
  collect <- function(result) {
    if(building_bank) {
      singles[[length(singles)+1L]] <<- result
      if(length(singles)>=2*options$max_results) singles <<- trim_singles(singles)
    }
    piece <- .counterpoint_piece(result)
    if(is.null(piece)) return(invisible(NULL))
    accepted <<- accepted+1L
    key <- paste(piece$first,piece$last,sep=' > ')
    pool <- pools[[key]]
    if(is.null(pool)) transitions <<- c(transitions,key)
    pool[[length(pool)+1L]] <- piece
    if(length(pool)>=2*per_transition) pool <- trim(pool)
    pools[[key]] <- pool
    invisible(NULL)
  }
  notify <- function(stage,p) {
    if(is.null(progress)) return(invisible(NULL))
    p$stage <- stage
    p$elapsed <- unname(proc.time()[3]-started)
    p$seconds <- options$seconds
    p$budget_fraction <- p$elapsed/options$seconds
    p$transitions <- length(transitions)
    progress(p)
  }
  bank_processed <- 0L
  bank_options <- options
  bank_options$seconds <- options$seconds*0.7
  bank_options$stop_after_results <- FALSE
  bank_options$survey_pairs_first <- FALSE
  if(is.null(bank)) {
    bank <- .generate(themes,bank_options,if(!is.null(progress)) function(p) {
      p$found <- accepted
      notify('counterpoint_bank',p)
    },collect=collect,opening_variants=TRUE,cancel=cancel,balanced_openings=TRUE)
  } else {
    if(bank$options$voices!=4L || bank$options$mode!='counterpoint')
      stop('Ratkaisupankin pitää sisältää neliäänisiä kontrapunkteja.')
    for(result in bank$results) {
      if(cancel()) break
      collect(result)
      bank_processed <- bank_processed+1L
    }
  }
  pieces <- lapply(transitions,function(key) trim(pools[[key]]))
  coverage <- data.frame(
    from=vapply(pieces,function(pool) pool[[1L]]$first,character(1)),
    to=vapply(pieces,function(pool) pool[[1L]]$last,character(1)),retained=lengths(pieces))
  # Seed in rounds so that every retained transition offers a starting point.
  pieces <- as.list(unlist(lapply(seq_len(max(c(0L,lengths(pieces)))),function(i)
    lapply(pieces[lengths(pieces)>=i],`[[`,i)),recursive=FALSE))
  outgoing <- split(pieces,vapply(pieces,`[[`,character(1),'first'))
  # A variant must have a continuation at each step, even before the
  # stricter rhythmic and harmonic checks. Stop when this upper bound is met.
  following <- lapply(outgoing,function(group) unique(vapply(group,`[[`,character(1),'last')))
  viable <- names(following)
  structural_max <- min(1L,length(viable))
  while(length(viable) && structural_max<segments) {
    next_viable <- viable[vapply(following[viable],function(ends) any(ends %in% viable),logical(1))]
    if(identical(next_viable,viable)) {
      structural_max <- segments
      break
    }
    if(!length(next_viable)) break
    structural_max <- structural_max+1L
    viable <- next_viable
  }
  paths <- lapply(pieces,function(p)
    .counterpoint_seed(p,themes[[match(p$first_theme,theme_names)]]$measures))
  longest <- min(1L,length(paths))
  linked <- checked <- 0L
  theme_matches <- direction_matches <- 0L
  join_rejections <- setNames(integer(length(.counterpoint_join_reasons)),.counterpoint_join_reasons)
  reject_join <- function(reason) {
    join_rejections[reason] <<- join_rejections[reason]+1L
    NULL
  }
  last_update <- started
  for(depth in if(structural_max>=2L) seq.int(2L,structural_max) else integer()) {
    now <- proc.time()[3]
    if(!length(paths) || now>=deadline || cancel()) break
    level_deadline <- now+(deadline-now)/(structural_max-depth+1L)
    extensions <- list()
    seen <- new.env(hash=TRUE,parent=emptyenv())
    notify('counterpoint_join',list(theme=0L,themes=length(themes),tested=bank$tested,
      found=length(paths),chain_segments=depth-1L,joins=checked))
    # Process one continuation from each starting path per round.
    choices <- lapply(paths,function(p) {
      choices <- outgoing[[p$last]]
      theme_matches <<- theme_matches+length(choices)
      if(direction=='any') return(choices)
      last_count <- tail(p$note_counts,1L)
      counts <- vapply(choices,function(piece) nrow(piece$result$notes),integer(1))
      choices[if(direction=='increasing') counts>last_count else counts<last_count]
    })
    remaining <- lengths(choices)
    direction_matches <- direction_matches+sum(remaining)
    while(any(remaining>0L) && proc.time()[3]<deadline && !cancel()) {
      active <- which(remaining>0L)
      buffered <- list()
      for(at in seq_along(active)) {
        i <- active[at]
        now <- proc.time()[3]
        if(now>=deadline || cancel() || (length(extensions) && now>=level_deadline)) break
        j <- length(choices[[i]])-remaining[i]+1L
        remaining[i] <- remaining[i]-1L
        checked <- checked+1L
        if(now-last_update>=0.2 && !is.null(progress)) {
          last_update <- now
          notify('counterpoint_join',list(theme=0L,themes=length(themes),tested=bank$tested,
            found=length(extensions),chain_segments=depth-1L,joins=checked))
        }
        if(workers==1L || (at==length(active) && !length(buffered))) {
          joined <- .join_counterpoint(paths[[i]],choices[[i]][[j]],options,deadline,reject_join,cancel)
        } else {
          if(!length(buffered)) {
            batch <- active[seq.int(at,min(length(active),at+2L*workers-1L))]
            candidates <- lengths(choices)[batch]-remaining[batch]+1L
            candidates[1L] <- j
            buffered <- parallel::mclapply(seq_along(batch),function(k) {
              reason <- NULL
              path_index <- batch[k]
              found <- .join_counterpoint(paths[[path_index]],choices[[path_index]][[candidates[k]]],
                options,deadline,function(label) {reason <<- label; NULL},cancel)
              list(joined=found,reason=reason)
            },mc.cores=min(workers,length(batch)),mc.set.seed=FALSE)
          }
          item <- buffered[[1L]]
          buffered <- buffered[-1L]
          if(is.null(item) || inherits(item,'try-error'))
            stop('Ketjun rinnakkainen liitostarkistus epäonnistui.')
          if(!is.null(item$reason)) reject_join(item$reason)
          joined <- item$joined
        }
        for(path in joined) {
          n <- path$result$notes
          key <- paste(path$result$settings$theme[1L],path$last,path$exit$voice[1L],path$exit$onset[1L],
            paste(n$voice,n$onset,n$duration,n$pitch,collapse=';'),sep='|')
          if(!is.null(seen[[key]])) next
          seen[[key]] <- TRUE
          linked <- linked+1L
          extensions[[length(extensions)+1L]] <- path
        }
        if(length(extensions)>=2*beam_width) extensions <- ranked_paths(extensions,beam_width)
        if(depth==segments && isTRUE(options$stop_after_results) &&
           length(extensions)>=min(beam_width,options$max_results)) break
      }
      if(depth==segments && isTRUE(options$stop_after_results) &&
         length(extensions)>=min(beam_width,options$max_results)) break
      # Keep time for the remaining depths once this level has a viable beam.
      if(length(extensions)>=beam_width || (length(extensions) && proc.time()[3]>=level_deadline)) break
    }
    if(!length(extensions)) break
    paths <- ranked_paths(extensions,beam_width)
    longest <- depth
  }
  results <- if(longest>=2L) lapply(ranked_paths(paths,options$max_results),`[[`,'result')
    else trim_singles(if(building_bank) singles else bank$results[seq_len(bank_processed)])
  exhausted_time <- proc.time()[3]>=deadline
  termination <- if(cancel()) 'user_stop' else if(longest>=segments) 'complete' else if(exhausted_time) 'chain_time_limit' else
    'chain_pool_limit'
  bank$options <- options
  bank$results <- results
  bank$found_total <- length(results)
  bank$unchanged_found <- sum(vapply(results,function(r) r$changed_occurrences==0L,logical(1)))
  bank$elapsed <- unname(proc.time()[3]-started)
  bank$status <- if(termination=='user_stop') 'user_stop' else if(longest>=segments) 'counterpoint_chain_complete' else if(longest>=2L)
    'counterpoint_chain_partial' else if(exhausted_time) 'search_limit' else
    'counterpoint_chain_no_join'
  bank$diagnostics$bank_termination <- bank$diagnostics$termination
  bank$diagnostics$termination <- termination
  bank$chain <- list(target=segments,longest=longest,bank_size=length(pieces),accepted=accepted,
    transitions=length(transitions),joins=checked,linked=linked,coverage=coverage,
    showing_singles=longest<2L && length(results)>0L,direction=direction,
    theme_matches=theme_matches,direction_matches=direction_matches,join_rejections=join_rejections,
    structural_max=structural_max)
  notify('done',list(theme=0L,themes=length(themes),tested=bank$tested,found=length(results),
    chain_segments=longest,joins=checked))
  bank
}

kaanon_search_counterpoint_chain <- function(themes,
    options=kaanon_options(voices=4,mode='counterpoint'),segments=4L,
    direction=c('any','increasing','decreasing'),progress=NULL,cancel=.never_stop,
    random_theme_order=FALSE,random_pair_order=FALSE) {
  direction <- match.arg(direction)
  if(options$voices!=4L || options$mode!='counterpoint')
    stop('Kontrapunktiketju tarvitsee neljän äänen kontrapunktihaun.')
  if(length(segments)!=1L || !is.finite(segments) || segments!=floor(segments) || segments<2L)
    stop('Anna ketjun tavoitepituudeksi vähintään kaksi jaksoa.')
  if(!length(themes)) stop('Ei melodiateemoja.')
  theme_names <- vapply(themes,`[[`,character(1),'name')
  if(anyDuplicated(theme_names)) stop('Kontrapunktiketju tarvitsee yksilölliset teeman nimet.')
  initial_order <- .initial_theme_order(themes,random_theme_order)
  if(!is.null(progress) && !is.function(progress)) stop('progress on funktio tai NULL.')

  started <- proc.time()[3]
  deadline <- started+options$seconds
  alternative_limit <- 5L
  tested <- joins <- linked <- longest <- searches <- seeds <- 0L
  best <- list()
  fallback <- NULL
  counts <- NULL
  pair_tested <- pair_accepted <- 0L
  evaluations <- .counterpoint_evaluations(themes)
  openings <- character()
  rejections <- setNames(integer(length(.counterpoint_join_reasons)),.counterpoint_join_reasons)
  reject <- function(reason) {
    rejections[reason] <<- rejections[reason]+1L
    NULL
  }
  notify <- function(stage,path=NULL,p=NULL,found=0L) {
    if(is.null(progress)) return(invisible(NULL))
    elapsed <- unname(proc.time()[3]-started)
    progress(list(stage=stage,elapsed=elapsed,seconds=options$seconds,
      budget_fraction=min(1,elapsed/options$seconds),tested=tested+if(is.null(p)) 0L else p$tested,
      pair_tested=pair_tested+if(is.null(p)) 0L else p$pair_tested,
      pair_accepted=pair_accepted+if(is.null(p)) 0L else p$pair_accepted,
      chain_segments=if(is.null(path)) longest else path$segments,target=segments,
      opening=if(!is.null(path)) path$last,found=found,joins=joins))
  }
  retain <- function(path) {
    level <- path$segments
    if(level<longest) return()
    if(level>longest) {
      longest <<- level
      best <<- list()
    }
    best <<- head(kaanon_rank(c(best,list(path$result)),options$ranking),options$max_results)
  }
  rank_choices <- function(choices,path) {
    if(!length(choices)) return(choices)
    ranked <- kaanon_rank(lapply(seq_along(choices),function(i) {
      result <- choices[[i]]$result
      result$choice <- i
      result
    }),options$ranking)
    order <- vapply(ranked,`[[`,integer(1),'choice')
    if(!is.null(path) && direction!='any') {
      difference <- vapply(choices,function(p) tail(p$note_counts,1L),numeric(1))-tail(path$note_counts,1L)
      preferred <- if(direction=='increasing') difference>0 else difference<0
      order <- c(order[preferred[order]],order[!preferred[order]])
    }
    choices[order]
  }

  # Each task retains its normal DFS checkpoint if its turn runs out.
  frontier <- list(list(path=NULL,checkpoint=NULL,seen=new.env(hash=TRUE,parent=emptyenv()),found=0L))
  while(length(frontier) && longest<segments && tested<options$max_candidates &&
        proc.time()[3]<deadline && !cancel()) {
    task <- frontier[[1L]]
    frontier <- frontier[-1L]
    path <- task$path
    depth <- if(is.null(path)) 0L else path$segments
    opening <- if(!is.null(path)) path$last
    now <- proc.time()[3]
    remaining <- max(1L,segments-depth)
    local <- options
    local$seconds <- if(is.finite(deadline)) (deadline-now)/remaining else 3
    local$max_candidates <- max(1L,floor((options$max_candidates-tested)/remaining))
    local$stop_after_results <- FALSE
    local$survey_pairs_first <- FALSE
    choices <- list()
    seen <- task$seen
    found <- task$found
    collect <- function(result) {
      if(is.null(path) && is.null(fallback)) fallback <<- result
      piece <- .counterpoint_piece(result)
      if(is.null(piece)) return()
      if(is.null(path)) {
        next_paths <- list(.counterpoint_seed(piece,themes[[match(piece$first_theme,theme_names)]]$measures))
      } else {
        joins <<- joins+1L
        next_paths <- head(rank_choices(.join_counterpoint(path,piece,options,deadline,reject,cancel),path),1L)
      }
      for(next_path in next_paths) {
        n <- next_path$result$notes
        key <- paste(next_path$last,next_path$exit$voice[1L],
          paste(n$voice,n$onset,n$duration,n$pitch,collapse=';'),sep='|')
        if(!is.null(seen[[key]])) next
        seen[[key]] <- TRUE
        choices[[length(choices)+1L]] <<- next_path
        found <<- found+1L
        if(is.null(path)) seeds <<- seeds+1L else linked <<- linked+1L
        retain(next_path)
        if(found>=alternative_limit) break
      }
    }
    searches <- searches+1L
    openings <- union(openings,opening)
    run <- .generate(themes,local,
      if(!is.null(progress)) function(p) notify('direct_scan',path,p,found),
      checkpoint=task$checkpoint,keep_checkpoint=TRUE,collect=collect,
      opening_variants=TRUE,opening_targets=opening,
      stop_collect=function() found>=alternative_limit,cancel=cancel,continuation_path=path,
      theme_order=if(is.null(path)) initial_order else seq_along(themes),evaluations=evaluations,
      random_pair_order=random_pair_order,keep_examples=FALSE)
    tested <- tested+run$tested
    counts <- if(is.null(counts)) run$diagnostics$counts else {
      reasons_found <- union(names(counts),names(run$diagnostics$counts))
      merged <- setNames(integer(length(reasons_found)),reasons_found)
      merged[names(counts)] <- counts
      merged[names(run$diagnostics$counts)] <- merged[names(run$diagnostics$counts)]+run$diagnostics$counts
      merged
    }
    pair_tested <- pair_tested+run$stats$pair_tested
    pair_accepted <- pair_accepted+run$stats$pair_accepted
    next_checkpoint <- attr(run,'checkpoint')
    if(!is.null(next_checkpoint) && (is.null(path) || found<alternative_limit)) {
      # If all starting alternatives dead-end, return for another seed batch.
      next_found <- if(is.null(path) && found>=alternative_limit) 0L else found
      frontier[[length(frontier)+1L]] <- list(path=path,checkpoint=next_checkpoint,seen=seen,found=next_found)
    }
    choices <- rank_choices(choices,path)
    if(length(choices) && choices[[1L]]$segments>=segments) {
      best <- lapply(choices,`[[`,'result')
      best <- head(best,options$max_results)
      break
    }
    frontier <- c(lapply(choices,function(choice)
      list(path=choice,checkpoint=NULL,seen=new.env(hash=TRUE,parent=emptyenv()),found=0L)),frontier)
  }

  if(!length(best) && !is.null(fallback)) best <- list(fallback)
  boundary_pruned <- c(chain_voice_busy=0L,chain_boundary_leap=0L)
  recorded <- intersect(names(boundary_pruned),names(counts))
  boundary_pruned[recorded] <- counts[recorded]
  termination <- if(cancel()) 'user_stop' else if(longest>=segments) 'complete' else if(tested>=options$max_candidates)
    'candidate_limit' else if(proc.time()[3]>=deadline) 'chain_time_limit' else 'direct_chain_complete'
  status <- if(termination=='user_stop') 'user_stop' else if(longest>=segments) 'counterpoint_chain_complete' else if(longest>=2L)
    'counterpoint_chain_partial' else if(termination %in% c('chain_time_limit','candidate_limit'))
      'search_limit' else 'counterpoint_chain_no_join'
  notify('done',found=length(best))
  structure(list(results=best,options=options,tested=tested,found_total=length(best),
    unchanged_found=sum(vapply(best,function(r) r$changed_occurrences==0L,logical(1))),
    elapsed=unname(proc.time()[3]-started),status=status,
    diagnostics=list(termination=termination,counts=counts),
    chain=list(mode='direct',target=segments,longest=longest,direction=direction,searches=searches,seeds=seeds,
      joins=joins,linked=linked,join_rejections=rejections,opening_targets=openings,
      boundary_pruned=boundary_pruned,
      showing_singles=longest<2L && length(best)>0L),
    stats=list(pair_tested=pair_tested,pair_accepted=pair_accepted,
      shared_pair_hits=evaluations$pair_hits,shared_quartet_hits=evaluations$quartet_hits,
      opening_theme_order=theme_names[initial_order])),class='kaanon_result')
}

.phrase_boundary_movement <- function(parts) {
  total <- 0
  if(length(parts)<2) return(total)
  for(i in 2:length(parts)) for(v in 1:2) {
    prev <- parts[[i-1]]$notes;prev <- prev[prev$voice==v,]
    next_notes <- parts[[i]]$notes;next_notes <- next_notes[next_notes$voice==v,]
    total <- total+abs(prev$pitch[which.max(prev$onset)]-next_notes$pitch[which.min(next_notes$onset)])
  }
  total
}

# Kukin sae ratkaistaan erikseen; transpositio voidaan sitoa yhteiseksi tai valita saekohtaisesti.
kaanon_phrase_chain <- function(input,bars=5,options=kaanon_options(),progress=NULL,same_transposition=TRUE,
    cancel=.never_stop) {
  if(!is.logical(same_transposition) || length(same_transposition)!=1 || is.na(same_transposition)) stop('Tarkista yhteisen alkuintervallin valinta.')
  if(length(unique(input$notes$voice))!=1L) stop('Valitse saekaanonhakua varten yksi syotemelodia.')
  if(options$voices!=2L || options$mode!='canon') stop('Saekaanontila tarvitsee kaksi aanta ja kaanonhaun.')
  themes <- kaanon_themes(input,bars=bars)
  started <- proc.time()[3]; deadline <- started+options$seconds
  all <- list(); tested <- 0L; limited <- FALSE; attempted <- 0L; phrase_debug <- list(); child_debug <- list()
  groups <- if(same_transposition) unique(options$transpositions) else NA_real_
  sub_budget <- options$seconds/(length(groups)*length(themes))
  bind <- function(parts) {
    columns <- unique(unlist(lapply(parts,names)))
    parts <- lapply(parts,function(x) {for(k in setdiff(columns,names(x))) x[[k]] <- rep(NA,nrow(x));x[,columns,drop=FALSE]})
    do.call(rbind,parts)
  }
  combine <- function(parts,transposition) {
    cursor <- 0; notes <- settings <- errors <- changes <- list(); phrases <- list()
    for(i in seq_along(parts)) {
      r <- parts[[i]]; n <- r$notes; n$onset <- n$onset+cursor;n$phrase <- i
      notes[[i]] <- n
      settings[[i]] <- r$settings;settings[[i]]$phrase <- i;settings[[i]]$phrase_start <- cursor
      e <- r$evaluation$errors;e$start <- e$start+cursor;e$end <- e$end+cursor;e$phrase <- rep(i,nrow(e));errors[[i]] <- e
      changes[[i]] <- r$changes
      phrases[[i]] <- list(number=i,theme=themes[[i]]$name,start=cursor,
        first_measure=themes[[i]]$first_measure,evaluation=r$evaluation,settings=r$settings)
      local_end <- max(r$notes$onset+r$notes$duration)
      m <- tail(themes[[i]]$measures,1); bar <- m$numerator*4/m$denominator
      # Saa sailyttaa lopputauon. Pidentynyt vasta-aihe ei saa menna seuraavan saetyksen paalle.
      span <- themes[[i]]$span
      cursor <- cursor+span+max(0,ceiling((local_end-span-1e-8)/bar))*bar
    }
    weights <- vapply(parts,function(r) r$evaluation$overlap,numeric(1))
    cons <- vapply(parts,function(r) r$consonance,numeric(1));cons[!is.finite(cons)] <- 0
    list(notes=bind(notes),settings=bind(settings),evaluation=list(errors=bind(errors),
      harmony=sum(vapply(parts,function(r)r$evaluation$harmony,numeric(1))),hard=0,
      overlap=sum(weights),sonority_count=sum(vapply(parts,function(r)r$evaluation$sonority_count,numeric(1))),
      valid=all(vapply(parts,function(r)r$evaluation$valid,logical(1)))),
      changes=bind(changes),changed_sources=sum(vapply(parts,function(r)r$changed_sources,numeric(1))),
      changed_occurrences=sum(vapply(parts,function(r)r$changed_occurrences,numeric(1))),
      movement=sum(vapply(parts,function(r)r$movement,numeric(1))),
      consonance=if(sum(weights)>0) weighted.mean(cons,weights) else 0,
      kind='phrase_chain',status='per_phrase',phrases=phrases,common_transposition=transposition,
      phrase_transpositions=vapply(parts,function(r)r$settings$transposition[r$settings$voice==2],numeric(1)),
      same_transposition=same_transposition,boundary_movement=.phrase_boundary_movement(parts))
  }
  first_complete_elapsed <- NA_real_
  search_phrase <- function(i,p,pass,time_budget,candidate_budget,checkpoint=NULL) {
    local <- options
    local$transpositions <- if(same_transposition) p else options$transpositions
    local$seconds <- max(0.001,min(deadline-proc.time()[3],time_budget))
    local$max_candidates <- candidate_budget
    local$max_results <- if(pass=='first_solution') 1L else options$max_results
    local$stop_after_results <- pass=='first_solution'
    callback <- if(is.null(progress)) NULL else function(event) {
      event$stage <- if(pass=='first_solution') 'phrase_seed' else 'phrase_improve'
      event$theme <- i;event$themes <- length(themes)
      event$elapsed <- unname(proc.time()[3]-started);event$seconds <- options$seconds
      event$budget_fraction <- min(1,event$elapsed/options$seconds)
      event$tested <- tested+event$tested;event$found <- length(all)
      event$transposition <- p;progress(event)
    }
    r <- .generate(themes[i],local,callback,checkpoint,keep_checkpoint=pass=='first_solution',cancel=cancel)
    attempted <<- attempted+1L;tested <<- tested+r$tested
    child_debug[[attempted]] <<- r$diagnostics
    phrase_debug[[attempted]] <<- data.frame(pass=pass,phrase=i,first_measure=themes[[i]]$first_measure,
      transposition=if(same_transposition) p else NA_real_,tested=r$tested,found=r$found_total,
      status=r$status,termination=r$diagnostics$termination)
    if(r$status=='search_limit') limited <<- TRUE
    r
  }
  for(group_index in seq_along(groups)) {
    p <- groups[group_index]
    if(cancel() || proc.time()[3]>=deadline || tested>=options$max_candidates) {limited<-TRUE;break}
    pools <- checkpoints <- list(); complete <- TRUE
    # Ensin vain yksi ratkaisu jokaiseen sakeeseen. Jaetaan myos ehdokasraja.
    for(i in seq_along(themes)) {
      remaining <- deadline-proc.time()[3]
      candidates_left <- options$max_candidates-tested
      if(cancel() || remaining<=0 || candidates_left<=0) {limited<-TRUE;complete<-FALSE;break}
      tasks_left <- (length(groups)-group_index)*length(themes)+length(themes)-i+1L
      r <- search_phrase(i,p,'first_solution',min(sub_budget,remaining),
        max(1L,floor(candidates_left/tasks_left)))
      if(!length(r$results)) {complete<-FALSE;break}
      pools[[i]] <- r$results
      checkpoints[i] <- list(attr(r,'checkpoint'))
    }
    if(!complete) next
    # Kokonainen ketju on jo turvassa ennen lisavaihtoehtojen hakua.
    seed <- combine(lapply(pools,function(pool)pool[[1]]),p)
    if(!.solution_key(seed$notes) %in% vapply(all,function(x) .solution_key(x$notes),character(1)))
      all <- c(all,list(seed))
    if(is.na(first_complete_elapsed)) first_complete_elapsed <- unname(proc.time()[3]-started)
    if(isTRUE(options$stop_after_results) && length(all)>=options$max_results) break
    # Parannuskierros ei saa kuluttaa muiden sakeiden / intervallien koko budjettia.
    for(i in seq_along(themes)) {
      remaining <- deadline-proc.time()[3]
      candidates_left <- options$max_candidates-tested
      if(cancel() || remaining<=0 || candidates_left<=0) {limited<-TRUE;break}
      tasks_left <- (length(groups)-group_index)*length(themes)+length(themes)-i+1L
      if(is.null(checkpoints[[i]])) next
      quota <- floor(candidates_left/tasks_left)
      if(quota<1L) {limited<-TRUE;next}
      r <- search_phrase(i,p,'improvement',remaining/tasks_left,quota,checkpoints[[i]])
      checkpoints[i] <- list(NULL)
      pool <- c(pools[[i]],r$results)
      keys <- vapply(pool,function(x)paste(x$notes$voice,x$notes$onset,x$notes$duration,x$notes$pitch,collapse=';'),character(1))
      pools[[i]] <- head(kaanon_rank(pool[!duplicated(keys)],options$ranking),options$max_results)
    }
    if(cancel()) break
    # Rajattu yhdistelmavalikoima: parhaat loydetyt kokonaisuudet kasvavat sae kerrallaan.
    paths <- lapply(pools[[1]],function(x)list(x))
    edge_pitch <- function(result,last=FALSE) {
      n <- result$notes
      vapply(1:2,function(v) {
        rows <- which(n$voice==v)
        at <- if(last) which.max(n$onset[rows]) else which.min(n$onset[rows])
        n$pitch[rows[at]]
      },numeric(1))
    }
    path_totals <- function(pool) vapply(pool,function(r) {
      overlap <- r$evaluation$overlap
      consonance <- if(is.finite(r$consonance)) r$consonance else 0
      c(r$evaluation$harmony,overlap,r$changed_sources,r$movement,consonance*overlap)
    },numeric(5))
    totals <- path_totals(pools[[1]])
    last_pitch <- vapply(pools[[1]],edge_pitch,numeric(2),last=TRUE)
    boundary <- numeric(length(paths))
    if(length(pools)>1) for(i in 2:length(pools)) {
      parent <- rep(seq_along(paths),each=length(pools[[i]]))
      choice <- rep(seq_along(pools[[i]]),times=length(paths))
      next_first <- vapply(pools[[i]],edge_pitch,numeric(2))
      next_last <- vapply(pools[[i]],edge_pitch,numeric(2),last=TRUE)
      next_totals <- totals[,parent,drop=FALSE]+path_totals(pools[[i]])[,choice,drop=FALSE]
      movement <- abs(last_pitch[,parent,drop=FALSE]-next_first[,choice,drop=FALSE])
      next_boundary <- boundary[parent]+colSums(movement)
      overlap <- next_totals[2L,]
      consonance <- numeric(length(overlap))
      sounding <- overlap>0
      consonance[sounding] <- next_totals[5L,sounding]/overlap[sounding]
      keep <- head(.rank_order(next_totals[1L,],next_totals[3L,],next_totals[4L,],
        consonance,overlap,next_boundary,options$ranking),options$max_results)
      paths <- lapply(keep,function(k)c(paths[[parent[k]]],list(pools[[i]][[choice[k]]])))
      totals <- next_totals[,keep,drop=FALSE]
      boundary <- next_boundary[keep]
      last_pitch <- next_last[,choice[keep],drop=FALSE]
    }
    all <- kaanon_rank(c(all,lapply(paths,function(path)combine(path,p))),options$ranking)
    hashes <- vapply(all,function(x) .solution_key(x$notes),character(1))
    all <- all[!duplicated(hashes)]
    if(isTRUE(options$stop_after_results) && length(all)>=options$max_results) break
  }
  found <- length(all)
  termination <- if(cancel()) 'user_stop' else if(isTRUE(options$stop_after_results) && found>=options$max_results) 'result_limit' else
    if(tested>=options$max_candidates) 'candidate_limit' else if(proc.time()[3]>=deadline) 'scan_time_limit' else
      if(limited) 'search_limit' else 'complete'
  all <- head(kaanon_rank(all,options$ranking),options$max_results)
  attempts <- if(length(phrase_debug)) do.call(rbind,phrase_debug) else data.frame()
  latest <- if(nrow(attempts)) child_debug[!duplicated(attempts[c('phrase','transposition')],fromLast=TRUE)] else list()
  repair_attempted <- sum(vapply(child_debug,function(d)d$repair_attempted,numeric(1)))
  repair_pending <- sum(vapply(latest,function(d)d$repair_pending,numeric(1)))
  repair_limited <- sum(vapply(latest,function(d)d$repair_limited,numeric(1)))
  structure(list(results=all,options=options,tested=tested,found_total=found,
    unchanged_found=sum(vapply(all,function(r)r$changed_sources==0,logical(1))),
    repair_attempted=repair_attempted,repair_limited=repair_limited,elapsed=unname(proc.time()[3]-started),
    diagnostics=list(counts=if(length(child_debug)) Reduce('+',lapply(child_debug,function(d)d$counts)) else numeric(),
      by_voice=if(length(child_debug)) Reduce('+',lapply(child_debug,function(d)d$by_voice)) else NULL,
      phrase_attempts=attempts,
      children=child_debug,first_complete_elapsed=first_complete_elapsed,
      repair_pending=repair_pending,repair_attempted=repair_attempted,repair_limited=repair_limited,
      termination=termination),
    status=if(termination=='user_stop') 'user_stop' else if(isTRUE(options$stop_after_results) && found>=options$max_results) 'result_limit' else
      if(termination!='complete') 'search_limit' else 'phrase_search_complete',phrase_count=length(themes),phrase_bars=bars,same_transposition=same_transposition),class='kaanon_result')
}

.kaanon_rejection_labels <- c(same_motion='Sama teema samanaikaisesti eri korkeuksilta',same_theme='Sama lähtöteema',
    pair_note_overlap='Ääniparissa liian vähän yhteissoivia nuotteja',
    chain_voice_busy='Ketjun ääni on vielä varattu',chain_boundary_leap='Ketjun rajalla liian suuri sävelhyppy',
    doubling='Unisono- tai oktaavikaksinnus',range='Aanialan ylitys',
    overlap='Liian lyhyt yhteissointi',parallel='Rinnakkaiset kvintit tai oktaavit',
    crossing='Aanten risteaminen',leap='Liian suuri melodinen hyppy',
    harmony_limit='Harmoniavirherajan ylitys',sonority='Liian vahan yhteissointeja',
    set='Kielletty sointujoukko',cluster_3_1='Kielletty 3-1-sointi',
    chromatic_step='Kokosävelaskelen välinen sävelluokka soi toisessa äänessä',other='Muu hylkays')

kaanon_rejection_summary <- function(counts,limit=3L) {
  counts <- sort(counts[counts>0],decreasing=TRUE)
  if(is.finite(limit)) counts <- head(counts,limit)
  if(length(counts)) paste(unname(.kaanon_rejection_labels[names(counts)]),counts,sep=': ',collapse=' · ')
  else ''
}

kaanon_debug <- function(result) {
  labels <- .kaanon_rejection_labels
  terms <- c(result_limit='Pyydetty ratkaisumaara tayttyi',candidate_limit='Ehdokasraja tayttyi',
    scan_time_limit='Muunnoshaun aikabudjetti tayttyi',repair_limit='Korjaushaku jai kesken',
    search_limit='Osa saehauista jai kesken',complete='Valittu haku valmistui',
    chain_pool_limit='Säilytetystä ratkaisupankista ei löytynyt tavoitepituista ketjua',
    interrupted='Haku keskeytyi, viimeksi tallennetut osatulokset palautettiin',
    chain_time_limit='Ketjutuksen aikabudjetti täyttyi',user_stop='Käyttäjä pysäytti haun',
    direct_chain_complete='Kokeilluista jatkoista ei löytynyt tavoitepituista ketjua')
  d <- result$diagnostics
  if(is.null(d)) return('Tasta vanhasta hakutuloksesta ei ole diagnostiikkaa. Tee uusi haku.')
  lines <- c(paste('Haun tila:',result$status),paste('Lopetussyy:',terms[d$termination]),
    paste('Aikaraja:',if(is.infinite(result$options$seconds)) 'ei kokonaisaikarajaa' else
      paste(result$options$seconds,'s'),'; ehdokasraja:',result$options$max_candidates),
    if(!is.null(result$elapsed)) sprintf('Toteutunut hakuaika: %.2f s',result$elapsed),
    paste('Virheraja:',result$options$max_harmony_errors,'; suurin hyppy:',result$options$max_leap,'puolisavelaskelta'),
    paste('Yhteissoinnin vahimmaiskesto:',result$options$min_overlap,'neljasosaa; vahimmaismaara:',result$options$min_sonorities),
    if(isTRUE(result$options$min_pair_notes>0L))
      paste('Yhteissoivia nuotteja vähintään kummassakin äänessä:',result$options$min_pair_notes),
    paste('Rinnakkaiset kielletty:',result$options$forbid_parallels,'; korjaus:',result$options$repair),
    paste('Tutkittuja kokonaisia ehdokkaita:',result$tested,'; loytyneita:',result$found_total),
    'Hylkaysluvut kuvaavat haun karsittuja haaroja, eivat kaikkia mahdollisia kokonaisratkaisuja.',
    'Kullekin karsinnalle kirjataan ensimmainen ratkaiseva syy; samalla ehdokkaalla voi olla muitakin virheita.')
  if(!is.null(result$options$onset_classes)) lines <- c(lines,
    paste('Ankkuriparin virheraja:',result$options$max_harmony_errors),
    paste('Nelikon alukkeiden virheraja:',result$options$max_onset_errors),
    if(isTRUE(result$options$onset_tolerance>0))
      paste('Alukkeiden aikatoleranssi (neljäsosaa):',format(result$options$onset_tolerance,digits=7)),
    paste('Nelikon tarkistettavat alukkeet:',if(isTRUE(result$options$onset_strong_only)) 'vain vahvoilla iskuilla' else 'kaikilla iskuilla ja niiden välissä'),
    paste('Sallitut alukkeiden joukkoluokat:',paste(result$options$onset_classes,collapse=', ')))
  if(length(d$counts)) {
    counts <- sort(d$counts[d$counts>0],decreasing=TRUE)
    lines <- c(lines,'',paste(unname(labels[names(counts)]),counts,sep=': '))
  }
  if(!is.null(d$by_voice)) {
    voices <- which(rowSums(d$by_voice)>0)
    if(length(voices)) lines <- c(lines,'','Hylkäykset lisättävän äänen mukaan:',
      vapply(voices,function(v) paste0(v,'. ääni: ',kaanon_rejection_summary(d$by_voice[v,],Inf)),character(1)))
  }
  if(!is.null(d$by_theme) && any(d$by_theme>0)) {
    themes <- which(rowSums(d$by_theme)>0)
    lines <- c(lines,'','Yleisimmät hylkäykset lähtöteemoittain:',
      vapply(themes,function(i) paste0(rownames(d$by_theme)[i],': ',
        kaanon_rejection_summary(d$by_theme[i,])),character(1)))
  }
  if(!is.null(d$phrase_attempts)) {
    if(length(d$first_complete_elapsed)==1 && is.finite(d$first_complete_elapsed)) lines <- c(lines,paste('Ensimmainen kokonainen ketju:',round(d$first_complete_elapsed,2),'sekunnissa'))
    lines <- c(lines,'','Hakukierros: first_solution = ensimmainen ratkaisu joka sakeelle; improvement = lisavaihtoehdot.',
      'Saekohtaiset haut (NA-transpositio = saekohtaisesti vaihtuva):',
      capture.output(print(d$phrase_attempts,row.names=FALSE)),
      'Yksikin ilman ratkaisua jaanyt sae estaa kokonaisen ketjun muodostamisen.',
      'Jos saehausta tuli search_limit, ratkaisun puuttumista ei ole todistettu. Kaikkia sakeita ei valttamatta ehditty tutkia.')
    ex <- lapply(seq_along(d$children),function(i) {
      e <- d$children[[i]]$examples
      if(!is.null(e) && nrow(e)) {e$phrase <- d$phrase_attempts$phrase[i];e} else NULL
    })
    ex <- Filter(Negate(is.null),ex)
    if(length(ex)) lines <- c(lines,'','Esimerkkeja hylatyista osayhdistelmista (ajat sakeen alusta):',
      capture.output(print(head(do.call(rbind,ex),20),row.names=FALSE)))
  } else if(!is.null(d$examples) && nrow(d$examples)) {
    lines <- c(lines,'','Esimerkkeja hylatyista osayhdistelmista (ajat teeman alusta neljasosina):',
      capture.output(print(d$examples,row.names=FALSE)))
  }
  if(!is.null(result$chain)) {
    chain <- result$chain
    reasons <- c(shared_theme='Yhteisen teeman nuotit tai rytmi eivät täsmää',
      no_extension='Liitos ei pidennä ketjua',pitch_range='Transpositio ylittää MIDI-alueen',
      voice_overlap_or_leap='Ääni on varattu tai sävelhyppy liian suuri',
      voice_busy='Äänille ei löydy vapaita äänipaikkoja',
      boundary_leap='Sävelhyppy on liian suuri vapaissa äänipaikoissa',
      doubling='Teeman samanaikainen kaksinnus',
      boundary_harmony='Liitoskohdan harmoniavirheraja ylittyi',
      music_rules='Sijoitettu jakso tai ketju rikkoo sävellyssääntöjä',
      time='Ketjutuksen aikaraja')
    rejected <- chain$join_rejections[chain$join_rejections>0L]
    direct <- identical(chain$mode,'direct')
    lines <- c(lines,if(direct) c(paste('Nelikkojen osahakuja:',chain$searches),
      if(!is.null(chain$seeds)) paste('Löydettyjä aloitusnelikoita:',chain$seeds),
      paste('Pareja testattu:',result$stats$pair_tested,'; hyväksyttyjä:',result$stats$pair_accepted),
      if(length(chain$boundary_pruned)) c(
        paste('Jatkohaussa karsittuja haaroja, varattu äänipaikka:',chain$boundary_pruned['chain_voice_busy']),
        paste('Jatkohaussa karsittuja haaroja, liian suuri sävelhyppy:',chain$boundary_pruned['chain_boundary_leap'])),
      if(length(chain$opening_targets)) paste('Haetut jatkoaloitukset:',paste(chain$opening_targets,collapse=', ')))
      else paste('Ratkaisupankki:',chain$bank_size,'nelikkoa,',chain$transitions,
        'varianttisiirtymää;',chain$accepted,'nelikkoa tarjolla ennen siirtymäkohtaista karsintaa.'),
      if(!is.null(chain$theme_matches)) paste('Teemavariantin perusteella sopivia jatkoehdokkaita:',
        chain$theme_matches,'; sävelmääräehdon jälkeen:',chain$direction_matches),
      paste('Liitoksia kokeiltu:',chain$joins,'; hyväksyttyjä jatkoja:',chain$linked),
      if(length(rejected)) paste(unname(reasons[names(rejected)]),rejected,sep=': '),
      paste('Pisin jaksojono:',chain$longest,'/',chain$target),
      if(!is.null(chain$structural_max) && chain$structural_max<chain$target)
        paste('Pankin varianttisiirtymillä mahdollinen enimmäispituus:',chain$structural_max),
      if(!direct) paste('Ratkaisupankin haun lopetussyy:',terms[d$bank_termination]),
      if(!is.null(chain$coverage) && nrow(chain$coverage))
        capture.output(print(chain$coverage,row.names=FALSE)))
  }
  if(!is.null(result$stats$roots_visited)) lines <- c(lines,'',paste('Kaydyt lahtoteemat:',paste(result$stats$roots_visited,collapse=', ')))
  if(length(result$stats$opening_theme_order))
    lines <- c(lines,paste('Haun alun teemajärjestys:',paste(result$stats$opening_theme_order,collapse=', ')))
  if(length(result$stats$opening_phases)) {
    phases <- c(originals='Alkuperäiset O / 1x -aloitukset',
      continuations='Lopetusvariantteihin kohdistetut aloitukset',all='Kaikki valitut aloitukset')
    lines <- c(lines,paste('Aloitushaun vaiheet:',paste(phases[result$stats$opening_phases],collapse=' → ')),
      if(length(result$stats$continuation_openings))
        paste('Jatkoiksi tunnistetut aloitusvariantit:',
          paste(result$stats$continuation_openings,collapse=', ')))
  }
  if(!is.null(result$stats$continuation_found))
    lines <- c(lines,paste('Nelikkoja löytynyt kohdennetussa jatkohaussa:',result$stats$continuation_found))
  if(isTRUE(result$stats$pair_rotation)) lines <- c(lines,paste(
    'Parien vuorottelu: kokeiluja',result$stats$pair_tested,'· hyväksyttyjä pareja',result$stats$pair_accepted,
    '· jatkettuja hakuvuoroja',result$stats$pair_resumed))
  if(isTRUE(result$stats$pair_survey_complete)) lines <- c(lines,paste(
    'Kaikki parit kartoitettiin ennen jatkohakua. Kartoitusaika:',
    round(result$stats$pair_survey_seconds,2),'s.'))
  if(isTRUE(result$stats$anchor_search)) lines <- c(lines,paste(
    'Ankkurihaku: tarkistettuja pareja',result$stats$anchor_indexed,
    '· hakemisto-osumia',result$stats$anchor_cache_hits,
    '· ennen aikavertailua karsittuja haaroja',result$stats$anchor_pruned))
  if(!is.null(result$stats$pair_timing_cache_hits))
    lines <- c(lines,paste('Ääniparien ajoitusvälimuistin osumia:',result$stats$pair_timing_cache_hits))
  if(!is.null(result$stats$shared_pair_hits))
    lines <- c(lines,paste('Osahakujen yhteisen välimuistin osumat, parit:',result$stats$shared_pair_hits,
      '; nelikot:',result$stats$shared_quartet_hits))
  if(isTRUE(result$options$repair)) lines <- c(lines,paste('Korjausehdokkaita:',d$repair_pending,
    '; kasitelty:',d$repair_attempted,'; kesken:',d$repair_limited))
  if(result$status=='search_limit') lines <- c(lines,
    if(is.null(result$chain)) 'Haku jai kesken: nolla ratkaisua ei tarkoita, ettei ratkaisuja olisi olemassa.'
    else 'Ketjuhaku jäi kesken ennen tavoitepituutta.')
  lines
}

print.kaanon_result <- function(x,...,show_details=TRUE) {
  cat('Ratkaisuja:',length(x$results),' Tarkastettuja kokonaisuuksia:',x$tested,' Tila:',x$status,'\n')
  if(!is.null(x$chain)) {
    if(identical(x$chain$mode,'direct'))
      cat('Nelikkojen osahakuja:',x$chain$searches,'. Pisin jaksojono:',x$chain$longest,'/',x$chain$target,'.\n')
    else cat('Ketjuhaussa',x$chain$bank_size,'nelikkoa ja',x$chain$transitions,
      'varianttisiirtymää. Pisin jaksojono:',x$chain$longest,'/',x$chain$target,'.\n')
    cat('Liitoksia kokeiltu:',x$chain$joins,'; hyväksyttyjä jatkoja:',x$chain$linked,'.\n')
    if(isTRUE(x$chain$showing_singles))
      cat('Ketjua ei löytynyt. Tuloksissa näytetään yksittäiset neliääniset kontrapunktit.\n')
  }
  if(!is.null(x$phrase_count)) cat('Sakeita kokonaisuudessa:',x$phrase_count,' Virheraja koskee kutakin saetta erikseen.\n')
  if(!is.null(x$found_total)) cat('Loytyi yhteensa:',x$found_total,
      ' Joista ilman korjauksia:',x$unchanged_found,'\n')
  if(isTRUE(x$options$repair)) cat('Korjaushaussa kasitelty:',x$repair_attempted,
      ' Kesken aikarajalla:',x$repair_limited,'\n')
  if(show_details) for(i in seq_along(x$results)) {
    r <- x$results[[i]]; cat(i,': muutettuja lahdesavelia',r$changed_sources,
      ', nuottiesiintymia',r$changed_occurrences,', harmoniavirheita',r$evaluation$harmony,', yhteissointeja',r$evaluation$sonority_count,'\n')
  }
  invisible(x)
}

# Vientia varten: taydellinen rytmi ja saveljono verrataan, ei pelkkaa teeman nimea.
kaanon_export_voices <- function(notes,octaves=FALSE) {
  voices <- sort(unique(notes$voice)); kept <- integer(); mapping <- list()
  parts <- lapply(split(notes,notes$voice),function(n) n[order(n$onset),,drop=FALSE])
  for(v in voices) {
    a <- parts[[as.character(v)]]
    representative <- v; shift <- 0
    for(k in kept) {
      b <- parts[[as.character(k)]]
      if(nrow(a)!=nrow(b) || any(abs(a$onset-b$onset)>1e-8) ||
         any(abs(a$duration-b$duration)>1e-8)) next
      delta <- a$pitch-b$pitch
      if(length(unique(delta))==1 && (delta[1]==0 || (octaves && delta[1]%%12==0))) {
        representative <- k; shift <- delta[1]; break
      }
    }
    if(representative==v) kept <- c(kept,v)
    mapping[[length(mapping)+1L]] <- data.frame(original=v,representative=representative,
      output=match(representative,kept),semitones=shift)
  }
  mapping <- do.call(rbind,mapping)
  out <- notes[notes$voice %in% kept,]
  out$voice <- match(out$voice,kept)
  list(notes=out,mapping=mapping)
}

kaanon_prepare_export <- function(result,merge_duplicates=TRUE,merge_octaves=FALSE,best_n=NULL) {
  if(!is.null(best_n) && (length(best_n)!=1 || !is.finite(best_n) || best_n<1 || best_n!=floor(best_n)))
    stop('Vietavien ratkaisujen maara on positiivinen kokonaisluku.')
  ranking <- if(is.null(result$options$ranking)) 'balanced' else result$options$ranking
  ranked <- kaanon_rank(result$results,ranking)
  limit <- if(is.null(best_n)) length(ranked) else min(best_n,length(ranked))
  kept <- integer(limit)
  seen <- new.env(hash=TRUE,parent=emptyenv())
  count <- 0L
  for(i in seq_along(ranked)) {
    r <- ranked[[i]]
    if(merge_duplicates) {
      converted <- kaanon_export_voices(r$notes,octaves=merge_octaves)
    } else {
      ids <- sort(unique(r$notes$voice))
      converted <- list(notes=r$notes,mapping=data.frame(original=ids,
        representative=ids,output=seq_along(ids),semitones=0))
    }
    key <- .solution_key(converted$notes)
    if(!is.null(seen[[key]])) next
    seen[[key]] <- TRUE
    r$export_notes <- converted$notes
    r$voice_map <- converted$mapping
    r$written_voices <- length(unique(converted$notes$voice))
    ranked[[i]] <- r
    count <- count+1L
    kept[count] <- i
    if(count==limit) break
  }
  result$results <- ranked[kept[seq_len(count)]]
  result
}

kaanon_write <- function(result,path,gap_bars=1,time=c(4,4),tempo=60,best_n=NULL,
    merge_duplicates=TRUE,merge_octaves=FALSE) {
  if(!length(result$results)) stop('Ei vietavia ratkaisuja.')
  if(length(time)!=2 || any(time<=0) || gap_bars<0 || tempo<=0) stop('Virheelliset vientiasetukset.')
  prepared <- kaanon_prepare_export(result,merge_duplicates,merge_octaves,best_n)
  .write_prepared_export(prepared,path,gap_bars,time,tempo)
}

.write_prepared_export <- function(result,path,gap_bars,time,tempo,write_reports=TRUE) {
  if(!length(result$results)) stop('Ei vietavia ratkaisuja.')
  if(length(time)!=2 || any(time<=0) || gap_bars<0 || tempo<=0) stop('Virheelliset vientiasetukset.')
  bar <- time[1]*4/time[2]; cursor <- 0; all <- list(); labels <- list()
  for(i in seq_along(result$results)) {
    r <- result$results[[i]]; n <- r$export_notes
    is_chain <- !is.null(r$segment_count)
    labels[[length(labels)+1L]] <- data.frame(onset=cursor,text=paste0('Ratkaisu ',i,'; muutokset ',r$changed_sources,
      '/',r$changed_occurrences,'; virheet ',r$evaluation$harmony,'; ',
      if(is_chain) paste('Ketjun jaksoja',r$segment_count) else
        paste(apply(r$settings,1,function(s) paste(s,collapse='/')),collapse=' | '),
      '; kirjoitettu aania ',r$written_voices,'/',length(unique(r$notes$voice)),
      if(any(r$voice_map$original!=r$voice_map$representative)) paste0('; yhdistetty ',
        paste(with(subset(r$voice_map,original!=representative),
          paste0(original,'->',representative,' (',semitones,' st)')),collapse=', ')) else ''))
    if(is_chain) for(j in seq_len(r$segment_count)) {
      s <- r$settings[r$settings$segment==j,,drop=FALSE]
      labels[[length(labels)+1L]] <- data.frame(onset=cursor+s$segment_start[1L],
        text=paste0('Ratkaisu ',i,', jakso ',j,'; ',
          paste(apply(s[,1:6],1,paste,collapse='/'),collapse=' | ')))
    }
    if(!is.null(r$phrases) && length(r$phrases)>1) for(j in 2:length(r$phrases)) {
      ph <- r$phrases[[j]]
      labels[[length(labels)+1L]] <- data.frame(onset=cursor+ph$start,
        text=paste0('Ratkaisu ',i,', sae ',j,'; transpositio ',ph$settings$transposition[ph$settings$voice==2],
          '; virheet ',ph$evaluation$harmony,'; ',
          paste(apply(ph$settings,1,function(s) paste(s,collapse='/')),collapse=' | ')))
    }
    n$onset <- n$onset+cursor; n$solution <- i
    all[[i]] <- n[,c('onset','duration','pitch','voice','solution')]
    cursor <- ceiling((max(n$onset+n$duration)-1e-8)/bar)*bar+gap_bars*bar
  }
  tmp <- tempfile(); dir.create(tmp); on.exit(unlink(tmp,recursive=TRUE))
  write.csv(do.call(rbind,all),file.path(tmp,'notes.csv'),row.names=FALSE)
  write.csv(do.call(rbind,labels),file.path(tmp,'labels.csv'),row.names=FALSE)
  writeLines(paste(time[1],time[2],tempo),file.path(tmp,'settings.txt'))
  .notation_run('write',normalizePath(path,mustWork=FALSE),tmp)
  if(!write_reports) return(invisible(path))
  # Koneluettava raportti sisaltaa myos kaikkien virheiden paikat.
  saveRDS(result,paste0(path,'.rds'))
  report <- unlist(lapply(seq_along(result$results),function(i) {
    r <- result$results[[i]]
    c('Virhe- ja muutosluvut kuvaavat alkuperaista hakuratkaisua ennen aanten yhdistamista.',
      if(!is.null(r$phrase_transpositions)) paste('Sakeiden transpositiot:',paste(r$phrase_transpositions,collapse=', ')),
      if(!is.null(r$boundary_movement)) paste('Saerajojen savelaskelliike yhteensa:',r$boundary_movement),
      paste('Kirjoitettuja aania:',r$written_voices),capture.output(print(r$voice_map,row.names=FALSE)),
      paste('Ratkaisu',i,'Tyyppi:',r$kind,'Korjaushaun tila:',r$status),capture.output(print(r$settings,row.names=FALSE)),
      paste('Yhteissointeja:',r$evaluation$sonority_count,'Laskutapa:',result$options$sonority_mode),
      paste('Muutettuja lahdesavelia:',r$changed_sources,'Nuottiesiintymia:',r$changed_occurrences),
      capture.output(print(r$changes,row.names=FALSE)),capture.output(print(r$evaluation$errors,row.names=FALSE)))
  }))
  writeLines(c(paste('Haun tila:',result$status),report),paste0(path,'.txt'))
  invisible(path)
}
