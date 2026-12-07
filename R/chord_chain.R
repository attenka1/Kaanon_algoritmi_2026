.kaanon_chord_chain_sessions <- new.env(parent=emptyenv())
.kaanon_chord_chain_engine <- NULL

kaanon_fast_assignment_cost <- function(engine) {
  original <- engine$vl_assignment_cost
  sorted_midi <- engine$vl_sorted_midi
  function(prev,curr,unmatched_penalty=5) {
    if(!isTRUE(unmatched_penalty==5)) return(original(prev,curr,unmatched_penalty))
    a <- sorted_midi(prev)
    b <- sorted_midi(curr)
    n <- length(a)
    m <- length(b)
    if(!n || !m) return(5*(n+m))
    if(!isTRUE(min(a[1L],b[1L])>=0L && max(a[n],b[m])<=127L))
      return(original(prev,curr,unmatched_penalty))
    # Start with every voice unmatched. Each matched pair saves the two
    # unmatched penalties minus its movement. Take the best ordered matching.
    best <- numeric(m+1L)
    columns <- seq_len(m)
    for(pitch in a) {
      savings <- best[columns]+10-abs(pitch-b)
      best[-1L] <- cummax(pmax(best[-1L],savings))
    }
    5*(n+m)-best[m+1L]
  }
}
# Adapt the bundled v2.61 beam without changing the standalone ChordChain.
kaanon_fast_voice_leading <- function(engine) {
  candidates <- engine$vl_voicing_candidates
  steps <- as.list(body(candidates))
  last <- length(steps)
  if(!identical(steps[[last]],quote(candidates[head(ordering,max_candidates)])))
    stop('ChordChainin äänenkuljetuksen ehdokasliitäntää ei tunnistettu.')
  steps[[last]] <- quote({
    keep <- head(ordering,max_candidates)
    structure(candidates[keep],transition_scores=scores[keep])
  })
  score_at <- which(vapply(steps,function(step) identical(step,quote(
    scores <- vapply(candidates,vl_voicing_score,numeric(1),
      prev=prev,target_size=target_size,bass_ceiling=bass_ceiling))),logical(1)))
  cheap_at <- which(vapply(steps,function(step)
    identical(step,quote(cheap_order <- order(cheap,candidate_keys))),logical(1)))
  keys_at <- which(vapply(steps,function(step) identical(step,
    quote(candidate_keys <- vapply(candidates,vl_chord_key,character(1)))),logical(1)))
  if(length(score_at)!=1L || length(cheap_at)!=1L || length(keys_at)!=1L)
    stop('ChordChainin äänenkuljetuksen pisteytysliitäntää ei tunnistettu.')
  steps[[keys_at]] <- quote({
    candidate_keys <- if(!is.finite(required_bass_pc)) attr(candidate_pool,'voicing_keys',exact=TRUE)
    if(is.null(candidate_keys)) candidate_keys <- vapply(candidates,vl_chord_key,character(1))
  })
  steps[[score_at]] <- substitute(
    if(isTRUE(raise_minor_seconds)) native_score else {
      harmonic_weight <- if(!length(prev)) 1 else 0.45
      scores <- cheap[match(candidate_keys,all_candidate_keys)] +
        harmonic_weight*vapply(candidates,function(chord) vl_harmonic_cost(vl_sorted_midi(chord)),numeric(1))
    },list(native_score=steps[[score_at]]))
  steps <- append(steps,list(quote(all_candidate_keys <- candidate_keys)),after=cheap_at)
  body(candidates) <- as.call(steps)

  smooth <- engine$smooth_chord_chain_voice_leading
  loop <- function(steps,variable,sequence) {
    found <- which(vapply(steps,function(step)
      is.call(step) && identical(step[[1L]],quote(`for`)) &&
        identical(step[[2L]],as.name(variable)) && identical(step[[3L]],sequence),logical(1)))
    if(length(found)!=1L) stop('ChordChainin äänenkuljetuksen silmukkaa ei tunnistettu: ',variable)
    found
  }
  steps <- as.list(body(smooth))
  layer_at <- loop(steps,'i',quote(seq_along(chain)))
  layer <- as.list(steps[[layer_at]][[4L]])
  state_at <- loop(layer,'state_i',quote(seq_along(states)))
  state <- as.list(layer[[state_at]][[4L]])
  choice_at <- loop(state,'choice',quote(choices))
  choice <- as.list(state[[choice_at]][[4L]])
  expected <- quote(transition_cost <- vl_voicing_score(prev,choice,length(curr),bass_ceiling))
  expected_lookahead <- quote(lookahead <- if(i<length(chain) && length(chain[[i+1L]])) {
    0.15*vl_assignment_cost(choice,chain[[i+1L]])
  } else 0)
  if(!identical(choice[[2L]],expected) || !identical(choice[[3L]],expected_lookahead))
    stop('ChordChainin äänenkuljetuksen kustannusliitäntää ei tunnistettu.')
  choice[[2L]] <- quote({
    choice <- choices[[choice_index]]
    transition_cost <- if(is.null(transition_scores)) {
      vl_voicing_score(prev,choice,length(curr),bass_ceiling)
    } else transition_scores[[choice_index]]
  })
  choice[[3L]] <- quote({
    key <- paste(choice,collapse=',')
    lookahead <- lookaheads[[key]]
    if(is.null(lookahead)) {
      lookahead <- if(length(next_chord)) 0.15*vl_assignment_cost(choice,next_chord) else 0
      lookaheads[[key]] <- lookahead
    }
  })
  state[[choice_at]] <- substitute(for(choice_index in seq_along(choices)) calculate,
    list(calculate=as.call(choice)))
  state <- append(state,list(quote(transition_scores <- attr(choices,'transition_scores',exact=TRUE))),
    after=choice_at-1L)
  layer[[state_at]][[4L]] <- as.call(state)
  layer <- append(layer,list(quote({
    if(length(structural_pool) && !is.finite(required_bass_pc) &&
       is.null(attr(structural_pool,'voicing_keys',exact=TRUE))) {
      attr(structural_pool,'voicing_keys') <- vapply(structural_pool,vl_chord_key,character(1))
      structural_cache[[structural_key]] <- structural_pool
    }
    lookaheads <- new.env(hash=TRUE,parent=emptyenv())
    next_chord <- if(i<length(chain)) chain[[i+1L]] else NULL
  })),after=state_at-1L)
  steps[[layer_at]][[4L]] <- as.call(layer)
  body(smooth) <- as.call(steps)
  scope <- new.env(parent=engine)
  scope$vl_voicing_candidates <- candidates
  environment(smooth) <- scope
  smooth
}

kaanon_chord_chain_path <- function() {
  legacy <- toupper(.kaanon_legacy_name('kaanon_chordchain_file'))
  Sys.getenv('KAANON_CHORDCHAIN_FILE', unset=Sys.getenv(legacy,unset=paste0(
    '/Users/attetenkanen_1/Documents/VibeCoding/ChordChain_repo/',
    'chord_chain_shiny_v261.R')))
}

kaanon_load_chord_chain <- function() {
  path <- kaanon_chord_chain_path()
  if(!file.exists(path)) stop('ChordChain-tiedostoa ei löytynyt. Aseta KAANON_CHORDCHAIN_FILE osoittamaan tiedostoon.')
  path <- normalizePath(path)
  old <- Sys.getenv(c('CHORDCHAIN_APP_DIR','VIBECODING_NO_SHINYAPP'),unset=NA_character_)
  on.exit(for(key in names(old)) {
    if(is.na(old[[key]])) Sys.unsetenv(key) else do.call(Sys.setenv,as.list(old[key]))
  })
  Sys.setenv(CHORDCHAIN_APP_DIR=dirname(path),VIBECODING_NO_SHINYAPP='1')
  engine <- new.env(parent=globalenv())
  source(path,local=engine)
  if(isTRUE(.kaanon_option('kaanon.experimental_voice_leading'))) {
    smoother <- tryCatch(kaanon_fast_voice_leading(engine),error=function(e) {
      warning(conditionMessage(e),call.=FALSE)
      NULL
    })
    if(!is.null(smoother)) {
      engine$vl_assignment_cost <- kaanon_fast_assignment_cost(engine)
      engine$smooth_chord_chain_voice_leading <- smoother
    }
  }
  engine$AutoMusicXmlDir <- file.path(.kaanon_root,'output','chordchain')
  engine
}

kaanon_chord_chain_engine <- function() {
  if(is.null(.kaanon_chord_chain_engine))
    .kaanon_chord_chain_engine <<- kaanon_load_chord_chain()
  .kaanon_chord_chain_engine
}

kaanon_chord_chain_key <- function(query) {
  if(is.null(query)) return(NULL)
  key <- parseQueryString(query)$chord_chain
  if(is.null(key)) return(NULL)
  if(length(key)!=1L || !grepl('^[a-f0-9]{64}$',key)) return('')
  key
}

kaanon_register_chord_chain <- function(session,source) {
  key <- digest::digest(paste(session$token,tempfile()),algo='sha256')
  assign(key,source,envir=.kaanon_chord_chain_sessions)
  session$onSessionEnded(function() {
    source(NULL)
    if(exists(key,envir=.kaanon_chord_chain_sessions,inherits=FALSE))
      rm(list=key,envir=.kaanon_chord_chain_sessions)
  })
  key
}

kaanon_chord_chain_session <- function(key) {
  if(nzchar(key)) get0(key,envir=.kaanon_chord_chain_sessions,inherits=FALSE)
}

kaanon_character_labels <- function(values,n,bright_to_dark) {
  values <- unlist(values,use.names=FALSE)
  if(length(values)!=101L || !is.numeric(values) || any(!is.finite(values)) ||
      any(values<0 | values>1)) values <- seq(1,0,length.out=101L)
  if(n<1L) return(character())
  positions <- if(n==1L) 0 else seq(0,1,length.out=n)
  brightness <- approx(seq(0,1,length.out=length(values)),values,xout=positions)$y
  bright_to_dark[1L+floor((1-brightness)*(length(bright_to_dark)-1L)+0.5)]
}

kaanon_character_curve_ui <- function() {
  svg <- function(tag,...) htmltools::tag(tag,list(...))
  div(class='card compact-card',
    h4('Sointuluonnehdintakäyrä'),
    checkboxInput('kaanon_use_character_curve','Ohjaa sointuluonnehdintoja käyrällä',TRUE),
    p(id='kaanon-character-help','Piirrä vetämällä. Näppäimistöllä siirry vasemmalle tai oikealle ja muuta valoisuutta ylä- tai alanuolella. Käyräohjaus hakee uuden soinnun jokaiselle tapahtumalle.'),
    svg('svg',id='kaanon-character-plot',viewBox='0 0 784 204',tabindex='0',
      role='group','aria-label'='Sointuluonnehdintakäyrä',
      'aria-describedby'='kaanon-character-help kaanon-character-value',
      style='display:block;width:100%;max-width:980px;touch-action:none',
      svg('rect',x=112,y=14,width=650,height=152,fill='#f7f9fc',stroke='#64748b'),
      lapply(c(52,90,128),function(y) svg('line',x1=112,x2=762,y1=y,y2=y,stroke='#cbd5e1')),
      svg('text',x=103,y=19,'text-anchor'='end',fill='#24384b','1 · valoisa'),
      svg('text',x=103,y=95,'text-anchor'='end',fill='#24384b','0,5'),
      svg('text',x=103,y=171,'text-anchor'='end',fill='#24384b','0 · tumma'),
      svg('text',x=112,y=190,fill='#24384b','Ensimmäinen sointu'),
      svg('text',x=762,y=190,'text-anchor'='end',fill='#24384b','Viimeinen sointu'),
      svg('polyline',points='112,14 762,166',fill='none',stroke='#1855a1','stroke-width'=3),
      svg('circle',cx=112,cy=14,r=4,fill='#1855a1'),
      svg('rect',class='kaanon-curve-area',x=104,y=6,width=666,height=168,fill='transparent',
        style='cursor:crosshair')),
    tags$button(id='kaanon-character-reset',type='button',class='btn btn-default','Palauta oletuskäyrä'),
    tags$span(id='kaanon-character-value',style='margin-left:1em','0 % · 1,00'),
    tags$script(src='chord-character-curve.js'))
}

kaanon_chord_chain_ui <- function(key) {
  if(is.null(kaanon_chord_chain_session(key)))
    return(fluidPage(p('Avaa ChordChain Kaanonketjun välilehdeltä.')))
  tryCatch({
    engine <- kaanon_chord_chain_engine()
    workflow <- htmltools::tagQuery(engine$ui)$find('#label_guidance_matrix')
    if(workflow$length()!=1L) stop('ChordChainin luonnehdintavalintaa ei tunnistettu.')
    htmltools::tagList(
      div(class='container-fluid',
        checkboxInput('kaanon_use_selected','Käytä valittua kaanonratkaisua ChordChainin syötteenä',TRUE),
        textOutput('kaanon_source_status'),
        uiOutput('kaanon_combined_download')),
      workflow$parent()$replaceWith(kaanon_character_curve_ui())$allTags())
  },error=function(e) fluidPage(p(conditionMessage(e))))
}

kaanon_chord_chain_source <- function(solution,index,time,tempo,rhythm=NULL) {
  if(length(time)!=2L || any(!is.finite(time)) || any(time<=0)) time <- c(4,4)
  if(length(tempo)!=1L || !is.finite(tempo) || tempo<=0) tempo <- 60
  ppq <- 480L
  notes <- solution$notes
  grid <- switch(if(is.null(rhythm)) 'sixteenth' else rhythm,
    sixteenth=ppq/4,eighth=ppq/2,original=1,ppq/4)
  snap <- function(x) floor(x*ppq/grid+0.5)*grid
  starts <- snap(notes$onset)
  ends <- pmax(starts+grid,snap(notes$onset+notes$duration))
  merged <- 0L
  if(grid>1) {
    # When attacks collide within one voice, keep the longest source note.
    order_notes <- order(notes$voice,starts,-notes$duration,notes$onset)
    keep <- order_notes[!duplicated(data.frame(voice=notes$voice[order_notes],
      start=starts[order_notes]))]
    merged <- nrow(notes)-length(keep)
    notes <- notes[keep,,drop=FALSE]
    starts <- starts[keep]
    ends <- ends[keep]
    next_start <- c(starts[-1L],Inf)
    same_voice <- notes$voice==c(notes$voice[-1L],NA)
    ends <- pmin(ends,ifelse(!is.na(same_voice) & same_voice,next_start,Inf))
    notes$onset <- starts/ppq
    notes$duration <- (ends-starts)/ppq
  }
  edges <- sort(unique(c(starts,ends)))
  ticks <- head(edges,-1L)
  pitches <- lapply(ticks,function(tick) sort(unique(notes$pitch[starts<=tick & ends>tick])))
  sounding <- lengths(pitches)>0L
  starts_chord <- ticks[sounding]
  ends_chord <- tail(edges,-1L)[sounding]
  pitches <- pitches[sounding]
  melody <- data.frame(index=seq_along(pitches),tick=starts_chord,start_tick=starts_chord,
    end_tick=ends_chord,midi=vapply(pitches,max,numeric(1)),duration_ticks=ends_chord-starts_chord,
    start_beats=starts_chord/ppq,dur_beats=(ends_chord-starts_chord)/ppq,
    ts_beats=time[1],ts_beat_type=time[2],ppq=ppq,tempo_bpm=tempo,
    n_onset_notes=lengths(pitches))
  melody$pc <- melody$midi %% 12L
  melody$melody_midis <- I(pitches)
  melody$melody_pcs <- I(lapply(pitches,function(p) sort(unique(p %% 12L))))
  melody$melody_end_ticks <- I(Map(rep,ends_chord,lengths(pitches)))
  notes$start_tick <- starts
  notes$end_tick <- ends
  list(index=index,melody=melody,notes=notes,time=time,tempo=tempo,ppq=ppq,
    rhythm=if(grid==1) 'alkuperäinen ajoitus' else paste0('rytmiruudukko 1/',4*ppq/grid),
    merged=merged)
}

# Adapt the three top-level input reactives of v2.61. Its UI and harmonization
# actions stay in their own Shiny session, with their original IDs and scripts.
kaanon_attach_chord_chain <- function(server,bridge) {
  parts <- as.list(body(server))
  hooks <- list(
    current_melody_path=quote(if(kaanon_source_enabled()) return(kaanon_source_path())),
    current_melody_label=quote(if(kaanon_source_enabled()) {
      source <- kaanon_current_source()
      return(if(is.null(source)) "ei kaanonratkaisua" else paste("Kaanonratkaisu",source$index))
    }),
    parser_debug_data=quote(if(kaanon_source_enabled()) {
      source <- kaanon_current_source()
      if(is.null(source)) return(NULL)
      return(list(format="Kaanonketju",melody=utils::head(source$melody,60L)))
    }))
  for(name in names(hooks)) {
    at <- which(vapply(parts,function(part)
      is.call(part) && identical(part[[1L]],quote(`<-`)) && identical(part[[2L]],as.name(name)),
      logical(1)))
    if(length(at)!=1L || !identical(parts[[at]][[3L]][[1L]],quote(reactive)))
      stop('ChordChainin liitäntää ei tunnistettu: ',name)
    original <- parts[[at]][[3L]][[2L]]
    parts[[at]][[3L]][[2L]] <- as.call(append(as.list(original),list(hooks[[name]]),after=1L))
  }
  # Replace the native label-selection branch, so the curve is sampled at
  # generation time against the actual length of the current melody.
  action <- which(vapply(parts,function(part)
    is.call(part) && identical(part[[1L]],quote(`<-`)) &&
      identical(part[[2L]],quote(harmonize_melody_action)),logical(1)))
  generator <- which(vapply(parts,function(part)
    is.call(part) && identical(part[[1L]],quote(`<-`)) &&
      identical(part[[2L]],quote(generate_chord_chain_result)),logical(1)))
  if(length(action)!=1L || length(generator)!=1L)
    stop('ChordChainin luonnehdintakäyrän liitäntää ei tunnistettu.')
  steps <- as.list(parts[[action]][[3L]][[3L]])
  label_step <- which(vapply(steps,function(step)
    is.call(step) && identical(step[[1L]],quote(`if`)) &&
      identical(step[[2L]],quote(isTRUE(input$use_label_guidance))),logical(1)))
  if(length(label_step)!=1L) stop('ChordChainin luonnehdintaohjausta ei tunnistettu.')
  steps[[label_step]] <- substitute(
    if(kaanon_curve_enabled()) label_sequence <- kaanon_curve_labels(nrow(melody_df))
    else native_selection,list(native_selection=steps[[label_step]]))
  parts[[action]][[3L]][[3L]] <- as.call(steps)

  steps <- as.list(parts[[generator]][[3L]][[3L]])
  harmony <- length(steps)
  if(!identical(steps[[harmony]][[1L]],quote(harmonize_melody_v15)))
    stop('ChordChainin sointuhakua ei tunnistettu.')
  call <- as.list(steps[[harmony]])
  call$hold_chord_when_melody_pc_present <- substitute(!kaanon_curve_enabled() && native,
    list(native=call$hold_chord_when_melody_pc_present))
  call$short_note_indices <- substitute(if(kaanon_curve_enabled()) integer() else native,
    list(native=call$short_note_indices))
  call$allowed_labels <- quote(if(kaanon_curve_enabled()) character() else allowed_random_labels)
  steps[[harmony]] <- as.call(call)
  parts[[generator]][[3L]][[3L]] <- as.call(steps)

  settings <- which(vapply(parts,function(part)
    is.call(part) && identical(part[[1L]],quote(`<-`)) && identical(part[[2L]],quote(settings_file)),
    logical(1)))
  if(length(settings)!=1L) stop('ChordChainin asetustiedoston liitäntää ei tunnistettu.')
  parts[[settings]][[3L]] <- quote(kaanon_settings_file)
  parts[[length(parts)+1L]] <- quote(kaanon_bind_combined_export(
    input,output,session,rv,transposed_current_result,transposed_effective_melody,
    chain_transposition,build_midi_export_notes,build_orchestration_export_notes))
  body(server) <- as.call(parts)
  environment(server) <- bridge
  server
}

kaanon_chord_chain_server <- function(key,input,output,session,title) {
  force(title)
  source <- kaanon_chord_chain_session(key)
  if(is.null(source)) return(invisible(NULL))
  engine <- tryCatch(kaanon_chord_chain_engine(),error=function(e) NULL)
  if(is.null(engine)) return(invisible(NULL))
  bridge <- new.env(parent=engine)
  bridge$kaanon_settings_file <- .kaanon_option('kaanon.chordchain_settings_file',
    .kaanon_existing_settings(file.path(.kaanon_root,'.kaanon-chordchain-settings.rds')))
  bridge$kaanon_curve_enabled <- function() !identical(input$kaanon_use_character_curve,FALSE)
  bridge$kaanon_curve_labels <- function(n)
    kaanon_character_labels(input$browser_kaanon_character_curve,n,engine$SointuluonnehdintaMatriisinJarjestys)
  bridge$kaanon_current_source <- source
  bridge$kaanon_source_enabled <- function() !identical(input$kaanon_use_selected,FALSE)

  # ChordChain identifies results by input path. Give each selection its own
  # existing path, and resolve it to the full polyphonic timeline in memory.
  marker <- NULL
  bridge$kaanon_source_path <- reactive({
    selected <- source()
    if(!is.null(marker)) unlink(marker)
    marker <<- NULL
    if(is.null(selected)) return('')
    marker <<- tempfile('kaanon-')
    if(!file.create(marker)) stop('Kaanonratkaisun siirto ChordChainiin epäonnistui.')
    normalizePath(marker)
  })
  session$onSessionEnded(function() if(!is.null(marker)) unlink(marker))
  bridge$load_melody_file <- function(full_path,source_name=full_path,musicxml_part_id=NULL) {
    if(bridge$kaanon_source_enabled() && identical(full_path,bridge$kaanon_source_path()))
      return(source()$melody)
    engine$load_melody_file(full_path,source_name,musicxml_part_id)
  }
  output$kaanon_source_status <- renderText({
    if(!bridge$kaanon_source_enabled()) return('Syöte valitaan ChordChainissa.')
    selected <- source()
    if(is.null(selected)) return('Muodosta ensin ratkaisu Kaanon-välilehdellä.')
    paste('Syöte: kaanonratkaisu',selected$index,'·',
      length(unique(selected$notes$voice)),'ääntä ·',nrow(selected$melody),'soivaa jaksoa ·',
      paste0(selected$rhythm,'.'),
      if(selected$merged>0L) paste('Samalle ruudulle osuneita säveliä karsittiin',selected$merged) else '')
  })
  bridge$kaanon_bind_combined_export <- function(input,output,session,rv,current,melody,
      transposition,export_notes,orchestrate) {
    ready <- reactive({
      bridge$kaanon_source_enabled() && !is.null(source()) &&
        identical(rv$melody_result_path,bridge$kaanon_source_path()) && length(current()$chain)>0L
    })
    output$kaanon_combined_download <- renderUI({
      if(ready()) downloadButton('kaanon_combined_midi','Lataa kaanon ja ChordChain (MIDI)')
    })
    output$kaanon_combined_midi <- downloadHandler(filename=function() paste0(sub(' ','-',tolower(title),fixed=TRUE),'.mid'),
      contentType='audio/midi',content=function(file) {
        req(ready())
        selected <- source()
        generated <- export_notes()
        generated <- Filter(function(note)
          !identical(note$part,'melody') || isTRUE(note$fitted_melody),generated)
        mode <- if(is.null(input$orchestration_mode)) 'basic' else input$orchestration_mode
        if(!identical(mode,'basic')) generated <- orchestrate(generated,mode,
          target_arc=current()$target_arc,prefer_light_woodwinds_strings=isTRUE(input$prefer_light_woodwinds_strings))
        notes <- selected$notes
        shift <- transposition()
        program <- engine$instrument_to_program(input$melody_instrument)
        canon <- lapply(seq_len(nrow(notes)),function(i)
          list(midi=max(0L,min(127L,notes$pitch[i]+shift)),start_tick=notes$start_tick[i],
            end_tick=notes$end_tick[i],track_name=paste('Kaanonmelodia',notes$voice[i]),program=program))
        tempo <- if(is.null(input$tempo)) selected$tempo else input$tempo
        meta <- engine$midi_export_score_metadata(melody(),input$score_key_signature)
        engine$write_midi_file_multitrack(file,c(canon,generated),tempo_bpm=tempo,
          ppq=selected$ppq,title=title,beats=meta$beats,beat_type=meta$beat_type,
          key_fifths=meta$fifths,key_mode=meta$mode,
          tie_repeated_harmony_tones=isTRUE(input$midi_tie_repeated_chord_tones),
          tie_tolerance_ticks=as.integer(max(1L,round(selected$ppq/2))))
      })
  }
  adapted <- kaanon_attach_chord_chain(engine$server,bridge)
  adapted(input,output,session)
}

# Use the same ID order and A/B classification as ChordChain.
kaanon_onset_theory <- local({
  cached_path <- NULL
  cached <- NULL
  function() {
    root <- dirname(normalizePath(kaanon_chord_chain_path(),mustWork=FALSE))
    if(!identical(root,cached_path)) {
      core <- file.path(root,'R','music_theory_core.R')
      if(!file.exists(core)) stop('ChordChainin joukkoluokkataulukkoa ei löydy.')
      theory <- new.env(parent=baseenv())
      theory$.app_dir <- root
      source(core,local=theory)
      lookup <- rep(NA_character_,4096L)
      for(size in 1:4) for(pcs in combn(0:11,size,simplify=FALSE)) {
        id <- theory$fnid(pcs)
        if(length(id)) lookup[1L+sum(bitwShiftL(1L,pcs))] <- theory$Fortes[id]
      }
      cached <<- list(fortes=theory$Fortes,lookup=lookup)
      cached_path <<- root
    }
    cached
  }
})

kaanon_onset_class_ids <- function(text,fortes) {
  text <- sub('^[cC]\\s*\\((.*)\\)$','\\1',trimws(text),perl=TRUE)
  text <- gsub('\\s*:\\s*',':',text,perl=TRUE)
  tokens <- strsplit(trimws(text),'[,[:space:]]+')[[1L]]
  tokens <- tokens[nzchar(tokens)]
  if(!length(tokens)) stop('Anna vähintään yksi sallittu ID tai Forte-tunnus.')
  tokens <- toupper(gsub('^["\x27]|["\x27]$','',tokens))
  ids <- lapply(tokens,function(token) {
    if(grepl('^[0-9]+(:[0-9]+)?$',token)) {
      ends <- as.numeric(strsplit(token,':',fixed=TRUE)[[1L]])
      if(all(is.finite(ends) & ends>=1 & ends<=length(fortes)))
        return(seq.int(ends[1L],tail(ends,1L)))
    } else {
      id <- match(token,toupper(fortes))
      if(!is.na(id)) return(id)
    }
    stop('Tuntematon joukkoluokka: ',token)
  })
  unique(unlist(ids,use.names=FALSE))
}
