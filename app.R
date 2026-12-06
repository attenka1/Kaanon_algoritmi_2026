library(shiny)
source('R/kaanon.R')
source('R/settings.R')
source('R/chord_chain.R')
app_title <- 'Kaanonketju 1.0B'
kaanon_ui <- function() {
  saved <- kaanon_load_settings()
  factor_ids <- names(kaanon_rhythm_factors())
  sidebarLayout(sidebarPanel(
    fileInput('file','MIDI tai MusicXML',accept=c('.mid','.midi','.xml','.musicxml','.mxl')),
    actionButton('run','Muodosta ratkaisut',class='btn-primary'),
    actionButton('stop_search','Pysäytä generointi'),
    actionButton('resume_search','Jatka pysäytettyä hakua'),
    tags$details(tags$summary('Tallennetut haut'),
      selectInput('saved_search','Haku',choices=character()),
      actionButton('restore_search','Avaa tallennettu haku'),
      actionButton('clear_results','Tyhjennä tulosnäkymä'),
      checkboxInput('restore_latest_search','Avaa uusin haku käynnistyksessä',saved$restore_latest_search)),
    textInput('source_voices','Syötteen äänet (tyhjä = kaikki)',saved$source_voices),
    checkboxInput('counterpoint_chain','Neliääninen kontrapunktiketju',saved$counterpoint_chain),
    conditionalPanel('input.counterpoint_chain',
      checkboxInput('chain_direct','Jatka ketjua haun aikana',saved$chain_direct),
      conditionalPanel('input.chain_direct',
        helpText('Muodosta ratkaisut etsii ketjun suoraan. Sävelmäärä on toive, ja kutakin liitosta varten kokeillaan enintään viittä kelvollista jatkoa.')),
      numericInput('chain_segments','Jaksoja ketjussa',saved$chain_segments,min=2,step=1),
      checkboxInput('variable_chain_voices','Salli yli neljä yhtäaikaista ääntä liitoksissa',saved$variable_chain_voices),
      conditionalPanel('!input.variable_chain_voices',
        checkboxInput('join_in_rests','Salli liitokset äänten taukoihin',saved$join_in_rests)),
      selectInput('chain_direction','Sävelmäärä nelikosta toiseen',
        c('Vapaa'='any','Kasvava'='increasing','Vähenevä'='decreasing'),selected=saved$chain_direction),
      conditionalPanel('!input.chain_direct',
        numericInput('chain_bank_size','Ratkaisupankin enimmäiskoko',saved$chain_bank_size,min=1,step=1),
        helpText('Muodosta ratkaisut hakee nelikoita eri aloitusvarianteilla vuorotellen.'),
        if(.Platform$OS.type!='windows') numericInput('chain_workers','Rinnakkaisia liitostarkistajia',
          saved$chain_workers,min=1,max=32,step=1),
        numericInput('chain_per_transition','Säilytä ratkaisuja kutakin varianttisiirtymää kohti',
        saved$chain_per_transition,min=1,step=1),
        actionButton('build_chain','Ketjuta pankin ratkaisut'),
        actionButton('extend_bank','Etsi jatkonelikot'),
        actionButton('show_chain_bank','Näytä ratkaisupankki'))),
    conditionalPanel('!input.counterpoint_chain',
      checkboxInput('phrase_chain','Säkeet peräkkäisinä kaksiäänisinä kaanoneina',saved$phrase_chain)),
    conditionalPanel('input.phrase_chain && !input.counterpoint_chain',
      numericInput('phrase_bars','Tahteja säejaksossa',saved$phrase_bars,min=1,step=1),
      checkboxInput('phrase_same_interval','Sama alkuintervalli kaikissa säkeissä',saved$phrase_same_interval),
      numericInput('phrase_errors','Sallittuja harmoniavirheitä kussakin säkeessä',saved$phrase_errors,min=0,step=1),
      helpText('Valitse yksi syötemelodia. Alkuintervalli voidaan pitää samana tai valita jokaiselle säkeelle erikseen transpositiolistasta. Sisääntuloviive ja muut sallitut muunnokset voivat vaihdella. Jos vastaääni jatkuu säejaksoa pidemmälle, seuraavan säkeen alku siirretään seuraavalle vapaalle tahtirajalle.')),
    conditionalPanel('!input.phrase_chain || input.counterpoint_chain',
    checkboxInput('single','Koko melodia yhtenä teemana',saved$single),
    conditionalPanel('!input.single',numericInput('bars','Tahteja teemajaksossa',saved$bars,min=1,step=1)),
    checkboxInput('random_theme_order','Arvo haun alun teemajärjestys',saved$random_theme_order),
    checkboxInput('random_pair_order','Arvo pariehdokkaiden kokeilujärjestys',saved$random_pair_order),
    checkboxInput('timing_class_pruning','Karsi liian lyhyet yhteissoinnit ajoitusluokittain',
      saved$timing_class_pruning),
    conditionalPanel('!input.counterpoint_chain',
    selectInput('mode','Haku',c('Kaanon'='canon','Eri teemojen kontrapunkti'='counterpoint'),selected=saved$mode),
    selectInput('voices','Äänimäärä',2:4,selected=saved$voices)),
    helpText('Äänimäärä tarkoittaa erillisiä teemoja: samanaikainen unisono- tai oktaavikaksinnus ei täytä lisä-äänen paikkaa.'),
    ),
    checkboxGroupInput('forms','Teemavariaatiot (O on aina mukana)',c('I','R','RI'),selected=saved$forms),
    checkboxGroupInput('factors','Rytmikertoimet',
      setNames(factor_ids,sub('0.5','1/2',factor_ids,fixed=TRUE)),
      selected=saved$factors),
    numericInput('delay_min','Pienin sisääntuloviive (neljasosia)',saved$delay_min,min=0,step=0.25),
    numericInput('delay_max','Suurin sisääntuloviive',saved$delay_max,min=0,step=0.25),
    numericInput('delay_step','Viiveiden askel',saved$delay_step,min=0.01,step=0.25),
    textInput('transpositions','Transpositiot puolisävelaskelina',saved$transpositions),
    numericInput('low','Äänialan alaraja (MIDI)',saved$low,min=0,max=127),
    numericInput('high','Äänialan yläraja (MIDI)',saved$high,min=0,max=127),
    numericInput('overlap','Kaikkien äänten vähimmäispäällekkäisyys (neljasosia)',saved$overlap,min=0),
    numericInput('min_pair_notes','Yhteissoivia nuotteja vähintään kummassakin äänessä',
      saved$min_pair_notes,min=0,step=1),
    helpText('Raja tarkistetaan jokaiselle ääniparille. Nuotti lasketaan kerran, jos se soi osan kestostaan toisen äänen kanssa. 0 poistaa vaatimuksen.'),
    numericInput('min_sonorities','Yhteissointien vähimmäismäärä',saved$min_sonorities,min=0,step=1),
    conditionalPanel('input.counterpoint_chain || input.voices != 2',
      selectInput('sonority_mode','Yhteissointien laskutapa',
        c('Intervalliparit'='intervals','Kaikkien äänten soinnut'='chords'),selected=saved$sonority_mode)),
    helpText('Kaksiäänisessä lasketaan soivat nuottiparit. Useammassa äänessä voit laskea kaikki intervalliparit tai kaikkien äänten soinnut. Uusi nuotti muodostaa uuden yhteissoinnin myös pidetyn sävelen kanssa. 0 poistaa lukumäärärajan.'),
    checkboxInput('allow_weak_steps','Salli epäiskujen intervallit asteikkoliikkeessä',saved$allow_weak_steps),
    conditionalPanel("input.allow_weak_steps || ((input.counterpoint_chain || (!input.phrase_chain && input.voices == '4')) && input.onset_harmony && input.onset_strong_only)",
      selectInput('metric_mode','Epäiskujen määritys',c('Automaattisesti syötteen tahtilajista'='auto','Oma vahvojen iskujen väli'='manual'),selected=saved$metric_mode),
      conditionalPanel("input.metric_mode == 'manual'",numericInput('strong_beat_period','Vahvojen iskujen väli (neljäsosia)',saved$strong_beat_period,min=0.125,step=0.5)),
      helpText('Automaattisesti: 4/4-tahtilajissa vahvat iskut ovat 1 ja 3. 3/4- ja 3/8-tahtilajissa vahva isku on 1.'),
      conditionalPanel('input.allow_weak_steps',
        helpText('Epäiskuilla sallitaan dissonanssi, jos jompikumpi ääni liikkuu säveleen ja siitä pois 1–2 puolisävelaskelta samaan suuntaan ilman taukoja. Rinnakkaisliikkeiden kielto säilyy erillisenä.'))),
    checkboxInput('parallels','Kiellä rinnakkaiset kvintit ja oktaavit',saved$parallels),
    checkboxInput('crossing','Kiellä äänten risteäminen (1 = ylin)',saved$crossing),
    checkboxInput('forbid_same_motion','Kiellä sama teema yhtä aikaa eri korkeuksilta',saved$forbid_same_motion),
    conditionalPanel('input.forbid_same_motion',
      helpText('Kielto koskee teemavariantteja, joiden kaikkien nuottien alut ja kestot vastaavat toisiaan ja sävelkorkeudet eroavat samalla transpositiolla.')),
    conditionalPanel("input.counterpoint_chain || (!input.phrase_chain && input.mode == 'counterpoint')",
      checkboxInput('distinct_themes','Vaadi jokaiselle äänelle eri teemajakso',saved$distinct_themes)),
    numericInput('leap','Suurin melodinen hyppy (puolisävelaskelia)',saved$leap,min=0),
    conditionalPanel('!input.phrase_chain || input.counterpoint_chain',
      numericInput('errors','Sallittuja harmoniavirheitä (joukkoluokkatilassa per ankkuripari)',saved$errors,min=0,step=1),
      conditionalPanel("input.counterpoint_chain || input.voices == '4'",
        helpText('3-1-sointi on kielletty myös epäiskuilla. Kokosävelaskelen välinen sävelluokka ei saa soida toisessa äänessä uuden sävelen alkaessa.'),
        checkboxInput('onset_harmony','Tarkista nelikon alukkeiden joukkoluokat',saved$onset_harmony),
        conditionalPanel('input.onset_harmony',
          textInput('onset_classes','Sallitut joukkoluokat (ID:t tai Forte-tunnukset)',saved$onset_classes),
          textOutput('onset_class_preview'),
          numericInput('onset_errors','Sallittuja yhteissointivirheitä nelikossa',saved$onset_errors,min=0,step=1),
          selectInput('onset_tolerance_ticks','Alukkeiden toleranssi (MIDI-tikkiä)',
            choices=0:3,selected=saved$onset_tolerance_ticks),
          helpText('MIDI-syötteessä näin lähellä alkavat nuotit ryhmitellään yhteen aluketarkistuksessa. Toisto ja vienti käyttävät nuottien alkuperäistä ajoitusta.'),
          checkboxInput('onset_strong_only','Tarkista nelikon joukkoluokat vain vahvoilla iskuilla',saved$onset_strong_only),
          helpText('Vain samalla hetkellä alkavat nuotit muodostavat tarkistettavan joukon. Yhdestä kielletystä joukosta tulee yksi virhe.')))),
    checkboxInput('repair','Korjaa sävelkorkeuksia',saved$repair),
    conditionalPanel('input.repair',
      selectInput('repair_mode','Korjaustapa',c('Yhteinen lähdeteema: tiukka kaanon'='strict','Äänet erikseen: vapaa kontrapunkti'='free'),selected=saved$repair_mode),
      numericInput('shift','Suurin sävelmuutos (puolisävelaskelia)',saved$shift,min=1),
      numericInput('changes','Enintään muutettuja lähdesäveliä',saved$changes,min=1),
      numericInput('nodes','Korjaushaun tiloja / ehdokas',saved$nodes,min=1)),
    checkboxInput('search_no_limit','Ei kokonaisaikarajaa',saved$search_no_limit),
    conditionalPanel('!input.search_no_limit',
      numericInput('seconds','Haun aikaraja (sekuntia)',saved$seconds,min=1,max=600)),
    numericInput('candidates','Enintään kokonaisia ehdokkaita',saved$candidates,min=1),
    numericInput('results','Näytä enintään parasta ratkaisua',saved$results,min=1),
    selectInput('ranking','Hyvyysjärjestyksen painotus',
      c('Säilytä teema mahdollisimman tarkasti'='balanced',
        'Suosi konsonoivaa yhteissointia'='consonance',
        'Suosi pitkää kaikkien äänten yhteissointia'='overlap'),selected=saved$ranking),
    helpText('Kaikissa järjestyksissä vähemmän harmoniavirheitä on ensin. Painotus ratkaisee sen jälkeen. Valitse painotus ennen hakua.'),
    checkboxInput('stop_after_results','Pysäytä, kun enimmäismäärä ratkaisuja on löytynyt',saved$stop_after_results),
    conditionalPanel("(input.counterpoint_chain || (!input.phrase_chain && input.voices == '4')) && !input.repair && (input.mode == 'counterpoint' || input.onset_harmony) && !input.counterpoint_chain",
      checkboxInput('survey_pairs_first','Kartoita kaikki parit ennen jatkohakua',saved$survey_pairs_first),
      conditionalPanel('input.survey_pairs_first',
        helpText('Parikartoitus käydään loppuun ilman aikarajaa. Haun aikaraja alkaa vasta neljän äänen jatkohaussa.'))),
    helpText('Asetukset tallentuvat automaattisesti ja palautuvat seuraavalla käynnistyskerralla.')
  ),mainPanel(
    p('Aika-arvot mitataan neljasosina. MIDI-sävelkorkeus 60 = keski-C. Alkuperäinen syöte säilyy ennallaan.'),
    h4('Syöte'),verbatimTextOutput('input_summary'),
    h4('Haun tulos'),p('Haun aikana mittari näyttää vaiheen, ajan, nykyisen lähtöteeman, tutkitut ehdokkaat ja ratkaisujen määrän. Palkki näyttää käytetyn ajan osuuden, kun aikaraja on käytössä.'),p('Haku vuorottelee lähtöteemojen välillä ja etsii ensin ilman sävelkorjauksia toimivat vaihtoehdot. Korjausaika jaetaan sen jälkeen ehdokkaiden kesken. Aikaraja voi jättää haun kesken.'),verbatimTextOutput('status'),textOutput('summary_preview'),tableOutput('summary'),
    uiOutput('bank_variant_coverage'),
    tags$details(tags$summary('Miksi ratkaisuja ei löytynyt? / Haun diagnostiikka'),
      verbatimTextOutput('debug_info'),downloadButton('debug_download','Lataa debugraportti')),
    selectizeInput('selected','Tarkasteltava ratkaisu',choices=character(),
      options=list(maxOptions=100L)),
    numericInput('playback_tempo','Esikuuntelun tempo (neljäsosaa/min)',saved$playback_tempo,min=10,max=300,step=1),
    selectInput('canon_gm_program','Toiston General MIDI -soitin',
      c('Jouset'='48','Hitaat jouset'='49','Viulu'='40','Sello'='42',
        'Piano'='0','Huilu'='73','Klarinetti'='71','Kuoro'='52'),
      selected='48'),
    tags$button(id='canon_play',type='button',class='btn btn-primary',disabled=NA,'Soita ratkaisu'),
    tags$button(id='canon_stop',type='button',class='btn btn-default',disabled=NA,'Pysäytä'),
    tags$span(id='canon_play_status',role='status'),
    tags$div(hidden=NA,textOutput('canon_play_data')),
    tableOutput('settings'),tableOutput('changes'),tableOutput('errors_table'),
    plotOutput('piano',height='350px'),
    selectInput('chord_chain_rhythm','ChordChainin rytmitarkkuus',
      c('1/16 – perusaika-arvot'='sixteenth','1/8 – väljempi rytmi'='eighth',
        'Alkuperäinen ajoitus'='original')),
    actionButton('open_chord_chain','Siirry ChordChainiin'),
    h4('Vienti: parhaat ratkaisut hyvyysjärjestyksessä'),
    numericInput('export_best','Vie enintään näin monta parasta ratkaisua',saved$export_best,min=1,step=1),
    textOutput('export_summary'),
    checkboxInput('merge_duplicates','Kirjoita samanaikaiset identtiset äänet vain kerran',saved$merge_duplicates),
    conditionalPanel('input.merge_duplicates',
      checkboxInput('merge_octaves','Yhdistä myös samanaikaiset oktaavikahdennukset',saved$merge_octaves)),
    helpText('Yhdistetään vain koko säveljonoltaan ja rytmiltään vastaavat äänet samalla alkuajalla. Pienempiääninen alivariantti säilyy. Haun pisteytys perustuu alkuperäiseen äänimäärään.'),
    p('Jos haluat parhaat koko tutkitusta joukosta, jätä ratkaisumäärään pysäyttävä valinta pois päältä. Nopeasti pysäytetty haku vertailee vain siihen mennessä löytyneitä ratkaisuja.'),
    numericInput('out_num','Tahtilajin osoittaja',saved$out_num,min=1),
    selectInput('out_den','Tahtilajin nimittaja',c(2,4,8,16),selected=saved$out_den),
    numericInput('tempo','Tempo (neljasosia/min)',saved$tempo,min=10,max=300),
    numericInput('gap','Tauon pituus ratkaisujen välissä (tahteja)',saved$gap,min=0),
    downloadButton('midi','Lataa MIDI'),downloadButton('xml','Lataa MusicXML'),
    downloadButton('report','Lataa raportti'),
    br(),br(),actionButton('save_xml_local','Tallenna MusicXML projektikansioon'),
    textOutput('saved_xml_path'),
    p('Korjaushaku on heuristinen. Aikarajaan päättyminen ei tarkoita, ettei ratkaisua olisi olemassa. MusicXML-vienti käyttää kromaattisesti valittuja sävelnimiä; alkuperäisiä enharmonisia kirjoitusasuja ei vielä säilytetä.')
  ))
}
ui <- function(request) {
  key <- kaanon_chord_chain_key(request$QUERY_STRING)
  if(!is.null(key)) return(kaanon_chord_chain_ui(key))
  fluidPage(tags$head(tags$style(HTML('
    .shiny-progress-notification {
      display: flex;
      flex-direction: column;
      height: min(330px, 65vh);
    }
    .shiny-progress-notification .progress { flex-shrink: 0; }
    .shiny-progress-notification .progress-text {
      flex: 1;
      min-height: 0;
      overflow-y: auto;
      scrollbar-gutter: stable;
    }
    .shiny-progress-notification .progress-message,
    .shiny-progress-notification .progress-detail { display: block; }
    .shiny-progress-notification .progress-detail { white-space: pre-line; }
  '))),tags$script(src='canon-gm/spessasynth/chordchain-soundfont.min.js'),
    tags$script(src='canon-playback.js'),titlePanel(app_title),tabsetPanel(id='workflow',
    tabPanel('1. Kaanon',value='canon',kaanon_ui()),
    tabPanel('2. ChordChain',value='chord_chain',uiOutput('chord_chain_frame'))))
}

server <- function(input,output,session) {
  # Odota koko lomaketta ennen ensimmaista tallennusta. Tyhja forms/factors on sallittu.
  setting_ids <- names(kaanon_setting_defaults())
  scalar_ids <- setdiff(setting_ids,c('forms','factors'))
  last_settings <- NULL
  observe({
    values <- setNames(lapply(setting_ids,function(id) input[[id]]),setting_ids)
    if(any(vapply(values[scalar_ids],is.null,logical(1)))) return()
    values$forms <- as.character(values$forms)
    values$factors <- as.character(values$factors)
    if(identical(values,last_settings)) return()
    tryCatch({
      kaanon_save_settings(values)
      last_settings <<- values
    },error=function(e) showNotification('Asetuksia ei voitu tallentaa levylle.',type='error'))
  },priority=100)

  parse_numbers <- function(s) {
    x <- suppressWarnings(as.numeric(trimws(strsplit(s,',',fixed=TRUE)[[1]])))
    validate(need(length(x)>0 && all(is.finite(x)),'Anna pilkuilla erotetut luvut.')); x
  }
  archived_upload <- reactiveVal(NULL)
  current_upload <- reactive(if(is.null(input$file)) archived_upload() else input$file)
  loaded <- reactive({
    upload <- current_upload()
    req(!is.null(upload))
    # Shiny tallentaa liitteen ilman paatetta: sailyta muoto lukijaa varten.
    ext <- tools::file_ext(upload$name); p <- tempfile(fileext=paste0('.',ext))
    on.exit(unlink(p)); file.copy(upload$datapath,p)
    selection <- input$source_voices
    vs <- if(!is.null(selection) && nzchar(trimws(selection))) parse_numbers(selection)
    kaanon_read(p,vs)
  })
  output$input_summary <- renderPrint({
    a <- loaded(); t <- kaanon_themes(a,if(!isTRUE(input$counterpoint_chain) && isTRUE(input$phrase_chain)) input$phrase_bars else if(isTRUE(input$single)) NULL else input$bars)
    cat(current_upload()$name,'\n')
    cat(nrow(a$notes),'nuottia;',length(t),'teemaa; aanet',paste(unique(a$notes$voice),collapse=', '),'\n')
    if(!is.null(a$midi_ppq)) cat('MIDI-tikkejä neljäsosaa kohti:',a$midi_ppq,'\n')
    cat('Tahtilajit:',paste(unique(paste(a$measures$numerator,a$measures$denominator,sep='/')),collapse=', '),'\n')
    cat('Jaksojen pituudet:',paste(vapply(t,function(x)x$span,numeric(1)),collapse=', '),'neljasosaa\n')
  })
  onset_selection <- reactive({
    tryCatch({
      theory <- kaanon_onset_theory()
      ids <- kaanon_onset_class_ids(input$onset_classes,theory$fortes)
      classes <- theory$fortes[ids]
      if(any(!classes %in% theory$lookup))
        stop('Nelikon alukkeissa voi olla enintään neljän sävelluokan joukkoja.')
      list(ids=ids,classes=classes,catalog=theory$lookup)
    },error=identity)
  })
  output$onset_class_preview <- renderText({
    req(isTRUE(input$onset_harmony),isTRUE(input$counterpoint_chain) ||
      (identical(input$voices,'4') && !isTRUE(input$phrase_chain)))
    choice <- onset_selection()
    if(inherits(choice,'error')) return(conditionMessage(choice))
    paste(paste(choice$ids,choice$classes,sep=' → '),collapse=' · ')
  })
  search_seconds <- reactive(if(isTRUE(input$search_no_limit)) Inf else input$seconds)
  search_time <- function(elapsed,seconds,label='Aika')
    if(is.finite(seconds)) sprintf('%s %.0f / %.0f s',label,elapsed,seconds)
    else sprintf('%s %.0f s',label,elapsed)

  search_job <- reactiveVal(NULL)
  bank_result <- reactiveVal(NULL)
  resumable_folder <- reactiveVal(NULL)
  generation_id <- reactiveVal(0L)
  chain_view <- reactiveVal(NULL)
  extra_bank <- reactiveVal(NULL)
  archive <- getOption('kaanon.search_archive',file.path(.kaanon_root,'output','searches'))
  search_folders <- function() {
    if(!dir.exists(archive)) return(character())
    folders <- list.dirs(archive,full.names=TRUE,recursive=FALSE)
    sort(folders[file.exists(file.path(folders,'request.rds'))],decreasing=TRUE)
  }
  refresh_searches <- function(folder=NULL) {
    folders <- search_folders()
    ids <- basename(folders)
    updateSelectInput(session,'saved_search',choices=setNames(ids,ids),
      selected=if(!is.null(folder)) basename(folder) else head(ids,1L))
  }
  read_search <- function(folder,name) {
    path <- file.path(folder,name)
    if(file.exists(path)) tryCatch(readRDS(path),error=function(e) NULL)
  }

  worker_exited <- function(job) {
    pid_path <- file.path(job$folder,'pid.rds')
    if(!file.exists(pid_path)) return(as.numeric(Sys.time()-job$started,units='secs')>15)
    !isTRUE(tools::pskill(readRDS(pid_path),signal=0L))
  }
  attach_search <- function(folder,request) {
    bar <- shiny::Progress$new(session)
    bar$set(value=0,message=request$message)
    search_job(list(folder=folder,started=file.info(file.path(folder,'request.rds'))$mtime,
      progress=bar,request=request))
  }
  launch_search <- function(method,args,message,kind='main',chain_options=NULL,resume_from=NULL) {
    if(!is.null(search_job())) {
      showNotification('Haku on jo käynnissä.',type='message')
      return(invisible(FALSE))
    }
    folder <- tempfile(paste0(format(Sys.time(),'%Y-%m-%d_%H-%M-%OS6_')),tmpdir=archive)
    request <- list(method=method,args=args,message=message,kind=kind,chain_options=chain_options,
      resume_from=if(!is.null(resume_from)) basename(resume_from),
      previous=if(kind!='main') list(bank=bank_result(),extra=extra_bank(),view=chain_view(),run=generation_id()))
    tryCatch({
      dir.create(archive,mode='0700',recursive=TRUE,showWarnings=FALSE)
      dir.create(folder,mode='0700',showWarnings=FALSE)
      upload <- if(is.null(resume_from)) current_upload() else {
        previous_upload <- read_search(resume_from,'request.rds')$upload
        if(!is.null(previous_upload)) list(name=previous_upload$name,
          datapath=file.path(resume_from,previous_upload$file))
      }
      if(!is.null(upload)) {
        archived_name <- paste0('source.',tools::file_ext(basename(upload$name)))
        if(!file.copy(upload$datapath,file.path(folder,archived_name)))
          stop('Syötetiedostoa ei voitu tallentaa.')
        request$upload <- list(name=upload$name,file=archived_name)
      }
      saveRDS(request,file.path(folder,'request.tmp'))
      if(!file.rename(file.path(folder,'request.tmp'),file.path(folder,'request.rds')))
        stop('Hakupyyntöä ei voitu tallentaa.')
    },error=function(e) {
      showNotification(paste('Hakua ei käynnistetty.',conditionMessage(e)),type='error')
    })
    if(!file.exists(file.path(folder,'request.rds'))) return(invisible(FALSE))
    runner <- file.path(R.home('bin'),'Rscript')
    log <- file.path(folder,'worker.log')
    started <- tryCatch(system2(runner,shQuote(c('--vanilla',file.path(.kaanon_root,'tools','search_worker.R'),
      .kaanon_root,folder,Sys.getpid())),stdout=log,stderr=log,wait=FALSE),error=function(e) 127L)
    if(started!=0L)
      saveRDS(list(error='Hakuprosessin käynnistys epäonnistui.'),file.path(folder,'result.rds'))
    refresh_searches(folder)
    attach_search(folder,request)
    invisible(TRUE)
  }
  restore_previous_view <- function(previous) {
    if(is.null(previous)) return()
    generation_id(previous$run)
    bank_result(previous$bank)
    extra_bank(previous$extra)
    chain_view(previous$view)
  }
  recover_search <- function(folder,request,finished) {
    if(!is.null(finished$result)) {
      apply_search_result(request,finished$result,folder)
      return()
    }
    partial <- read_search(folder,'partial.rds')
    if(!is.null(partial)) {
      apply_search_result(request,partial)
      showNotification('Haku keskeytyi. Levylle tallennetut osatulokset ovat käytettävissä.',duration=NULL)
    } else {
      log <- file.path(folder,'worker.log')
      details <- if(file.exists(log)) tail(readLines(log,warn=FALSE),3L) else character()
      message <- if(!is.null(finished$error)) finished$error else
        paste(c('Hakuprosessi päättyi ilman tulosta.',details),collapse=' ')
      showNotification(message,type='error',duration=NULL)
    }
  }
  restore_search <- function(folder) {
    request <- read_search(folder,'request.rds')
    if(is.null(request)) {
      showNotification('Tallennettua hakua ei voitu lukea.',type='error')
      return()
    }
    if(!is.null(request$upload))
      archived_upload(list(name=request$upload$name,datapath=file.path(folder,request$upload$file)))
    else archived_upload(NULL)
    restore_previous_view(request$previous)
    finished <- read_search(folder,'result.rds')
    started <- file.info(file.path(folder,'request.rds'))$mtime
    if(!is.null(finished) || worker_exited(list(folder=folder,started=started)))
      recover_search(folder,request,finished)
    else attach_search(folder,request)
  }
  observeEvent(TRUE,{
    folders <- search_folders()
    refresh_searches()
    if(length(folders) && isTRUE(kaanon_load_settings()$restore_latest_search)) restore_search(folders[1L])
  },once=TRUE,priority=10)
  observeEvent(input$restore_search,{
    folders <- search_folders()
    at <- match(input$saved_search,basename(folders))
    if(!length(at) || is.na(at)) return()
    if(!is.null(search_job())) search_job()$progress$close()
    search_job(NULL)
    restore_search(folders[at])
  })
  observeEvent(input$clear_results,{
    bank_result(NULL)
    extra_bank(NULL)
    chain_view(NULL)
    resumable_folder(NULL)
    generation_id(generation_id()+1L)
    updateSelectizeInput(session,'selected',choices=character(),selected=character(),server=TRUE)
  })
  observeEvent(input$resume_search,{
    if(!is.null(search_job())) {
      showNotification('Pysäytä ensin käynnissä oleva haku.',type='message')
      return()
    }
    folder <- resumable_folder()
    if(is.null(folder) || !file.exists(file.path(folder,'checkpoint.rds'))) {
      showNotification('Avaa Tallennetut haut -kohdasta haku, jolla on jatkamiseen tarvittava hakutila.',
        type='message')
      return()
    }
    request <- read_search(folder,'request.rds')
    launch_search(request$method,request$args,'Jatketaan tallennetusta hakukohdasta',
      chain_options=request$chain_options,resume_from=folder)
  })
  observeEvent(input$stop_search,{
    job <- search_job()
    if(is.null(job) || file.exists(file.path(job$folder,'result.rds'))) return()
    file.create(file.path(job$folder,'stop'))
    job$progress$set(message='Pysäytetään hakua',detail='Kootaan tähän mennessä löytyneet tulokset.')
  })
  observe({
    job <- search_job()
    if(is.null(job)) return()
    result_path <- file.path(job$folder,'result.rds')
    finished <- if(file.exists(result_path)) read_search(job$folder,'result.rds')
    if(!is.null(finished) || worker_exited(job)) {
      job$progress$close()
      search_job(NULL)
      recover_search(job$folder,job$request,finished)
      return()
    }
    if(!file.exists(file.path(job$folder,'stop'))) {
      p <- read_search(job$folder,'progress.rds')
      if(!is.null(p)) {
        if(job$request$method=='kaanon_search_counterpoint_chain') format_direct_progress(p,job$progress)
        else if(job$request$kind=='join') job$progress$set(value=min(1,p$budget_fraction),
          detail=sprintf('Jaksoja %d\nLiitosyrityksiä %d',p$chain_segments,p$joins))
        else format_search_progress(p,job$progress)
      }
    }
    invalidateLater(150,session)
  })

  format_direct_progress <- function(p,progress) {
    message <- if(p$stage=='done') 'Ketjuhaku päättynyt'
      else if(is.null(p$opening)) 'Etsitään ketjun ensimmäistä nelikkoa'
      else paste('Etsitään jatkoa variantille',p$opening)
    detail <- c(search_time(p$elapsed,p$seconds),
      sprintf('Jaksoja %d / %d',p$chain_segments,p$target),
      sprintf('Pareja testattu %d',p$pair_tested),
      sprintf('Kokonaisia ehdokkaita %d',p$tested),
      sprintf('Tässä haussa hyväksyttyjä vaihtoehtoja %d',p$found))
    progress$set(value=if(p$stage=='done') 1 else min(.99,p$budget_fraction),
      message=message,detail=paste(detail,collapse='\n'))
  }

  format_search_progress <- function(p,progress) {
    stages <- c(counterpoint_bank='Neliäänisten ratkaisujen keruu',counterpoint_join='Neliäänisten jaksojen liittäminen',
      phrase_seed='Ensimmäinen ratkaisu jokaiselle säkeelle',phrase_improve='Säeratkaisujen parantaminen',phrases='Säekohtainen kaanonhaku',start='Haku käynnistyy',scan='Teemayhdistelmien haku',
      repair='Sävelkorkeuksien korjaushaku',ranking='Tulosten järjestäminen',done='Haku päättynyt')
    time <- search_time(p$elapsed,p$seconds)
    message <- unname(stages[p$stage])
    pairs <- NULL
    if(isTRUE(p$track_pairs)) {
      if(isTRUE(p$surveying_pairs)) {
        message <- 'Kaksiäänisten parien kartoitus'
        time <- sprintf('Kartoitusaika %.0f s',p$elapsed)
        pairs <- sprintf('Pareja testattu %d / %d',p$pair_tested,p$pair_total)
      } else {
        if(isTRUE(p$survey_seconds>0)) time <- search_time(p$continuation_elapsed,p$seconds,'Jatkohaun aika')
        pairs <- sprintf('Pareja testattu %d',p$pair_tested)
        if(p$stage=='scan' && p$search_voice==2L) message <- 'Kaksiäänisten parien kartoitus'
      }
      pairs <- c(pairs,sprintf('Hyväksyttyjä pareja %d',p$pair_accepted))
    }
    detail <- c(time,sprintf('Teema %d/%d',p$theme,p$themes),pairs,
      sprintf('Kokonaisia ehdokkaita %d',p$tested),sprintf('Ratkaisuja %d',p$found))
    if(!is.null(p$continuation_found))
      detail <- c(detail,sprintf('Jatkohaussa löytyneitä nelikkoja %d',p$continuation_found))
    if(p$stage=='scan' && identical(p$opening_phase,'balanced')) {
      message <- 'Nelikot eri aloitusvarianteilla'
      if(!is.null(p$opening_variant))
        detail[2L] <- sprintf('Aloitus %d/%d · %s',p$theme,p$themes,p$opening_variant)
    }
    if(p$stage=='scan' && identical(p$opening_phase,'originals'))
      message <- 'Nelikot alkuperäisillä aloituksilla'
    if(p$stage=='scan' && identical(p$opening_phase,'continuations'))
      message <- 'Nelikot löydettyjen lopetusvarianttien jatkoksi'
    if(!is.null(p$transitions)) detail <- c(detail,sprintf('Varianttisiirtymiä %d',p$transitions))
    if(!is.null(p$chain_segments)) detail <- c(detail,sprintf('Jaksoja %d',p$chain_segments),
      sprintf('Liitosyrityksiä %d',p$joins))
    if(p$stage %in% c('scan','phrase_seed','phrase_improve')) {
      reason <- kaanon_rejection_summary(p$rejection_counts,1L)
      if(nzchar(reason)) detail <- c(detail,paste('Yleisin hylkäys tässä teemassa:',reason))
    }
    if(p$stage=='repair') detail <- c(detail,sprintf('Korjaushaussa %d/%d',p$repair_attempted,p$repair_candidates))
    progress$set(value=if(p$stage=='done') 1 else min(p$budget_fraction,0.99),
      message=message,detail=paste(detail,collapse='\n'))
  }

  submit_search <- function() {
    validate(need(input$delay_step>0 && input$delay_max>=input$delay_min,'Tarkista viiveiden rajat ja askel.'),
             need(length(input$factors)>0,'Valitse rytmikerroin.'))
    chain <- isTRUE(input$counterpoint_chain)
    direct <- chain && isTRUE(input$chain_direct)
    phrase <- !chain && isTRUE(input$phrase_chain)
    voices <- if(chain) 4L else if(phrase) 2L else as.integer(input$voices)
    mode <- if(chain) 'counterpoint' else if(phrase) 'canon' else input$mode
    score_input <- loaded()
    onset <- NULL
    tolerance <- 0
    if(isTRUE(input$onset_harmony) && voices==4L) {
      onset <- onset_selection()
      if(inherits(onset,'error')) validate(need(FALSE,conditionMessage(onset)))
      limit <- input$onset_errors
      validate(need(length(limit)==1L && is.finite(limit) && limit>=0 && limit==floor(limit),
        'Anna nelikon yhteissointivirheille ei-negatiivinen kokonaisluku.'))
      if(!is.null(score_input$midi_ppq) && !is.null(input$onset_tolerance_ticks)) {
        ticks <- match(input$onset_tolerance_ticks,as.character(0:3))-1L
        validate(need(length(ticks)==1L && !is.na(ticks),'Valitse alukkeiden tikkitoleranssi.'))
        tolerance <- ticks/score_input$midi_ppq
      }
    }
    t <- kaanon_themes(score_input,if(phrase) input$phrase_bars else if(input$single) NULL else input$bars)
    if(direct) {
      segments <- input$chain_segments
      validate(need(length(segments)==1L && is.finite(segments) && segments>=2L &&
        segments==floor(segments),'Anna ketjun tavoitepituudeksi vähintään kaksi jaksoa.'))
    } else if(chain) {
      size <- input$chain_bank_size
      validate(need(length(size)==1L && is.finite(size) && size>=1L && size==floor(size),
        'Anna ratkaisupankin kooksi positiivinen kokonaisluku.'))
    }
    distinct <- mode=='counterpoint' && isTRUE(input$distinct_themes)
    if(distinct) validate(need(length(t)>=voices,
      sprintf('Eri teemoja tarvitaan vähintään %s. Nykyisellä jaolla niitä on %d.',voices,length(t))))
    o <- kaanon_options(voices=voices,mode=mode,forms=input$forms,
      factors=unname(kaanon_rhythm_factors()[input$factors]),
      delays=seq(input$delay_min,input$delay_max,by=input$delay_step),
      transpositions=parse_numbers(input$transpositions),ranges=rep(list(c(input$low,input$high)),voices),
      min_overlap=input$overlap,min_sonorities=if(is.null(input$min_sonorities)) 0 else input$min_sonorities,
      min_pair_notes=if(is.null(input$min_pair_notes)) 0 else input$min_pair_notes,
      sonority_mode=if(is.null(input$sonority_mode)) 'intervals' else input$sonority_mode,max_harmony_errors=if(phrase) input$phrase_errors else input$errors,forbid_parallels=input$parallels,
      forbid_crossing=input$crossing,max_leap=input$leap,repair=input$repair,repair_mode=input$repair_mode,
      allow_weak_steps=isTRUE(input$allow_weak_steps),
      metric_mode=if(is.null(input$metric_mode)) 'auto' else input$metric_mode,
      strong_beat_period=if(is.null(input$strong_beat_period)) 2 else input$strong_beat_period,
      max_shift=input$shift,max_changes=input$changes,repair_nodes=input$nodes,
      seconds=search_seconds(),max_candidates=input$candidates,max_results=input$results,
      stop_after_results=isTRUE(input$stop_after_results),
      survey_pairs_first=isTRUE(input$survey_pairs_first),
      timing_class_pruning=isTRUE(input$timing_class_pruning),
      join_in_rests=isTRUE(input$join_in_rests),
      variable_chain_voices=isTRUE(input$variable_chain_voices),
      forbid_same_motion=isTRUE(input$forbid_same_motion),distinct_themes=distinct,
      ranking=if(is.null(input$ranking)) 'balanced' else input$ranking,
      onset_classes=onset$classes,onset_catalog=onset$catalog,
      onset_strong_only=isTRUE(input$onset_strong_only),
      onset_tolerance=tolerance,
      max_onset_errors=if(is.null(onset)) 0L else limit)

    if(phrase) {
      method <- 'kaanon_phrase_chain'
      args <- list(input=score_input,bars=input$phrase_bars,options=o,
        same_transposition=!identical(input$phrase_same_interval,FALSE))
    } else if(direct) {
      method <- 'kaanon_search_counterpoint_chain'
      args <- list(themes=t,options=o,segments=segments,
        random_theme_order=isTRUE(input$random_theme_order),
        random_pair_order=isTRUE(input$random_pair_order),
        direction=if(is.null(input$chain_direction)) 'any' else input$chain_direction)
    } else {
      method <- 'kaanon_generate'
      bank_options <- o
      if(chain) {
        bank_options$max_results <- size
        bank_options$stop_after_results <- FALSE
        bank_options$survey_pairs_first <- FALSE
      }
      args <- list(themes=t,options=bank_options,opening_variants=chain,balanced_openings=chain,
        random_theme_order=isTRUE(input$random_theme_order),random_pair_order=isTRUE(input$random_pair_order))
    }
    launch_search(method,args,'Haku käynnistyy',chain_options=if(chain && !direct) o)
  }
  observeEvent(input$run,{
    if(!is.null(search_job())) return()
    tryCatch(submit_search(),shiny.silent.error=function(e) {
      if(nzchar(conditionMessage(e))) showNotification(conditionMessage(e),type='error')
    })
  })
  active_bank <- reactive({
    extra <- extra_bank()
    if(!is.null(extra) && identical(extra$run,generation_id())) extra$bank else bank_result()
  })
  observeEvent(input$show_chain_bank,chain_view(NULL))
  observeEvent(input$extend_bank,{
    if(!is.null(search_job())) return()
    view <- chain_view()
    if(is.null(view) || !identical(view$run,generation_id()) || view$result$chain$longest<2L) {
      showNotification('Muodosta ensin vähintään kahden jakson ketju.',type='message')
      return()
    }
    bank <- active_bank()
    targets <- unique(vapply(view$result$results,`[[`,character(1),'ending'))
    o <- bank$options
    o$seconds <- search_seconds()
    launch_search('kaanon_generate',list(themes=bank$chain_themes,options=o,
      opening_variants=TRUE,opening_targets=targets,random_pair_order=isTRUE(input$random_pair_order)),
      'Haetaan nelikoita ketjujen lopetusvarianteista',kind='extend')
  })
  apply_search_result <- function(request,r,folder=NULL) {
    if(request$kind=='main') {
      resumable_folder(if(!is.null(folder) && file.exists(file.path(folder,'checkpoint.rds'))) folder)
      if(!is.null(request$chain_options)) {
        r$chain_themes <- request$args$themes
        r$chain_options <- request$chain_options
      }
      generation_id(generation_id()+1L)
      bank_result(r)
      return()
    }
    if(is.null(active_bank())) restore_previous_view(request$previous)
    if(request$kind=='join') {
      r$chain_themes <- r$chain_options <- NULL
      chain_view(list(run=generation_id(),result=r))
      return()
    }
    added <- r
    bank <- active_bank()
    o <- request$args$options
    if(added$status=='user_stop')
      showNotification('Käyttäjä pysäytti jatkonelikkohaun.',type='message')
    if(!length(added$results)) {
      showNotification('Uusia jatkonelikoita ei löytynyt.',type='message')
      return()
    }
    combined <- c(bank$results,added$results)
    keys <- vapply(combined,function(r) paste(
      paste(as.matrix(r$settings),collapse='/'),paste(r$notes$pitch,collapse=','),sep='|'),character(1))
    added_count <- sum(!duplicated(keys)[seq_along(added$results)+length(bank$results)])
    if(!added_count) {
      showNotification('Löydetyt jatkonelikot olivat jo pankissa.',type='message')
      return()
    }
    bank$results <- kaanon_rank(combined[!duplicated(keys)],o$ranking)
    bank$found_total <- bank$found_total+added_count
    prior_continuations <- bank$stats$continuation_found
    if(is.null(prior_continuations)) prior_continuations <- 0L
    bank$stats$continuation_found <- prior_continuations+added_count
    bank$tested <- bank$tested+added$tested
    extra_bank(list(run=generation_id(),bank=bank))
    chain_view(NULL)
    showNotification(sprintf('Pankkiin lisättiin %d jatkonelikkoa. Ketjuta pankki uudelleen.',added_count))
  }
  observeEvent(input$build_chain,{
    if(!is.null(search_job())) return()
    if(is.null(active_bank())) {
      showNotification('Muodosta ensin neliääninen ratkaisupankki.',type='message')
      return()
    }
    bank <- active_bank()
    if(is.null(bank$chain_themes) || !length(bank$results)) {
      showNotification('Muodosta ensin ratkaisupankki, jossa on neliäänisiä ratkaisuja.',type='message')
      return()
    }
    limits <- c(input$chain_segments,input$chain_per_transition)
    if(length(limits)!=2L || any(!is.finite(limits) | limits!=floor(limits)) ||
       limits[1L]<2L || limits[2L]<1L) {
      showNotification('Tarkista ketjun jaksojen ja säilytettävien ratkaisujen määrät.',type='error')
      return()
    }
    workers <- if(is.null(input$chain_workers)) 1L else input$chain_workers
    if(length(workers)!=1L || !is.finite(workers) || workers!=floor(workers) || workers<1L || workers>32L) {
      showNotification('Anna rinnakkaisten liitostarkistajien määräksi 1–32.',type='error')
      return()
    }
    o <- bank$chain_options
    o$join_in_rests <- isTRUE(input$join_in_rests)
    o$variable_chain_voices <- isTRUE(input$variable_chain_voices)
    o$seconds <- search_seconds()
    o$max_results <- input$results
    launch_search('kaanon_counterpoint_chain',list(themes=bank$chain_themes,options=o,
      segments=limits[1L],per_transition=limits[2L],bank=bank,workers=workers,
      direction=if(is.null(input$chain_direction)) 'any' else input$chain_direction),
      'Ratkaisupankin nelikoiden ketjutus',kind='join')
  })
  result <- reactive({
    bank <- active_bank()
    req(!is.null(bank))
    view <- chain_view()
    if(!is.null(view) && identical(view$run,generation_id())) view$result else bank
  })
  observeEvent(result(),{
    r <- result()
    choices <- as.character(seq_along(r$results))
    updateSelectizeInput(session,'selected',choices=choices,server=TRUE,
      selected=if(length(choices)>0) choices[1L] else character())
  })
  selected <- reactive({
    r <- result()
    # Shiny pitaa numeerista nollaa totena: req(length(...)) ei suojaa tyhjaa listaa.
    req(length(r$results)>0)
    index <- suppressWarnings(as.numeric(input$selected))
    req(length(index)==1 && !is.na(index) && is.finite(index) &&
        index==floor(index) && index>=1 && index<=length(r$results))
    r$results[[as.integer(index)]]
  })
  source <- withReactiveDomain(NULL,reactiveVal(NULL))
  key <- kaanon_register_chord_chain(session,source)
  output$chord_chain_frame <- renderUI({
    tags$iframe(src=paste0('?chord_chain=',key),title='ChordChain 2.61',
      style='display:block;width:100%;height:calc(100vh - 135px);min-height:480px;border:0')
  })
  observeEvent(input$open_chord_chain,updateTabsetPanel(session,'workflow',selected='chord_chain'))

  observe({
    r <- if(isTruthy(input$run)) result() else NULL
    if(!length(r$results)) {
      source(NULL)
      return()
    }
    index <- match(input$selected,as.character(seq_along(r$results)),nomatch=1L)
    if(!length(index)) index <- 1L
    source(kaanon_chord_chain_source(r$results[[index]],index,
      c(input$out_num,as.integer(input$out_den)),input$tempo,input$chord_chain_rhythm))
  })

  output$bank_variant_coverage <- renderUI({
    bank <- active_bank()
    req(!is.null(bank$chain_themes))
    starts <- vapply(bank$results,function(r) r$opening,character(1))
    ends <- vapply(bank$results,function(r) r$bank_ending,character(1))
    variants <- sort(unique(c(starts,ends[!is.na(ends)])))
    coverage <- data.frame(Teemavariantti=variants,
      Aloituksia=tabulate(match(starts,variants),length(variants)),
      Lopetuksia=tabulate(match(ends,variants),length(variants)))
    tagList(
      h4('Ratkaisupankin teemavariantit'),
      if(!is.null(bank$stats$eligible_openings)) p(sprintf('Hakuvuoron saaneet aloitusvariantit %d / %d.',
        length(bank$stats$visited_openings),bank$stats$eligible_openings)),
      if(nrow(coverage)) {
        tags$details(open=NA,tags$summary(sprintf('%d aloitusvarianttia ja %d yksiselitteistä lopetusvarianttia',
          sum(coverage$Aloituksia>0L),sum(coverage$Lopetuksia>0L))),
          tags$table(class='table table-condensed',
            tags$thead(tags$tr(lapply(names(coverage),tags$th))),
            tags$tbody(lapply(seq_len(nrow(coverage)),function(i)
              tags$tr(lapply(coverage[i,],tags$td))))))
      } else p('Pankissa ei vielä ole nelikoita.'))
  })

  output$status <- renderPrint({
    r <- result()
    if(!is.null(r$chain_themes) && length(r$results)) {
      cat(sprintf('Ratkaisupankissa %d neliäänistä ratkaisua (%d löydetty, %d ehdokasta tarkastettu).\n',
        length(r$results),r$found_total,r$tested))
      if(!is.null(r$stats$continuation_found))
        cat(sprintf('Kaikista löydetyistä nelikoista %d löytyi jatkohaussa.\n',r$stats$continuation_found))
      cat('Valitse Ketjuta pankin ratkaisut.\n')
    } else print(r)
    if(identical(r$diagnostics$termination,'interrupted'))
      cat('Näytetään viimeksi levylle tallennetut osatulokset.\n')
    if(identical(r$status,'user_stop')) cat('Käyttäjä pysäytti haun.\n')
    if(!is.null(resumable_folder()))
      cat('Hakutila on tallennettu. Voit valita Jatka pysäytettyä hakua.\n')
    if(identical(r$status,'result_limit')) cat('Haku pysäytettiin, koska pyydetty ratkaisumäärä löytyi.\n')
    if(length(r$results)==0 && !identical(r$status,'user_stop')) {
      if(r$status=='search_limit') {
        reason <- switch(r$diagnostics$termination,
          chain_time_limit='Ketjuhaku jäi kesken, koska hakuaika loppui.',
          scan_time_limit='Haku jäi kesken, koska hakuaika loppui.',
          candidate_limit='Haku jäi kesken, koska kokonaisten ehdokkaiden raja täyttyi.',
          repair_limit='Korjaushaku jäi kesken.',
          'Osa hausta jäi kesken.')
        cat(reason,'Ratkaisuja ei löytynyt tutkitusta osasta.\n')
      } else if(!is.null(r$chain)) cat('Ratkaisupankista ei löytynyt hyväksyttyä liitosta.\n')
      else cat('Valituilla asetuksilla ei löytynyt ratkaisuja.\n')
      if(r$tested==0 && is.null(r$diagnostics$phrase_attempts))
        cat('Yksikään haara ei edennyt kokonaisen ehdokkaan lopputarkistukseen.\n')
      reasons <- kaanon_rejection_summary(r$diagnostics$counts)
      if(nzchar(reasons)) cat('Yleisimmät hylkäyssyyt: ',reasons,'\n',sep='')
      by_voice <- r$diagnostics$by_voice
      if(!is.null(by_voice)) for(v in which(rowSums(by_voice)>0))
        cat(v,'. ääntä lisättäessä: ',kaanon_rejection_summary(by_voice[v,],2L),'\n',sep='')
      if(nzchar(reasons)) cat('Avaa haun diagnostiikka nähdäksesi hylkäysesimerkkejä.\n')
    }
  })
  output$debug_info <- renderText(paste(kaanon_debug(result()),collapse='\n'))
  output$debug_download <- downloadHandler(filename=function()'kaanon-debug.txt',
    contentType='text/plain; charset=utf-8',content=function(file) writeLines(kaanon_debug(result()),file,useBytes=TRUE))
  outputOptions(output,'debug_download',suspendWhenHidden=FALSE)
  summary_limit <- 100L
  output$summary_preview <- renderText({
    total <- length(result()$results)
    if(total>summary_limit)
      sprintf('Taulukossa %d ensimmäistä ratkaisua (%d yhteensä). Kaikki ovat valittavissa ratkaisun numerolla.',
        summary_limit,total)
  })
  output$summary <- renderTable({
    r <- result(); if(!length(r$results)) return(NULL)
    do.call(rbind,lapply(seq_len(min(summary_limit,length(r$results))),function(i) {
      x <- r$results[[i]]; row <- data.frame(Ratkaisu=i,Lahdesavelmuutokset=x$changed_sources,
      Nuottimuutokset=x$changed_occurrences,Virheet=x$evaluation$harmony,Yhteissointiaika=x$evaluation$overlap,Yhteissointeja=x$evaluation$sonority_count,Konsonanssi=round(x$consonance,3))
      if(!is.null(x$segment_count)) row$Jaksoja <- x$segment_count
      if(!is.null(x$evaluation$peak_voices)) row$Ääniä_enimmillään <- x$evaluation$peak_voices
      if(!is.null(x$segment_note_counts)) row$Sävelmäärät <- paste(x$segment_note_counts,collapse=' → ')
      row
    }))
  })
  output$settings <- renderTable(selected()$settings)
  output$changes <- renderTable(selected()$changes)
  output$errors_table <- renderTable(selected()$evaluation$errors)
  output$canon_play_data <- renderText({
    if(identical(input$workflow,'chord_chain')) return('null')
    solution <- tryCatch(selected(),shiny.silent.error=function(e) NULL)
    if(is.null(solution)) return('null')
    tempo <- input$playback_tempo
    if(length(tempo)!=1L || !is.finite(tempo) || tempo<10 || tempo>300) tempo <- 60
    jsonlite::toJSON(list(notes=solution$notes[,c('onset','duration','pitch','voice')],
      tempo=tempo,index=input$selected,search=input$run),auto_unbox=TRUE,digits=NA)
  })
  outputOptions(output,'canon_play_data',suspendWhenHidden=FALSE)
  output$piano <- renderPlot({
    n <- selected()$notes
    plot(range(c(n$onset,n$onset+n$duration)),range(n$pitch)+c(-2,2),type='n',xlab='Neljäsosia',ylab='MIDI-sävelkorkeus')
    segments(n$onset,n$pitch,n$onset+n$duration,n$pitch,col=n$voice,lwd=4)
    legend('topright',legend=paste('Aani',sort(unique(n$voice))),col=sort(unique(n$voice)),lwd=4)
  })
  export_result <- reactive({
    r <- result()
    count <- input$export_best
    # Vanhojen asiakkaiden ja testien oletus: koko palautettu tuloslista.
    if(is.null(count)) count <- length(r$results)
    req(length(count)==1 && is.finite(count) && count>=1 && count==floor(count))
    kaanon_prepare_export(r,merge_duplicates=!identical(input$merge_duplicates,FALSE),
      merge_octaves=isTRUE(input$merge_octaves),best_n=count)
  })
  output$export_summary <- renderText({
    r <- export_result()
    paste('Tiedostoon viedään',length(r$results),'parasta erillistä ratkaisua. Paras on ensimmäisenä.')
  })
  export <- function(file,ext) {
    p <- tempfile(fileext=ext); on.exit(unlink(c(p,paste0(p,'.txt'),paste0(p,'.rds'))))
    kaanon_write(export_result(),p,gap_bars=input$gap,time=c(input$out_num,as.integer(input$out_den)),tempo=input$tempo,
      merge_duplicates=!identical(input$merge_duplicates,FALSE),merge_octaves=isTRUE(input$merge_octaves))
    if(!file.exists(p) || !file.copy(p,file,overwrite=TRUE)) stop('Vientitiedoston kopiointi epäonnistui.')
  }
  output$midi <- downloadHandler(filename=function()'kaanon.mid',contentType='audio/midi',content=function(file)export(file,'.mid'))
  output$xml <- downloadHandler(filename=function()'kaanon.musicxml',contentType='application/vnd.recordare.musicxml+xml',content=function(file)export(file,'.musicxml'))
  output$report <- downloadHandler(filename=function()'kaanon-raportti.txt',contentType='text/plain; charset=utf-8',content=function(file) {
    r <- export_result(); writeLines(capture.output({print(r); for(x in r$results) {cat('Tyyppi:',x$kind,'Tila:',x$status,'Kirjoitettuja aania:',x$written_voices,'\n');print(x$voice_map);print(x$settings);print(x$changes);print(x$evaluation$errors)}}),file)
  })
  # Rekisteroi lataukset myos silloin, kun painikkeet ovat RStudion nakyman ulkopuolella.
  for(id in c('midi','xml','report')) outputOptions(output,id,suspendWhenHidden=FALSE)
  saved_xml <- reactiveVal('')
  output$saved_xml_path <- renderText(saved_xml())
  observeEvent(input$save_xml_local,{
    req(length(result()$results)>0)
    tryCatch({
      folder <- file.path(.kaanon_root,'output')
      if(!dir.exists(folder) && !dir.create(folder)) stop('Tulostuskansiota ei voitu luoda.')
      # tempfile antaa yksilollisen nimen: aiempia ratkaisuja ei korvata.
      file <- tempfile(pattern=paste0('kaanon_',format(Sys.time(),'%Y%m%d_%H%M%S'),'_'),
                       tmpdir=folder,fileext='.musicxml')
      export(file,'.musicxml')
      saved_xml(normalizePath(file))
      showNotification('MusicXML-tiedosto tallennettu projektin output-kansioon.',type='message')
    },error=function(e) showNotification(paste('MusicXML-tallennus epäonnistui:',conditionMessage(e)),type='error'))
  })

}
app_server <- function(input,output,session) {
  key <- kaanon_chord_chain_key(isolate(session$clientData$url_search))
  if(is.null(key)) server(input,output,session)
  else kaanon_chord_chain_server(key,input,output,session,app_title)
}
shinyApp(ui,app_server,onStart=function() {
  assets <- file.path(dirname(kaanon_chord_chain_path()),'www')
  if(dir.exists(assets)) addResourcePath('canon-gm',assets)
})
