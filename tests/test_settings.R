source('app.R')
path <- tempfile(fileext='.json')
old <- getOption('kaanon.settings_file')
options(kaanon.settings_file=path)
base <- kaanon_setting_defaults()
values <- modifyList(base,list(voices='4',forms=c('I','RI'),factors=c('0.5','2','1/3','2/3','3/2'),
  allow_weak_steps=TRUE,strong_beat_period=1.5,delay_step=0.5,transpositions='-12,0,12',
  onset_tolerance_ticks='3',repair=TRUE,tempo=92,gap=2))
kaanon_save_settings(values)
stopifnot(identical(kaanon_load_settings(),values))
# Uusi UI luetaan levylla olevista arvoista, ei aiemman R-istunnon muistista.
html <- as.character(ui(NULL))
stopifnot(grepl('value="92"',html,fixed=TRUE),grepl('value="0.5"',html,fixed=TRUE))
for(label in c('1/3','2/3','3/2'))
  stopifnot(grepl(paste0('value="',label,'"'),html,fixed=TRUE))
theme <- kaanon_themes(kaanon_input(kaanon_notes(0:2,rep(1,3),60:62)))[[1L]]
for(label in c('1/3','2/3','3/2')) {
  factor <- kaanon_rhythm_factors()[[label]]
  notes <- .variation(theme,factor=factor,delay=1)
  stopifnot(identical(notes$onset,1+0:2*factor),identical(notes$duration,rep(factor,3)),
    .variant_label('T1','O',factor)==paste0('T1 / O / ',label,'x'))
}
# Valinnat tallentuvat ilman generointinapin painamista.
shiny::testServer(server, {
  do.call(session$setInputs,values)
  session$setInputs(tempo=110,forms=character(),factors=character(),repair=FALSE)
  persisted <- kaanon_load_settings()
  stopifnot(persisted$tempo==110,identical(persisted$forms,character()),
    identical(persisted$factors,character()),!persisted$repair)
})
# Istunnon sulkeminen ei muuta juuri tallennettuja arvoja.
stopifnot(kaanon_load_settings()$tempo==110)
# Toinen istunto ei saa korvata vanhoja arvoja vajavaisella alustuksella.
shiny::testServer(server, {
  session$setInputs(tempo=60)
  stopifnot(kaanon_load_settings()$tempo==110)
})
# Puuttuvat/uudet/virheelliset kentat eivat riko kaynnistysta.
kaanon_save_settings(list(unknown='x',tempo=NA_real_,voices='8'))
stopifnot(kaanon_load_settings()$tempo==110,kaanon_load_settings()$voices=='4')
writeLines('not json',path)
stopifnot(identical(kaanon_load_settings(),base))
unlink(path); options(kaanon.settings_file=old)

folder <- tempfile()
dir.create(folder)
current_path <- file.path(folder,'kaanon-asetukset.json')
previous_path <- file.path(folder,.kaanon_legacy_name(basename(current_path)))
kaanon_save_settings(values,previous_path)
stopifnot(identical(kaanon_load_settings(current_path),values))
kaanon_save_settings(list(tempo=110),current_path)
stopifnot(kaanon_load_settings(current_path)$tempo==110,
  kaanon_load_settings(current_path)$voices=='4',kaanon_load_settings(previous_path)$tempo==92)
unlink(folder,recursive=TRUE)
cat('Asetusten tallennus- ja palautustestit OK\n')
