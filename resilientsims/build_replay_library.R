# Generate a small public-input research archive using the original R wrapper.
# No interpolation or synthetic trajectories. All four life stages, four scenarios.
suppressPackageStartupMessages(library(jsonlite))
root <- normalizePath(".")
out <- tempfile("vector-library-")
dir.create(out)
input <- file.path(out,"input")
dir.create(input)
stopifnot(file.copy("complete_model/Aedes_aegypti/Run_Model/SanDiego/Input/SanDiego_PBM_input_weather_dewpoint_0_2015to2024.csv",file.path(input,"weather.csv")))
stopifnot(file.copy("resilientsims/example/STANDIN_traps_daystep_only.csv",file.path(input,"traps.csv")))
stages <- c("ActMosq","TotMosq","LP","Eggs")
scenarios <- list(baseline=list(replay_mode="paired_baseline"),
 larval=list(replay_mode="paired_intervention",larval_days="8,15",larval_effect_pct=50L,larval_duration=7L),
 adult=list(replay_mode="paired_intervention",adult_days="8",adult_effect_pct=50L),
 combined=list(replay_mode="paired_intervention",larval_days="8,15",larval_effect_pct=50L,larval_duration=7L,adult_days="8",adult_effect_pct=50L))
archive <- list()
for (stage in stages) {
 values <- list()
 for (name in names(scenarios)) {
  params <- modifyList(list(lifestage=stage,replay_start="2024-07-01",replay_days=28L),scenarios[[name]])
  f <- file.path(input,"runtime_parameters.json")
  write_json(params,f,auto_unbox=TRUE)
  d <- file.path(out,paste(stage,name,sep="-"));dir.create(d)
  env <- c(paste0("SIMULATOR_CODE_DIR=",shQuote(root)),paste0("SIMULATOR_INPUT_DIR=",shQuote(input)),
  paste0("SIMULATOR_RUNTIME_PARAMS_FILE=",shQuote(f)),paste0("SIMULATOR_OUTPUT_DIR=",shQuote(d)))
  status <- system2(file.path(R.home("bin"),"Rscript"),shQuote(file.path(root,"resilientsims/main.R")),
   stdout=file.path(d,"stdout.log"),stderr=file.path(d,"stderr.log"),env=env)
  if(status!=0L)stop(stage," ",name,": ",paste(readLines(file.path(d,"stderr.log")),collapse="\n"))
  x <- read.csv(file.path(d,"mosquito_population.csv"))
  meta <- fromJSON(file.path(d,"results.json"))$summary
  stopifnot(nrow(x)==28L,identical(x$date,as.character(seq(as.Date("2024-07-01"),by="day",length.out=28))),
   identical(x$daystep,4566:4593),all(x$lifestage==stage),all(is.finite(x$log_population)),
   identical(meta$forecast,FALSE),identical(meta$calibration_verified,FALSE),meta$input_basis=="date_only_standin",
   meta$evidence_kind=="historical_counterfactual")
  values[[name]] <- x$log_population
  if(name!="baseline")stopifnot(isTRUE(all.equal(values[[name]][1:7],values$baseline[1:7],tolerance=1e-10)))
 }
 archive[[stage]] <- values
 cat("VECTOR_STAGE_JSON ",stage," ",toJSON(values,digits=NA,auto_unbox=TRUE),"\n",sep="")
}
stopifnot(isTRUE(all.equal(archive$ActMosq$baseline[28],-0.208120158652397,tolerance=1e-10)),
 isTRUE(all.equal(archive$ActMosq$larval[28],-0.299969943221259,tolerance=1e-10)),
 isTRUE(all.equal(archive$ActMosq$adult[28],-0.368834863880064,tolerance=1e-10)))
w <- read.csv(file.path(input,"weather.csv"))
w <- w[match(as.character(seq(as.Date("2024-07-01"),by="day",length.out=28)),w$Date),]
stopifnot(nrow(w)==28L,all(is.finite(w$TempC)),all(is.finite(w$RelHumidityMA)),all(is.finite(w$Daylighthrs)))
weather <- list(temperatureC=w$TempC,relativeHumidityMA=w$RelHumidityMA,daylightHours=w$Daylighthrs)
cat("VECTOR_WEATHER_JSON ",toJSON(weather,digits=NA,auto_unbox=TRUE),"\n",sep="")
dir.create("vector-library-output",showWarnings=FALSE)
write_json(list(stages=archive,weather=weather,forecast=FALSE,calibration_verified=FALSE,input_basis="date_only_standin"),"vector-library-output/library.json",digits=NA,auto_unbox=TRUE)
cat("VECTOR_LIBRARY_PASS 16 original R runs\n")
unlink(out,recursive=TRUE)
