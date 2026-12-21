# R2 original-solver qualification and bounded research sweep. Public inputs only.
suppressPackageStartupMessages(library(jsonlite))
root <- normalizePath("."); temp <- tempfile("r2-");dir.create(temp)
on.exit(unlink(temp,recursive=TRUE))
input <- file.path(temp,"input");dir.create(input)
stopifnot(file.copy("complete_model/Aedes_aegypti/Run_Model/SanDiego/Input/SanDiego_PBM_input_weather_dewpoint_0_2015to2024.csv",file.path(input,"weather.csv")))
stopifnot(file.copy("resilientsims/example/STANDIN_traps_daystep_only.csv",file.path(input,"traps.csv")))
stages <- c("Eggs","LP","TotMosq","ActMosq")
defaults <- list(lifestage="AllStages",replay_mode="paired_intervention",replay_start="2024-07-01",replay_days=28L)
run <- function(id,p,expected=TRUE) {
  out <- file.path(temp,id);dir.create(out)
  p <- modifyList(defaults,p)
  f <- file.path(out,"params.json");write_json(p,f,auto_unbox=TRUE,digits=NA)
  env <- c(paste0("SIMULATOR_CODE_DIR=",shQuote(root)),paste0("SIMULATOR_INPUT_DIR=",shQuote(input)),
           paste0("SIMULATOR_RUNTIME_PARAMS_FILE=",shQuote(f)),paste0("SIMULATOR_OUTPUT_DIR=",shQuote(out)))
  status <- system2(file.path(R.home("bin"),"Rscript"),shQuote(file.path(root,"resilientsims/main.R")),
                    env=env,stdout=file.path(out,"stdout.log"),stderr=file.path(out,"stderr.log"))
  if(!expected){stopifnot(status!=0);return(invisible(NULL))}
  if(status!=0)stop(id,": ",paste(readLines(file.path(out,"stderr.log")),collapse="\n"))
  x <- read.csv(file.path(out,"mosquito_population.csv"))
  m <- fromJSON(file.path(out,"results.json"))$summary
  stopifnot(nrow(x)==28L,identical(x$date,as.character(seq(as.Date("2024-07-01"),by="day",length.out=28))),
            identical(x$daystep,4566:4593),all(is.finite(as.matrix(x[,stages]))),
            identical(m$forecast,FALSE),identical(m$calibration_verified,FALSE),m$input_basis=="date_only_standin")
  list(parameters=m$scenario_parameters,series=as.list(x[,stages]))
}
base <- run("baseline",list(replay_mode="paired_baseline"))
specs <- list(
 larval=list(larval_days="8,15",larval_effect_pct=50L,larval_duration=7L),
 adult=list(adult_days="8",adult_effect_pct=50L),
 combined=list(larval_days="8,15",larval_effect_pct=50L,larval_duration=7L,adult_days="8",adult_effect_pct=50L),
 early=list(larval_days="3,10",larval_effect_pct=50L,larval_duration=7L),
 exponential=list(larval_days="8,15",larval_effect_pct=50L,larval_duration=7L,larval_function="exponential",larval_decay=2),
 pulse=list(larval_days="8,15",larval_effect_pct=50L,larval_function="constant"),
 warmer=list(temperature_offset_c=2),
 wetter=list(wetness_multiplier=1.2),
 combined_warm=list(larval_days="8,15",larval_effect_pct=50L,larval_duration=7L,adult_days="8",adult_effect_pct=50L,temperature_offset_c=2))
runs <- list(baseline=base)
for(id in names(specs)) {
 runs[[id]] <- run(id,specs[[id]])
 first <- if(id %in% c("warmer","wetter","combined_warm")) 1L else if(id=="early") 3L else 8L
 if(first>1L)for(s in stages)stopifnot(isTRUE(all.equal(runs[[id]]$series[[s]][1:(first-1L)],base$series[[s]][1:(first-1L)],tolerance=1e-10)))
 stopifnot(any(vapply(stages,function(s)max(abs(runs[[id]]$series[[s]]-base$series[[s]]))>1e-9,logical(1))))
}
# Exact R1 parity across all four stages and four already-qualified scenarios.
known <- list(ActMosq=c(-0.208120158652397,-0.299969943221259,-0.368834863880064,-0.471345276325199),
 TotMosq=c(7.64526216615802,6.75375523464919,7.58044389197952,6.44475525378047),
 LP=c(8.44567223652293,8.40374796681675,8.0403863411665,7.97713772425521),
 Eggs=c(8.52380694611513,8.35252365473884,7.97231641847689,7.67905698964771))
for(s in stages)stopifnot(isTRUE(all.equal(vapply(c("baseline","larval","adult","combined"),function(id)runs[[id]]$series[[s]][28],numeric(1),USE.NAMES=FALSE),known[[s]],tolerance=1e-10)))
# Test new curve types have actual influence (not just different metadata).
for(id in c("exponential","pulse"))stopifnot(max(abs(runs[[id]]$series$LP-runs$larval$series$LP))>1e-9)
# Baseline-matched climate control: compare warm treatment to warm untreated, not historical untreated.
stopifnot(max(abs(runs$combined_warm$series$ActMosq-runs$warmer$series$ActMosq))>1e-9)
# Small timing x effect sweep: all cells solved, no interpolation.
sweep <- list()
for(day in c(3L,8L,15L,22L))for(effect in c(25L,50L,75L)){
 id <- paste0("d",day,"e",effect)
 r <- run(id,list(larval_days=as.character(day),larval_effect_pct=effect,larval_duration=7L))
 if(day>1)stopifnot(isTRUE(all.equal(r$series$ActMosq[1:(day-1L)],base$series$ActMosq[1:(day-1L)],tolerance=1e-10)))
 sweep[[id]] <- list(day=day,effect=effect,series=r$series)
}
run("bad_temp",list(temperature_offset_c=9),FALSE)
run("bad_curve",list(larval_days="8",larval_effect_pct=50L,larval_function="unknown"),FALSE)
run("bad_wet",list(wetness_multiplier=2),FALSE)
for(id in names(runs))cat("R2_SCENARIO ",id," ",toJSON(runs[[id]],auto_unbox=TRUE,digits=NA),"\n",sep="")
for(id in names(sweep))cat("R2_SWEEP ",id," ",toJSON(sweep[[id]],auto_unbox=TRUE,digits=NA),"\n",sep="")
dir.create("r2-output",showWarnings=FALSE)
write_json(list(schema="resilient.vector.r2-library.v1",runs=runs,sweep=sweep,forecast=FALSE,calibration_verified=FALSE,input_basis="date_only_standin"),"r2-output/results.json",auto_unbox=TRUE,digits=NA)
cat("VECTOR_R2_PASS 22 original solver computations; all-stage parity, scenario influence, timing, invalid controls\n")
