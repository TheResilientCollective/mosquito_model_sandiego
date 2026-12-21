# Independent acceptance runner for historical weather replay only.
# Uses the existing ResilientSims main.R entry point, not an alternate solver.
# Run from repository root in the existing renv environment:
# Rscript resilientsims/test_paired_replay.R /tmp/vector-replay-results
suppressPackageStartupMessages(library(jsonlite))
args <- commandArgs(trailingOnly=TRUE)
root <- normalizePath(".")
output <- if (length(args)) args[1] else tempfile("vector-replay-")
dir.create(output, recursive=TRUE, showWarnings=FALSE)
output <- normalizePath(output)
input <- tempfile("vector-replay-input-")
dir.create(input)
on.exit(unlink(input, recursive=TRUE), add=TRUE)
stopifnot(file.copy("complete_model/Aedes_aegypti/Run_Model/SanDiego/Input/SanDiego_PBM_input_weather_dewpoint_0_2015to2024.csv", file.path(input,"weather.csv")))
stopifnot(file.copy("resilientsims/example/STANDIN_traps_daystep_only.csv", file.path(input,"traps.csv")))
run <- function(name, params=list(), expect_success=TRUE) {
  dir <- file.path(output,name)
  dir.create(dir, showWarnings=FALSE)
  f <- file.path(input,"runtime_parameters.json")
  # Empty object rather than an empty JSON array.
  if (!length(params)) writeLines("{}", f) else write_json(params,f,auto_unbox=TRUE)
  env <- c(paste0("SIMULATOR_CODE_DIR=",shQuote(root)),
           paste0("SIMULATOR_INPUT_DIR=",shQuote(input)),
           paste0("SIMULATOR_RUNTIME_PARAMS_FILE=",shQuote(f)),
           paste0("SIMULATOR_OUTPUT_DIR=",shQuote(dir)))
  status <- system2(file.path(R.home("bin"),"Rscript"), shQuote(file.path(root,"resilientsims/main.R")),
                    stdout=file.path(dir,"stdout.log"), stderr=file.path(dir,"stderr.log"), env=env)
  if (!expect_success) {stopifnot(status != 0L); return(invisible(NULL))}
  if (status != 0L) stop(name, " failed: ",paste(readLines(file.path(dir,"stderr.log")),collapse="\n"))
  r <- fromJSON(file.path(dir,"results.json"))
  x <- read.csv(file.path(dir,"mosquito_population.csv"))
  stopifnot(all(is.finite(x$log_population)), !anyDuplicated(x$date),
            r$summary$input_basis=="date_only_standin",
            identical(r$summary$forecast,FALSE), identical(r$summary$calibration_verified,FALSE))
  x
}
ref <- run("reference")
base_params <- list(replay_mode="paired_baseline",replay_start="2024-07-01",replay_days=28L)
baseline <- run("baseline",base_params)
stopifnot(nrow(baseline)==28L, identical(baseline$date,as.character(seq(as.Date("2024-07-01"),by="day",length.out=28))),
          isTRUE(all.equal(baseline$log_population,ref$log_population[match(baseline$date,ref$date)],tolerance=1e-12)))
intervention <- modifyList(base_params,list(replay_mode="paired_intervention",larval_days="8,15",larval_effect_pct=50L,larval_duration=7L))
zero <- run("zero_effect",modifyList(intervention,list(larval_effect_pct=0L)))
stopifnot(identical(zero$date,baseline$date), isTRUE(all.equal(zero$log_population,baseline$log_population,tolerance=1e-12)))
larval <- run("larval",intervention)
adult <- run("adult",modifyList(base_params,list(replay_mode="paired_intervention",adult_days="8",adult_effect_pct=50L)))
for (x in list(larval,adult)) {
  stopifnot(identical(x$date,baseline$date),identical(x$daystep,baseline$daystep),
            identical(x$lifestage,baseline$lifestage),
            isTRUE(all.equal(x$log_population[1:7],baseline$log_population[1:7],tolerance=1e-12)),
            any(abs(x$log_population-baseline$log_population)>1e-10))
}
run("invalid_day",modifyList(intervention,list(larval_days="29")),expect_success=FALSE)
run("invalid_window",modifyList(base_params,list(replay_start="2026-07-01")),expect_success=FALSE)
run("invalid_duplicate",modifyList(intervention,list(larval_days="8,8")),expect_success=FALSE)
comparison <- data.frame(date=baseline$date,daystep=baseline$daystep,lifestage=baseline$lifestage,
 baseline_log=baseline$log_population,larval_log=larval$log_population,adult_log=adult$log_population)
write.csv(comparison,file.path(output,"paired_historical_replay.csv"),row.names=FALSE)
write_json(list(status="passed",evidence_kind="historical_counterfactual",input_basis="date_only_standin",
 calibration_verified=FALSE,forecast=FALSE,unit="log_model_population_plus_0.5",
 checks=c("reference_parity","zero_effect_parity","calendar_alignment","preintervention_parity",
 "finite_and_nontrivial_effect","invalid_controls_rejected"),days=nrow(comparison)),
 file.path(output,"acceptance.json"),auto_unbox=TRUE,pretty=TRUE)
cat("PAIRED_REPLAY_ACCEPTANCE_PASS (date-only stand-in; not validated or forecast)\n")
unlink(input,recursive=TRUE)
