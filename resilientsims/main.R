# ResilientSims entry point for the LANL mosquito population model (San Diego, Aedes aegypti).
#
# Reads inputs and parameters from where RS puts them, runs the model's own mosq_sim() unchanged,
# and writes mosquito_population.csv plus results.json to the output directory.
#
#   cd $SIMULATOR_CODE_DIR && Rscript resilientsims/main.R
#
# Run by hand from the repository root without any SIMULATOR_* variables, it uses the San Diego
# weather in the repository and the stand-in trap file in resilientsims/example/, and writes to
# output_rs/. See resilientsims/README.md.

suppressPackageStartupMessages({
  library(jsonlite)
  library(yaml)
})

say <- function(...) cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), ..., "\n", sep = " ")
fail <- function(...) {
  cat("ERROR:", ..., "\n", file = stderr())
  quit(status = 1)
}
env_or <- function(name, default) {
  value <- Sys.getenv(name, "")
  if (nzchar(value)) value else default
}

MODEL_SUBDIR <- "complete_model/Aedes_aegypti/Run_Model/SanDiego"
LIFESTAGES <- c("ActMosq", "TotMosq", "LP", "Eggs", "AllStages")
# Defaults live here; parameter_schema.json repeats them as documentation.
DEFAULTS <- list(
  lifestage = "ActMosq",
  alpha1 = -2.514493709671852,
  beta1 = -4.457398864610944,
  replay_mode = "reference",
  replay_start = "2024-07-01",
  replay_days = 28L,
  larval_days = "",
  larval_effect_pct = 0,
  larval_duration = 14L,
  adult_days = "",
  adult_effect_pct = 0,
  larval_function = "linear",
  larval_decay = 2,
  temperature_offset_c = 0,
  wetness_multiplier = 1
)

code_dir <- env_or("SIMULATOR_CODE_DIR", getwd())
model_dir <- file.path(code_dir, MODEL_SUBDIR)
by_hand <- !nzchar(Sys.getenv("SIMULATOR_INPUT_DIR"))
input_dir <- env_or("SIMULATOR_INPUT_DIR", "")
output_dir <- env_or("SIMULATOR_OUTPUT_DIR", file.path(getwd(), "output_rs"))
params_file <- env_or("SIMULATOR_RUNTIME_PARAMS_FILE", "")

input_path <- function(name, by_hand_path) {
  if (by_hand) file.path(code_dir, by_hand_path) else file.path(input_dir, name)
}
weather_file <- input_path(
  "weather.csv", file.path(MODEL_SUBDIR, "Input/SanDiego_PBM_input_weather_dewpoint_0_2015to2024.csv")
)
traps_file <- input_path("traps.csv", "resilientsims/example/STANDIN_traps_daystep_only.csv")
fitted_file <- file.path(model_dir, "Input/fitted_params.csv")
config_template <- file.path(model_dir, "simulator_config.yaml")

# 1. Parameters --------------------------------------------------------------------------------
params <- list()
if (nzchar(params_file) && file.exists(params_file)) {
  raw <- fromJSON(params_file, simplifyVector = TRUE)
  if (!is.list(raw) || (length(raw) && is.null(names(raw))) || anyDuplicated(names(raw))) fail("runtime parameters must be a JSON object with unique keys")
  if (length(raw) && any(vapply(raw, is.null, logical(1)))) fail("null runtime parameters are not supported")
  params <- raw
}
unknown <- setdiff(names(params), names(DEFAULTS))
if (length(unknown) > 0) fail("unknown parameters:", paste(unknown, collapse = ", "))
params <- modifyList(DEFAULTS, params)
if (!(params$lifestage %in% LIFESTAGES)) {
  fail("lifestage must be one of", paste(LIFESTAGES, collapse = ", "), "- got", params$lifestage)
}
for (name in c("alpha1", "beta1")) {
  if (!is.numeric(params[[name]]) || length(params[[name]]) != 1 || !is.finite(params[[name]])) {
    fail(name, "must be a finite number")
  }
}
# Do not infer scientific efficacy, doses, date alignment or supported species.
if (!is.character(params$replay_mode) || length(params$replay_mode) != 1L ||
    !params$replay_mode %in% c("reference", "paired_baseline", "paired_intervention")) {
  fail("invalid replay_mode")
}
whole <- function(x, lo, hi) is.numeric(x) && length(x) == 1L && is.finite(x) &&
  x == floor(x) && x >= lo && x <= hi
if (!whole(params$replay_days, 7, 28) || !params$replay_days %in% c(7, 14, 28) ||
    !whole(params$larval_effect_pct, 0, 100) || !whole(params$adult_effect_pct, 0, 100) ||
    !whole(params$larval_duration, 1, 28)) fail("invalid replay controls")
if (!is.character(params$replay_start) || length(params$replay_start) != 1L ||
    !grepl("^\\d{4}-\\d{2}-\\d{2}$", params$replay_start)) fail("invalid replay date")
replay_start <- tryCatch(as.Date(params$replay_start), error=function(e) as.Date(NA))
if (is.na(replay_start) || format(replay_start) != params$replay_start) fail("invalid replay date")
parse_days <- function(x) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) fail("invalid application days")
  if (!nzchar(x)) return(integer())
  if (!grepl("^[0-9]+(,[0-9]+)*$", x)) fail("invalid application days")
  days <- suppressWarnings(as.numeric(strsplit(x, ",", fixed=TRUE)[[1]]))
  if (length(days) > 8L || any(!is.finite(days)) || any(days < 1 | days > params$replay_days) ||
      anyDuplicated(days)) fail("application days outside window or duplicated")
  sort(as.integer(days))
}
larval_days <- parse_days(params$larval_days)
adult_days <- parse_days(params$adult_days)
if (length(larval_days) + length(adult_days) > 8L) fail("too many applications")
bounded <- function(x, lo, hi) is.numeric(x) && length(x)==1L && is.finite(x) && x>=lo && x<=hi
if (!is.character(params$larval_function) || length(params$larval_function)!=1L ||
    !params$larval_function %in% c("linear","exponential","constant") ||
    !bounded(params$larval_decay,0.25,4) || !bounded(params$temperature_offset_c,-3,3) ||
    !bounded(params$wetness_multiplier,0.75,1.25)) fail("invalid sensitivity controls")
if (params$replay_mode == "reference" && (params$temperature_offset_c!=0 || params$wetness_multiplier!=1)) fail("environment sensitivity requires a bounded replay window")
if ((!length(larval_days) && params$larval_effect_pct != 0) ||
    (!length(adult_days) && params$adult_effect_pct != 0)) fail("effect requires application days")
if (params$replay_mode != "paired_intervention" &&
    (length(larval_days) || length(adult_days))) fail("applications require paired_intervention")
if (params$replay_mode == "paired_intervention" && !length(c(larval_days, adult_days)) && params$temperature_offset_c==0 && params$wetness_multiplier==1) fail("no applications or environmental change")
# Fitted coefficient sensitivity is permitted only in reference mode, which changes the entire historical trajectory.
if (params$replay_mode != "reference" &&
    (params$alpha1 != DEFAULTS$alpha1 || params$beta1 != DEFAULTS$beta1)) fail("paired replay locks fitted parameters")
say("parameters:", toJSON(params, auto_unbox = TRUE, digits = NA))

# 2. Inputs ------------------------------------------------------------------------------------
config_text <- readLines(config_template)
config <- yaml.load(paste(config_text, collapse = "\n"), eval.expr = TRUE)
wet_cols <- unlist(config$WETNESS$column)

check_csv <- function(path, label, expected) {
  if (!file.exists(path)) fail(label, "not found at", path)
  found <- names(read.csv(path, nrows = 1, check.names = FALSE))
  missing <- setdiff(expected, found)
  if (length(missing) > 0) {
    fail(
      label, "(", path, ") lacks columns:", paste(missing, collapse = ", "),
      "| expected:", paste(expected, collapse = ", "),
      "| found:", paste(found, collapse = ", ")
    )
  }
  read.csv(path, check.names = FALSE)
}
weather <- check_csv(weather_file, "weather.csv", c("Daystep", "TempC", "Daylighthrs", "Date", wet_cols))
traps <- check_csv(traps_file, "traps.csv", c("Daystep"))
fitted <- check_csv(fitted_file, "fitted_params.csv", c("parameter_names", "fit_parameters"))

if (!is.numeric(weather$Daystep) || anyNA(weather$Daystep) || any(diff(weather$Daystep) != 1)) fail("weather.csv: Daystep must be consecutive days")
if (!is.numeric(traps$Daystep) || anyNA(traps$Daystep) || !nrow(traps) ||
    any(!is.finite(traps$Daystep)) || any(traps$Daystep != floor(traps$Daystep)) ||
    length(unique(traps$Daystep[traps$Daystep > max(min(traps$Daystep), min(weather$Daystep))])) < 1L) fail("traps.csv: invalid or insufficient Daystep")
used <- weather[, c("Daystep", "TempC", "Daylighthrs", wet_cols)]
if (anyNA(used)) fail("weather.csv: missing values in", paste(names(used)[colSums(is.na(used)) > 0], collapse = ", "))
weather_dates <- as.Date(weather$Date)
if (anyNA(weather_dates)) fail("weather.csv: Date must be YYYY-MM-DD")
if (all(traps$Daystep > max(weather$Daystep))) fail("traps.csv: no Daystep inside the weather data")
warnings <- character()
input_basis <- if (!"muMosq" %in% names(traps) || all(is.na(traps$muMosq))) "date_only_standin" else "counts_present_not_validated"
if (input_basis == "date_only_standin") {
  warnings <- c(warnings, "traps.csv holds no counts (a stand-in); it only sets the simulation start")
}
say(
  "weather:", nrow(weather), "days,", format(min(weather_dates)), "to", format(max(weather_dates)),
  "| traps:", nrow(traps), "rows from Daystep", min(traps$Daystep)
)

# 3. Model -------------------------------------------------------------------------------------
# The model builds every path as paste0(MODEL_BASE_PATH, <relative path>), so give it a base
# directory in tempdir() that links to the shipped code and to this run's inputs, and a copy of
# its config with only the four path lines changed.
base <- file.path(tempdir(), "mosquito_model")
dir.create(file.path(base, "Input"), recursive = TRUE, showWarnings = FALSE)
invisible(file.symlink(file.path(model_dir, "Code"), file.path(base, "Code")))
if (params$temperature_offset_c==0 && params$wetness_multiplier==1) {
  invisible(file.symlink(normalizePath(weather_file), file.path(base, "Input/weather.csv")))
} else {
  # Modify only the selected kept-window days, not the burn-in. RH MA is a proxy,
  # not a physical water-volume estimate; bounded scale is experimental.
  if (!identical(wet_cols, "RelHumidityMA")) fail("unsupported wetness forcing")
  chosen <- weather_dates >= replay_start & weather_dates <= replay_start + params$replay_days - 1L
  weather$TempC[chosen] <- weather$TempC[chosen] + params$temperature_offset_c
  weather$RelHumidityMA[chosen] <- pmin(1,pmax(0,weather$RelHumidityMA[chosen]*params$wetness_multiplier))
  write.csv(weather,file.path(base,"Input/weather.csv"),row.names=FALSE)
}
invisible(file.symlink(normalizePath(traps_file), file.path(base, "Input/traps.csv")))
invisible(file.symlink(normalizePath(fitted_file), file.path(base, "Input/fitted_params.csv")))

set_path <- function(lines, key, value) {
  hit <- grepl(paste0("^", key, ":"), lines)
  if (sum(hit) != 1) fail("simulator_config.yaml: expected one", key, "line")
  lines[hit] <- paste0(key, ': "', value, '"')
  lines
}
config_text <- set_path(config_text, "MODEL_BASE_PATH", paste0(base, "/"))
config_text <- set_path(config_text, "MOSQ_DATA_PATH", "Input/traps.csv")
config_text <- set_path(config_text, "EXT_DATA_PATH", "Input/weather.csv")
config_text <- set_path(config_text, "FIT_PARAM_DATA_PATH", "Input/fitted_params.csv")
config_file <- file.path(base, "simulator_config.yaml")
writeLines(config_text, config_file)

# Replay scenarios are historical counterfactuals on identical weather and
# initialization. Map relative days through the actual model TimeSeq, not
# weather Daystep or a guessed burn-in origin. Preserve reference-mode code.
if (params$replay_mode != "reference") {
  suppressPackageStartupMessages(library(dplyr))
  source(file.path(base, "Code/mosquito_model_source/data_import_function.R"))
  mapped <- yaml.load_file(config_file, eval.expr = TRUE)
  mapped$MOSQ_DATA_PATH <- file.path(base, "Input/traps.csv")
  mapped$EXT_DATA_PATH <- file.path(base, "Input/weather.csv")
  mapped$MODEL_RUN_TYPE <- "test"
  external <- data.import(mapped)$external
  replay_dates <- seq(replay_start, by="day", length.out=params$replay_days)
  output_dates <- as.Date(external$Date[external$TimeSeq >= mapped$BURNIN * 365])
  if (anyDuplicated(output_dates) || !all(replay_dates %in% output_dates)) fail("replay window not uniquely represented after burn-in")
  # Historical input has a duplicate 2015-01-01 before the kept window.
  # Look up only kept rows so that ambiguous pre-burn-in dates cannot win.
  kept <- external[external$TimeSeq >= mapped$BURNIN * 365, ]
  idx <- match(replay_dates, as.Date(kept$Date))
  replay_steps <- kept$TimeSeq[idx]
  if (anyNA(replay_steps) || any(diff(replay_steps) != 1)) fail("nonconsecutive replay steps")
  replace_yaml <- function(lines, key, value) {
    hit <- grepl(paste0("^      ", key, ":"), lines)
    if (sum(hit) != 1L) fail("unexpected config key:", key)
    lines[hit] <- paste0("      ", key, ": ", value)
    lines
  }
  vector_yaml <- function(days) if (!length(days)) "[]" else paste0("[", paste(replay_steps[days], collapse=", "), "]")
  fields <- list(
    LP_intervention_days=vector_yaml(larval_days),
    LP_intervention_function=paste0('"',params$larval_function,'"'),
    LP_intervention_decay=as.character(params$larval_decay),
    LP_intervention_percent=as.character(params$larval_effect_pct/100),
    LP_intervention_max_duration=as.character(params$larval_duration),
    Adult_intervention_days=vector_yaml(adult_days),
    Adult_intervention_function='"constant"',
    Adult_intervention_percent=as.character(params$adult_effect_pct/100),
    LP_intervention_recolonization_rate="0",
    Adult_recolonization_rate="0"
  )
  for (key in names(fields)) config_text <- replace_yaml(config_text, key, fields[[key]])
  writeLines(config_text, config_file)
  say("historical replay mapped to TimeSeq", min(replay_steps), "through", max(replay_steps))
}

say("running mosq_sim for", params$lifestage)
source(file.path(base, "Code/function_simulator.R"), chdir = TRUE)
population <- mosq_sim(params$alpha1, params$beta1, 0.01, params$lifestage, config_file)

# mosq_sim returns values only. Recover their dates the way it selects them: the model's own
# data.import() window, without the first BURNIN years.
run_config <- yaml.load_file(config_file, eval.expr = TRUE)
run_config$MOSQ_DATA_PATH <- paste0(run_config$MODEL_BASE_PATH, run_config$MOSQ_DATA_PATH)
run_config$EXT_DATA_PATH <- paste0(run_config$MODEL_BASE_PATH, run_config$EXT_DATA_PATH)
external <- data.import(run_config)$external
kept <- external[external$TimeSeq >= run_config$BURNIN * 365, ]
n_population <- if (is.data.frame(population)) nrow(population) else length(population)
if (nrow(kept) != n_population) {
  fail("date recovery mismatch:", nrow(kept), "dates for", length(population), "values")
}
if (!n_population || any(!is.finite(as.matrix(population)))) fail("model returned empty or nonfinite values")

# 4. Outputs -----------------------------------------------------------------------------------
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
series <- if (params$lifestage=="AllStages") {
  data.frame(date=format(as.Date(kept$Date)),daystep=kept$Daystep,population)
} else data.frame(date=format(as.Date(kept$Date)),daystep=kept$Daystep,lifestage=params$lifestage,log_population=population)
if (params$replay_mode != "reference") {
  series <- series[series$date >= format(replay_start) &
    series$date <= format(replay_start + params$replay_days - 1L), ]
  if (nrow(series) != params$replay_days || anyDuplicated(series$date)) fail("replay result window mismatch")
}
write.csv(series, file.path(output_dir, "mosquito_population.csv"), row.names = FALSE)
say("wrote mosquito_population.csv:", nrow(series), "days")

# 5. results.json ------------------------------------------------------------------------------
results <- list(
  summary = list(
    model = "LANL mosquito population model, Aedes aegypti, San Diego",
    lifestage = params$lifestage,
    alpha1 = params$alpha1,
    beta1 = params$beta1,
    first_date = series$date[1],
    last_date = series$date[nrow(series)],
    days = nrow(series),
    weather_last_date = format(max(weather_dates)),
    evidence_kind = if (params$replay_mode == "reference") "historical_weather_replay" else "historical_counterfactual",
    replay_mode = params$replay_mode,
    input_basis = input_basis,
    unit = "log_model_population_plus_0.5",
    calibration_verified = FALSE,
    forecast = FALSE,
    scenario_parameters = params,
    warnings = I(as.list(warnings))
  ),
  output_manifest = I(list("mosquito_population.csv")),
  plots = I(list()),
  history = I(list())
)
write_json(results, file.path(output_dir, "results.json"), auto_unbox = TRUE, digits = NA, pretty = TRUE)
say("done")
