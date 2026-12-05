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
LIFESTAGES <- c("ActMosq", "TotMosq", "LP", "Eggs")
# Defaults live here; parameter_schema.json repeats them as documentation.
DEFAULTS <- list(
  lifestage = "ActMosq",
  alpha1 = -2.514493709671852,
  beta1 = -4.457398864610944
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
  if (is.list(raw)) params <- raw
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

if (any(diff(weather$Daystep) != 1)) fail("weather.csv: Daystep must be consecutive days")
used <- weather[, c("Daystep", "TempC", "Daylighthrs", wet_cols)]
if (anyNA(used)) fail("weather.csv: missing values in", paste(names(used)[colSums(is.na(used)) > 0], collapse = ", "))
weather_dates <- as.Date(weather$Date)
if (anyNA(weather_dates)) fail("weather.csv: Date must be YYYY-MM-DD")
if (all(traps$Daystep > max(weather$Daystep))) fail("traps.csv: no Daystep inside the weather data")
warnings <- character()
if ("muMosq" %in% names(traps) && all(is.na(traps$muMosq))) {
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
invisible(file.symlink(normalizePath(weather_file), file.path(base, "Input/weather.csv")))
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
if (nrow(kept) != length(population)) {
  fail("date recovery mismatch:", nrow(kept), "dates for", length(population), "values")
}
if (!any(is.finite(population))) fail("the model returned no finite values")

# 4. Outputs -----------------------------------------------------------------------------------
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
series <- data.frame(
  date = format(as.Date(kept$Date)),
  daystep = kept$Daystep,
  lifestage = params$lifestage,
  log_population = population
)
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
    warnings = I(as.list(warnings))
  ),
  output_manifest = I(list("mosquito_population.csv")),
  plots = I(list()),
  history = I(list())
)
write_json(results, file.path(output_dir, "results.json"), auto_unbox = TRUE, digits = NA, pretty = TRUE)
say("done")
