# Mosquito population model on ResilientSims

This directory runs LANL's mosquito population model for *Aedes aegypti* in San Diego
(`complete_model/Aedes_aegypti/Run_Model/SanDiego/`) as a ResilientSims (RS) simulator. The model
code is unchanged. `main.R` calls the model's own `mosq_sim()` and only decides where files come
from and where they go.

> **The trap file is a stand-in.** `simulator_config.yaml` reads a trap-count file,
> `Input/SanDiego_PBM_input_log_ma_aedes_mosquitoes_all_traps_0_2015to2024.csv`. That file is not
> in this repository and never was. In the model's plain run it decides only where the simulation
> starts. The example uses `example/STANDIN_traps_daystep_only.csv`: weekly trap dates taken from
> the weather file, with no counts. The tests below therefore show that the wrapper reproduces the
> authors' code path on identical inputs. They do not reproduce the authors' published results.

## Inputs

| Run input path | Format | Required columns | Where it should live |
|---|---|---|---|
| `weather.csv` | daily CSV, one row per day | `Daystep` (consecutive integers), `TempC`, `Daylighthrs`, `Date` (YYYY-MM-DD), and the wetness column(s) named in `WETNESS.column` of `simulator_config.yaml` (now `RelHumidityMA`) | A configuration. The example takes it from git (the repository's 2012-01-02..2024-12-31 file). A refreshed file belongs in S3 under a stable key. |
| `traps.csv` | CSV | `Daystep`. `muMosq`, `cost_weight` and `Date` are read only when fitting. | A configuration. The real file is probably county trap counts and not public, so it belongs in a private bucket, not git *(unconfirmed)*. |
| `fitted_params.csv` | CSV, `parameter_names`, `fit_parameters` | — | In the image (`code_files`). It ships with the model fit. |
| `simulator_config.yaml` | the model's own config | — | In the image. `main.R` rewrites only its four path lines, in a temporary copy. |

The weather file's other columns (dew point, precipitation, absolute humidity, …) are not used
with the current config. Weather could also be fetched from a URL at run time, but then the inputs
would not be recorded with the run. A configuration is the better choice.

The simulation runs from the start that the trap file sets (its first `Daystep` after the first
weather day, minus 14 days) to the last day of the weather. The first `BURNIN` years (3) are
dropped from the output. Nothing else depends on the current date.

## Parameters

`parameter_schema.json` lists the parameters. Defaults live in `main.R`, and a run without
parameters uses all of them.

| name | default | meaning |
|---|---|---|
| `lifestage` | `ActMosq` | `ActMosq` (active, biting adults), `TotMosq` (all adults), `LP` (larvae and pupae), `Eggs` |
| `alpha1` | -2.514493709671852 | juvenile mortality parameter, the San Diego fit |
| `beta1` | -4.457398864610944 | juvenile mortality parameter, the San Diego fit |

The model is deterministic: it draws no random numbers on this path, so it takes no seed. Unknown
parameter names and invalid values stop the run before the model starts.

## Outputs

- `mosquito_population.csv`, one row per simulated day after burn-in:
  - `date`: from the weather file's `Date`, YYYY-MM-DD;
  - `daystep`: the weather file's `Daystep`;
  - `lifestage`: as requested;
  - `log_population`: `log(population + 0.5)`, exactly the value the model returns.
  - Example: 3653 rows, 2015-01-01..2024-12-31.
- `results.json` (read by RS, not stored as a file):
  - `summary` holds the life stage, `alpha1`, `beta1`, the first and last date, the number of
    days, the last weather date and `warnings`;
  - `output_manifest` is `["mosquito_population.csv"]`.

With the deployed output template, the CSV lands at
`<bucket>/mosquito_sandiego/api_run/{timestamp}_run{run_id}/mosquito_population.csv`. The bucket
is not decided yet: it is `<SIMULATOR_BUCKET>` in `wrap.toml`. No consumer reads this output yet,
so the file name and columns above are the contract.

## Logs

The entry point writes timestamped progress lines to stdout, and on failure one `ERROR:` line to
stderr that names the file, the expected columns and the columns found. RS stores both streams
on the run as `container_logs`, and keeps no other log. The model's own `logger` setup is not
used on this path.

## Cost and resources

Measured in the clean-container test, linux/amd64 emulated on an arm64 Mac, so these are upper
bounds:

| | wall time | peak memory |
|---|---|---|
| `scheduled` (ActMosq, no parameters), 1 GB limit | 4.5 s | 369 MiB |
| `total_adults` (TotMosq), 512 MB limit | 4.8 s | 288 MiB |

Building the image takes about 6 minutes (emulated), and almost all of it is `renv::restore()`
of 141 packages from Posit Package Manager binaries. The model is single-threaded.
`resource_requirements` asks for 1 GB, 1 CPU and 600 s. A default run fits the scheduled
workflow's one-hour wait with a wide margin.

## Tests and what they showed

Run with `rs-wrap` from the epimodel repository (`uv run --project <epimodel> rs-wrap …`):

1. **Baseline:** the authors' `run_model.R` (5 arguments, default fit), in `rocker/r-ver:4.5.1`
   linux/amd64, with only the config's paths changed in a scratch copy and the stand-in trap
   file. ActMosq and TotMosq each gave 3653 values.
2. **Entry point alone** (`rs-wrap stage --run scheduled`, host R 4.4.1 on macOS arm64): the
   values match the baseline to within 7e-15. The baseline and the CSV both print 15
   significant digits, and the host runs a different R and CPU.
3. **Clean container** (`rs-wrap container-test --run scheduled`, then `--run total_adults
   --no-build --memory 512m`):
   - restore, run and results check passed;
   - output is identical to the baseline (difference 0.0) for both life stages;
   - nothing was written outside the output directory and /tmp;
   - a weather file without `Daylighthrs`/`RelHumidityMA` and an invalid `lifestage` both stopped
     with a clear message before the model ran.
4. **Local RS server:** not run; there was no local RS server in the test environment.
5. **Deployed RS:** not run; it needs this branch pushed and a person's go-ahead.

The example payloads are `payloads/deployed/*.json`, generated from `wrap.toml` with
`rs-wrap payloads`. `payloads/local/` holds machine paths and is git-ignored.

## What changed and what was left out

- **Changed:** nothing in the model. Added this directory: `main.R`, `parameter_schema.json`,
  `renv.lock` (R 4.5.1), `wrap.toml`, `payloads/deployed/`, and the stand-in trap file.
- **Left out of the image:**
  - `model_scripts/` and `config/` at the top level: older near-copies of the sources and a
    multi-HPU setup;
  - the weather file, which arrives through the configuration.
- **Attached but unused on this path:** the image installs everything the model attaches, but the
  run calls only `yaml`, `dplyr` and `readr` (through `tidyverse`) and `jsonlite`. `sp`, `logger`,
  `lubridate`, `stringr`, `ggplot2`, `ggpubr`, `subplex` and `optimx` are only attached by
  `library()` calls in the model's source files. Dropping them would mean editing those lines, a
  model-code change left for a person.

## Problems found in the model

1. The trap file named in the config is missing from the repository (see the top of this file).
2. `mosq_sim()` ignores its `init_val` argument. The initial condition comes from
   `fitted_params.csv`.
3. The model README says `run_model.R` takes 4 arguments, but it takes 5. The README also
   mentions `plot_model_intervals.R`, which is not in the repository.
4. `run_model.R` and `simulator_config.yaml` hold absolute paths from the author's machine, and
   `run_model.R` calls `setwd`.
5. The weather file's `Date` column has 2015-01-01 twice (Daystep 1096 and 1097). Every date
   before it is one day later than its `Daystep` implies. The output starts at Daystep 1097 and
   is unaffected, but the labels of earlier days look shifted.
6. The intervention days in the config (3866, 3896, …) count from the start of the simulation
   window, which the trap file sets, not from a calendar date. Their effect is 0 today.
7. The config's `FORECASTING` section is unused. The model runs only over observed weather, so a
   forecast needs forecast weather as input.
8. The weather file's name says 2015 to 2024, but it starts in 2012: the extra years are burn-in.
   `data.import()` also has its own 14-day burn-in.

## What remains for a person to decide

- **Trap data:** whether to supply the real trap file (and where, if it is private), or let the
  simulation start be a parameter instead. The second option changes which data the model reads.
- **Weather in production:** who produces the daily weather and how often. Whether it should be
  converted to this file's columns in the pipeline or in `main.R`.
- **Outputs:** the output bucket, and whether to publish `log(population + 0.5)` as the model
  returns it or counts as well. Whether one life stage per run is right, or all four in one run,
  which would call `mosq_sim()` four times.
- **Branch and API:** pushing this branch and registering the simulator on the deployed API.
- **Model fixes:** any change to the model code, such as the problems above or trimming the
  unused packages.
