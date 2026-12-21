# Paired historical replay (research only)

Extends the existing `resilientsims` wrapper. No changes to LANL solver source, master, the original wrapper branch, operational configuration, or published data.

The original R solver passed acceptance in [GitHub Actions run 50895318763](https://github.com/TheResilientCollective/mosquito_model_sandiego/actions/runs/50895318763), at commit `42326aaa993adceecd0bead24c6c2199da2d6a17`. The [artifact](https://github.com/TheResilientCollective/mosquito_model_sandiego/actions/runs/50895318763/artifacts/17476654855) SHA-256 is `e603d04c91929e0637052552041e0d057d6f2f3c69e34e9c6f2d5395d0150706`. The paired CSV SHA-256 is `c9b23e0bebcdcb5a1150cf0ec2fcd9fda4fbe8250c561ebc05c7c9c498c23317`.

All 28 dates (2024-07-01 through 2024-07-28) and values were inspected. Acceptance verifies reference-wrapper parity, zero-effect parity, date alignment, preintervention parity, finite and distinct intervention outputs, and invalid-control rejection.

Inputs are repository historical weather and fitted parameters with a date-only stand-in trap file. The replay is **not** independent County-data calibration, a forecast, measured efficacy, or a treatment recommendation. The output is log(model population + 0.5), not mosquitoes per trap-night or human incidence.

The active functions are in `mosq_param_funcs.R`, not the separate unused `mosq_intervention_funcs.R`. Adult effects are applied on the listed days, not continuously; larval treatment-day factors may be applied multiple times. Preserve original equations pending scientific-owner review. The UI presents parameter values, not net mortality.

`wrap.toml` and deployed payloads use a distinct research simulator identity, a branch ref, no production output template, and public stand-in inputs. Do not submit to a production API or publish as forecasts. Run the existing rs-wrap check before authorized registration; confirm restricted input and result access, then verify actual protected Sims run IDs. County data and current forecast weather remain separate gates.

Hub display implementation: https://github.com/center4health/ResilientHub2/pull/162. Parent: https://github.com/center4health/ResilientHub2/issues/161.


## Dedicated Sims registration (R1)

Name: `LANL Aedes San Diego - Historical Replay R1`, version 0.2.0.
Configuration: `sd_aedes_replay_2024_v1`.
The source refs point to `release/vector-replay-20261221`, created at the
verified R test commit `42326aaa993adceecd0bead24c6c2199da2d6a17`.
This is a release branch, not a cryptographically immutable tag; the
registration command checks the remote ref immediately before registration.
Do not advance the release branch.

The registered configuration will use the repository's own historical
weather and date-only stand-in (public inputs only); no County workbook,
S3 credentials, production output destination or scheduled jobs.

From an authorized checkout of `feat/vector-paired-replay` using Python 3.11+:
```sh
python resilientsims/register_replay.py
python -m unittest discover -s resilientsims -p test_register_replay.py -v
# In the existing approved operator environment, provision EPIMODEL_SIMS_URL
# and a dedicated full_access EPIMODEL_SIMS_API_KEY using server secrets.
python resilientsims/register_replay.py --apply --submit
```

The last command verifies the release ref, creates/reuses the named simulator
without PATCH/DELETE, waits for its build, creates/reuses the one configuration,
then submits/reuses baseline, larval and adult runs with the existing database
output mode and protected flag. It prints IDs and verifies returned dates,
units, evidence metadata, matched pre-intervention values and final values
against the recorded R experiment. No automatic retry of POST; reconcile
duplicate names or ambiguous writes before resuming. Do not equate protected
with private access: the existing API permissions are server-wide, so only
public research inputs and outputs belong in this release.

The local contract checks do not establish live API acceptance. The live
registration requires an authorized endpoint and dedicated credential;
neither is available in this chat environment. Do not repurpose Tabby
credentials, and do not paste credentials into chat, PRs or logs.
