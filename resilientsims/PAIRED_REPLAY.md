# Paired historical replay (research only)

Extends the existing `resilientsims` wrapper. No changes to LANL solver source, master, the original wrapper branch, operational configuration, or published data.

The original R solver passed acceptance in [GitHub Actions run 50895318763](https://github.com/TheResilientCollective/mosquito_model_sandiego/actions/runs/50895318763), at commit `42326aaa993adceecd0bead24c6c2199da2d6a17`. The [artifact](https://github.com/TheResilientCollective/mosquito_model_sandiego/actions/runs/50895318763/artifacts/17476654855) SHA-256 is `e603d04c91929e0637052552041e0d057d6f2f3c69e34e9c6f2d5395d0150706`. The paired CSV SHA-256 is `c9b23e0bebcdcb5a1150cf0ec2fcd9fda4fbe8250c561ebc05c7c9c498c23317`.

All 28 dates (2024-07-01 through 2024-07-28) and values were inspected. Acceptance verifies reference-wrapper parity, zero-effect parity, date alignment, preintervention parity, finite and distinct intervention outputs, and invalid-control rejection.

Inputs are repository historical weather and fitted parameters with a date-only stand-in trap file. The replay is **not** independent County-data calibration, a forecast, measured efficacy, or a treatment recommendation. The output is log(model population + 0.5), not mosquitoes per trap-night or human incidence.

The active functions are in `mosq_param_funcs.R`, not the separate unused `mosq_intervention_funcs.R`. Adult effects are applied on the listed days, not continuously; larval treatment-day factors may be applied multiple times. Preserve original equations pending scientific-owner review. The UI presents parameter values, not net mortality.

`wrap.toml` and deployed payloads use a distinct research simulator identity, a branch ref, no production output template, and public stand-in inputs. Do not submit to a production API or publish as forecasts. Run the existing rs-wrap check before authorized registration; confirm restricted input and result access, then verify actual protected Sims run IDs. County data and current forecast weather remain separate gates.

Hub display implementation: https://github.com/center4health/ResilientHub2/pull/162. Parent: https://github.com/center4health/ResilientHub2/issues/161.
