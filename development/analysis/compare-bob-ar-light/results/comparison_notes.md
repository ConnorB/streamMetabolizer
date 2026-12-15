# Comparison notes

**Models, in the order compared:**

1. **State space:** streamMetabolizer b_Kn_oipi_tr_plrckm.stan vs. Bob's https://raw.githubusercontent.com/robohall/metab_proc_err/a19438db8bfb37b377ed6fab95b33fccb3230517/metab_oipi_2.stan
2. **IID process error:** streamMetabolizer b_Kn_pi_tr_plrckm.stan vs. Bob's https://raw.githubusercontent.com/robohall/metab_proc_err/a19438db8bfb37b377ed6fab95b33fccb3230517/metab_pi_2.stan
3. **AR(1) light-varying process error:** streamMetabolizer b_Kn_pclv_eu_plrcko.stan (Euler) and b_Kn_pclv_tr_plrcko.stan (trapezoid) vs. Bob's https://raw.githubusercontent.com/robohall/metab_proc_err/a19438db8bfb37b377ed6fab95b33fccb3230517/metab_pi_ar_light_2.stan

**Sampling:** chains = 4, iter = 2000, warmup = 1000

**Important comparison details:**

1. All streamMetabolizer models use Bob's GPP, ER, and K600 priors. The state-space and IID models otherwise use the specs from Bob's `compare_streamMetabolizer.R`: streamMetabolizer's default trapezoid ODE method, reaeration from modeled DO, and default error-SD priors.
2. Bob's process-error SD (`sigproc`) is a per-timestep DO SD, while streamMetabolizer's `err_proc_iid_sigma` is a process-rate SD, so the raw values aren't directly comparable.
3. The streamMetabolizer IID process-error model in Bob's script (trapezoid method, `deficit_src = "DO_mod"`) predicts each observation one trapezoid step from the previous one; Bob's `metab_pi_2.stan` takes an Euler step. The `deficit_src = "DO_obs"` variant is also fitted.
4. Bob's script compares his IID process-error estimates with the streamMetabolizer state-space estimates. This document shows that comparison and also compares the two IID process-error models.
5. Both AR(1) models apply the AR likelihood across day boundaries, where the boundary residual is zero.
6. Both AR(1) models use half-normal(0, 1) for the baseline process SD and half-normal(0, 5) for the nonnegative light coefficient.
7. Bob indexes Euler process covariates at the incoming observation; streamMetabolizer indexes them at the start of each transition, as forward Euler does. A copy of Bob's AR(1) light model with start-of-step inputs matches the Euler model's daily K600 spread, pooled K600 SD, and K600-versus-ER R², so this timing explains most of the difference between the two models.
8. The streamMetabolizer AR(1) model uses the Euler method to match Bob's model; the trapezoid fit uses streamMetabolizer's default method with otherwise identical specs, to show how much the ODE method alone changes the estimates.
9. The trapezoid models without observation error had two generator problems, now fixed in `mm_generate_mcmc_file()`. With `deficit_src = "DO_obs"`, the scored observation appeared in its own prediction, which biased K600 low. With `deficit_src = "DO_mod"`, the model ran free from each day's first observation. Every streamMetabolizer fit uses the fixed models; the Stan files in `original_models/` are the generated files from before the fix, fitted only for the original-vs-fixed comparison.
10. The fixed trapezoid AR(1) model still diverges because of the funnel in the centered K600 pooling, which Bob's models share. A non-centered version (`test_models/noncentered/`) fitted with `adapt_delta = 0.95` removes the divergences without changing the estimates. `metab_bayes()` can't set `adapt_delta`, so the funnel fits call `rstan::sampling()` directly.
11. The trapezoid models with observation error and `deficit_src = "DO_obs"` also put the scored observation in its own prediction. `mm_generate_mcmc_file()` now adds the missing Jacobian term to them. They are fitted to simulated data and to the Gallatin data.
