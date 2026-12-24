# Compiles every example of the book's language chapters and runs each one
# briefly, so that the book cannot drift from the package. Run from this
# folder: Rscript check_examples.R
library(ilike)
out = tempfile("ilike_examples_")
dir.create(out)
run = list(
  first.ilike = function(r) MCMC(r, results_path = out, results_name = "first", initial_values = list(list(theta = c(0, 0))),
                                 constants = list(proposal_covariance = 0.01 * diag(2)), seed = 1),
  schools.ilike = function(r) MCMC(r, results_path = out, results_name = "schools", seed = 1),
  ssm_sde_drift.ilike = function(r) for (a in c("linear_noise", "strang", "twisted"))
    PF(r, algorithm = a, results_path = out, results_name = a, seed = 1),
  ode_subjects.ilike = function(r) MCMC(r, results_path = out, results_name = "ode_subjects", seed = 1,
                                        initial_values = list(list(mu = 0, tau = 0.3, ke = 0.3, s = 0.3, ka = c(1, 1, 1)))),
  ode.ilike = function(r) MCMC(r, algorithm = "nuts", results_path = out, results_name = "ode", seed = 1,
                               initial_values = list(list(a = 0.5, b = 0.03, c = 0.8, d = 0.025, u0 = 30, v0 = 6, s = 0.3))),
  regression.ilike = function(r) MCMC(r, results_path = out, results_name = "regression", seed = 1),
  ising.ilike = function(r) MCMC(r, results_path = out, results_name = "ising", seed = 1),
  smooth.ilike = function(r) MCMC(r, results_path = out, results_name = "smooth", seed = 1),
  user_functions.ilike = function(r) MCMC(r, algorithm = "mcmc", results_path = out, results_name = "user", seed = 1),
  r_functions.ilike = function(r) MCMC(r, results_path = out, results_name = "r", seed = 1),
  abc.ilike = function(r) { SMC_with_MCMC(r, algorithm = "abc_smc", results_path = out, results_name = "abc_smc", seed = 1)
                            MCMC(r, algorithm = "mcmc", results_path = out, results_name = "abc", seed = 1,
                               initial_values = list(list(theta = 1))) },
  pmmh.ilike = function(r) MCMC(r, results_path = out, results_name = "pmmh", seed = 1,
                                initial_values = list(list(a = 0.5))),
  enki.ilike = function(r) IENKI(r, results_path = out, results_name = "enki", seed = 1),
  ssm.ilike = function(r) { KF(r, algorithm = "kf", results_path = out, results_name = "kf")
                            PF(r, algorithm = "pf", results_path = out, results_name = "pf", seed = 1)
                            EnKF(r, algorithm = "enkf", results_path = out, results_name = "enkf", seed = 1) },
  ssm_guided.ilike = function(r) { PF(r, algorithm = "bootstrap", results_path = out, results_name = "bootstrap", seed = 1)
                                   PF(r, algorithm = "guided", results_path = out, results_name = "guided", seed = 1) },
  mfds.ilike = function(r) MFDS(r, results_path = out, results_name = "mfds", seed = 1),
  tsmc.ilike = function(r) SMC_with_MCMC(r, results_path = out, results_name = "tsmc", seed = 1),
  dc_smc.ilike = function(r) { SMC(r, algorithm = "dc_sir", number_of_particles = 100, seed = 1)
                               SMC(r, algorithm = "dc_smc", number_of_particles = 100, results_path = out,
                                   results_name = "dc_smc", seed = 1)
                               SMC(r, algorithm = "dc_nodes", number_of_particles = 100, seed = 1)
                               print(dc_tree(r, "dc_automatic")) },
  smc_rounds.ilike = function(r) SMC_with_MCMC(r, algorithm = "rounds", number_of_particles = 100, results_path = out,
                                               results_name = "smc_rounds", seed = 1),
  dc_pmmh.ilike = function(r) MCMC(r, results_path = out, results_name = "dc_pmmh", seed = 1,
                                   initial_values = list(list(tau = 1, mu0 = -2))),
  finite_state.ilike = function(r) MCMC(r, results_path = out, results_name = "finite_state", seed = 1,
                                        initial_values = list(list(p = 0.5))),
  energy_score.ilike = function(r) { MCMC(r, algorithm = "mcmc", results_path = out, results_name = "energy_score", seed = 1,
                                           initial_values = list(list(theta = 2)))
                                      SMC_with_MCMC(r, algorithm = "smc", results_path = out, results_name = "energy_score_smc", seed = 1) },
  energy_score_gradient.ilike = function(r) MCMC(r, algorithm = "mala", results_path = out, results_name = "energy_gradient",
                                                 seed = 1, initial_values = list(list(theta = 2))),
  prequential.ilike = function(r) SMC_with_MCMC(r, results_path = out, results_name = "prequential", seed = 1),
  pro.ilike = function(r) MCMC(r, results_path = out, results_name = "pro", seed = 1,
                               initial_values = list(list(mu = c(-1, -0.5, 0.5, 1)))),
  wasserstein_abc.ilike = function(r) SMC_with_MCMC(r, results_path = out, results_name = "wasserstein_abc", seed = 1),
  pro_regression.ilike = function(r) MCMC(r, results_path = out, results_name = "pro_regression", seed = 1),
  gibbs_loss.ilike = function(r) MCMC(r, results_path = out, results_name = "gibbs_loss", seed = 1,
                                      initial_values = list(list(theta = 2))),
  finite_state_inner.ilike = NULL,  # (compiled only: its data and p come from finite_state.ilike)
  ssm_inner.ilike = NULL  # (compiled only: its data and a come from pmmh.ilike)
)
files = list.files(".", pattern = "\\.ilike$")
missing = setdiff(files, c(names(run), "ssm_inner.ilike", "finite_state_inner.ilike"))
if (length(missing) > 0) stop("no run given for: ", paste(missing, collapse = ", "))
for (f in files)
{
  cat(f, ": ", sep = "")
  recipe = compile(f)
  if (!is.null(run[[f]])) run[[f]](recipe)
  cat("ok\n")
}
# (the SMC chapter's mixture example, a file of the package: compiled only)
cat("extdata/tsmc_galaxy.ilike: "); compile(system.file("extdata", "tsmc_galaxy.ilike", package = "ilike")); cat("ok\n")
unlink(out, recursive = TRUE)
