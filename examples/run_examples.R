# Runs the examples of the "Examples" chapter and saves the output that the
# chapter plots (in output/). Run from this directory:
#   Rscript run_examples.R [section ...]
# where section is one or more of gaussian, smc, cv, lv_mcmc, lv_abc_smc, two_clusters, rl
# (default: all). The chapter does not run ilike itself.

library(ilike)

sections = commandArgs(trailingOnly = TRUE)
if (length(sections) == 0)
  sections = c("gaussian", "smc", "cv", "lv_mcmc", "lv_abc_smc", "two_clusters", "rl")

results = file.path(tempdir(), "ilike_examples")
dir.create(results, showWarnings = FALSE)

# keep every k-th iteration of each chain, to keep the stored output small
thin = function(output, k) output[output$Iteration %% k == 0, ]

if ("gaussian" %in% sections)
{
  timings = c()
  for (algorithm in c("rwm", "langevin", "barker"))
  {
    recipe = compile("gaussian_model.ilike")
    time = system.time(MCMC(recipe, algorithm = algorithm, results_name = algorithm, results_path = results,
                            initial_values = list(list(theta = 2)), seed = 1))[["elapsed"]]
    output = load_mcmc_output(file.path(results, algorithm))
    output$Algorithm = algorithm
    saveRDS(output, file.path("output", paste("gaussian_", algorithm, ".rds", sep = "")))
    timings[algorithm] = time
  }
  saveRDS(timings, file.path("output", "gaussian_timings.rds"))
}

if ("smc" %in% sections)
{
  recipe = compile("gaussian_model.ilike")
  log_evidence = SMC_with_MCMC(recipe, algorithm = "smc", results_name = "smc", results_path = results,
                               number_of_particles = 1000, smc_iterations_to_store = 1000, seed = 1)
  output = load_smc_output(file.path(results, "smc"))
  # keep the last MCMC iteration of each particle at each target
  output = output[output$Iteration == ave(output$Iteration, output$Target, FUN = max), ]
  saveRDS(list(log_evidence = log_evidence, output = output), file.path("output", "gaussian_smc.rds"))
}

if ("cv" %in% sections)
{
  pl = list(prior_mean = c(0, 0), prior_covariance = 100*diag(2))
  model = compile("cv_model.ilike")

  kf = KF(model, algorithm = "kf", results_name = "cv_kf", results_path = results, model_parameter_list = pl,
          kf_iterations_to_store = 21)
  pf_estimates = function(algorithm)
    sapply(1:50, function(s) PF(model, algorithm = algorithm, results_name = paste("cv", algorithm, s, sep = "_"),
                                 results_path = results, model_parameter_list = pl, number_of_particles = 100,
                                 seed = s))
  bootstrap = pf_estimates("bootstrap")
  guided_estimates = pf_estimates("guided")

  pf = PF(model, algorithm = "guided", results_name = "cv_pf", results_path = results, model_parameter_list = pl,
          number_of_particles = 1000, smc_iterations_to_store = 21, seed = 1)
  output = load_smc_output(file.path(results, "cv_pf"))
  PF(model, algorithm = "bootstrap", results_name = "cv_pf_bootstrap", results_path = results,
     model_parameter_list = pl, number_of_particles = 1000, smc_iterations_to_store = 21, seed = 1)
  bootstrap_output = load_smc_output(file.path(results, "cv_pf_bootstrap"))
  ess = rbind(data.frame(Filter = "Bootstrap", unique(bootstrap_output[, c("Target", "ISESS")])),
              data.frame(Filter = "Guided", unique(output[, c("Target", "ISESS")])))

  utils::data("constant_velocity_x", package = "ilike")
  saveRDS(list(kf = kf, bootstrap = bootstrap, guided = guided_estimates, pf_output = output, ess = ess,
               truth = constant_velocity_x[1:20, ]),
          file.path("output", "cv.rds"))
}

if ("lv_mcmc" %in% sections)
{
  lv = list()
  for (epsilon in c(1, 0.5))
  {
    pl = list(number_of_simulations = 10, tolerance = epsilon, proposal_covariance = 0.01*diag(3))
    recipe = compile("lv_model.ilike")
    name = paste("lv_abc_mcmc_", epsilon, sep = "")
    time = system.time(MCMC(recipe, algorithm = "abc_mcmc", results_name = name, results_path = results, model_parameter_list = pl,
                            initial_values = list(list(log_theta = log(c(1, 0.005, 0.6)))), seed = 1))[["elapsed"]]
    output = thin(load_mcmc_output(file.path(results, name)), 10)
    output$Epsilon = epsilon
    lv[[as.character(epsilon)]] = list(output = output, time = time)
  }
  saveRDS(lv, file.path("output", "lv_abc_mcmc.rds"))
}

if ("lv_abc_smc" %in% sections)
{
  # (the tolerance constant is not used: the SMC sets epsilon)
  pl = list(number_of_simulations = 10, proposal_covariance = 0.01*diag(3))
  recipe = compile("lv_model.ilike")
  time = system.time(log_evidence <- SMC_with_MCMC(recipe, algorithm = "abc_smc", results_name = "lv_abc_smc", results_path = results,
                                                   model_parameter_list = pl, number_of_particles = 1000,
                                                   smc_iterations_to_store = 1000, seed = 1))[["elapsed"]]
  output = load_smc_output(file.path(results, "lv_abc_smc"))
  # keep the state of each particle after its last MCMC iteration at each target
  output = output[output$Iteration == ave(output$Iteration, output$Target, FUN = max), ]
  saveRDS(list(log_evidence = log_evidence, output = output, time = time), file.path("output", "lv_abc_smc.rds"))
}

if ("two_clusters" %in% sections)
{
  # each run from every point in one cluster (and gibbs once from the true
  # allocation): the number of clusters and the Rand index against the true
  # allocation at each iteration, and the time
  recipe = compile("two_clusters.ilike")
  truth = rep(1:2, each = 100)
  same_truth = outer(truth, truth, "==")[upper.tri(diag(200))]
  run = function(algorithm, seed, start)
  {
    name = paste("two_clusters", algorithm, seed, length(start), sep = "_")
    time = system.time(MCMC(recipe, algorithm = algorithm, results_name = name, results_path = results,
                            initial_values = list(list(z = matrix(start, 200, 1))), seed = seed))[["elapsed"]]
    output = load_mcmc_output(file.path(results, name))
    Z = matrix(output$Value[output$ParameterName == "z"], ncol = 200, byrow = TRUE)
    data.frame(Algorithm = algorithm, Seed = seed, Start = if (length(start) == 1) "one" else "truth", Iteration = seq_len(nrow(Z)),
               Clusters = apply(Z, 1, function(z) length(unique(z))),
               Rand = apply(Z, 1, function(z) mean(outer(z, z, "==")[upper.tri(diag(200))] == same_truth)),
               Seconds = time)
  }
  runs = rbind(run("gibbs", 1, 1), run("gibbs", 1, truth),
               do.call(rbind, lapply(1:5, function(seed) rbind(run("split_merge", seed, 1), run("annealed", seed, 1)))))
  saveRDS(runs, file.path("output", "two_clusters.rds"))
}

if ("rl" %in% sections)
{
  # generalised Bayesian reinforcement learning on a small Markov decision process: Thompson sampling (n = 1) against
  # expected Thompson sampling (n = 50), each over 10 seeds (run four at a time)
  theta_true = 0.25; goal = 2; steps = 10; sigma = 0.5; actions = c(-1, 0, 1); episodes = 10
  grid = seq(-8, 10, by = 0.1); z = qnorm((1:20 - 0.5) / 20)
  # action values at a state with to_go transitions left, for the model at p: value iteration on a grid of states,
  # reward -(next state - goal)^2, the expectation over the noise by 20 equally weighted normal quantiles
  q = function(p, state, to_go)
  {
    theta = p$theta
    value = rep(0, length(grid))
    step = function(x, a) { nxt = outer(x + theta * a, sigma * z, "+")
                            rowMeans(-(nxt - goal)^2 + matrix(approx(grid, value, nxt, rule = 2)$y, nrow(nxt))) }
    for (h in seq_len(to_go - 1))
      value = do.call(pmax, lapply(actions, function(a) step(grid, a)))
    sapply(actions, function(a) step(state, a))
  }
  recipe = compile("rl_mdp.ilike")
  play = function(n, seed)
  {
    set.seed(seed); noise = matrix(rnorm(episodes * steps, 0, sigma), steps)
    s_all = c(); regret = numeric(episodes); previous = NULL; posterior = matrix(NA, episodes, 2)
    for (e in 1:episodes)
    {
      s = 0; a = c(); agent = 0; oracle = 0; x = 0
      for (t in 1:(steps - 1))
      {
        # before any data, the draws come from the prior
        values = if (is.null(previous)) Reduce(`+`, lapply(rnorm(n), function(th) q(list(theta = th), s[t], steps - t))) else
          thompson_sampling(previous, q, n = n, state = s[t], to_go = steps - t)$values
        a[t] = actions[which.max(values)]
        s[t + 1] = s[t] + theta_true * a[t] + noise[t, e]; agent = agent - (s[t + 1] - goal)^2
        # the oracle knows theta, and meets the same noise
        b = actions[which.max(q(list(theta = theta_true), x, steps - t))]
        x = x + theta_true * b + noise[t, e]; oracle = oracle - (x - goal)^2
      }
      regret[e] = oracle - agent
      new = list(s = s, a = c(a, 0), scored = length(s_all) + 2:steps)
      name = file.path(results, paste0("rl_n", n, "_", seed, "_", e))
      if (is.null(previous)) { first = recipe; first$data_override = new
        SMC_with_MCMC(first, results_name = basename(name), results_path = results, seed = e) } else
        continue_SMC(previous, new, first, results_name = basename(name), results_path = results, seed = e)
      previous = name; s_all = c(s_all, s)
      theta = sapply(smc_draws(name, 1000), function(p) p$theta)
      posterior[e, ] = c(mean(theta), sd(theta))
    }
    data.frame(n = n, seed = seed, episode = 1:episodes, regret = regret, mean = posterior[, 1], sd = posterior[, 2])
  }
  cases = expand.grid(seed = 1:10, n = c(1, 50))
  runs = parallel::mclapply(seq_len(nrow(cases)), function(i) play(cases$n[i], cases$seed[i]), mc.cores = 4)
  saveRDS(do.call(rbind, runs), file.path("output", "rl_regret.rds"))
}
