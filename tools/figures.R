# The figures of the tutorials, drawn from short runs of their files:
#   Rscript tools/figures.R <folder of compile_examples.py>
# Lotka-Volterra uses the stored results of the book's examples (long runs).
folder = normalizePath(commandArgs(TRUE)[1]); here = normalizePath(".")
stored = normalizePath("examples/output")
suppressMessages({library(ilike); library(ggplot2)}); options(ilike.progress = FALSE)
setwd(file.path(folder, "tutorials")); theme_set(theme_bw(base_size = 11))
save_figure = function(name, plot, height = 3) { ggsave(file.path(here, "figures", paste0(name, ".png")), plot, width = 7, height = height, dpi = 150); cat("made", name, "\n") }
results = function(name) { unlink(name, recursive = TRUE); name }

recipe = compile("regression.ilike")
MCMC(recipe, results_name = results("fig_regression"), number_of_chains = 4, seed = 1,
     initial_values = list(list(alpha = c(0, 0, 0), b = 0, sigma = 1), list(alpha = c(3, 3, 3), b = -1, sigma = 2),
                           list(alpha = c(-3, 0, 3), b = 1, sigma = 0.5), list(alpha = c(3, 0, -3), b = 2, sigma = 1)))
d = subset(load_mcmc_output("fig_regression"), ParameterName == "b" & Iteration <= 2000)
save_figure("regression-trace", ggplot(d, aes(Iteration, Value, colour = factor(Chain))) + geom_line(linewidth = 0.3) +
              labs(x = "iteration", y = "b", colour = "chain"))

recipe = compile("schools_smc.ilike")
SMC(recipe, algorithm = "smc", results_name = results("fig_smc"), seed = 1)
d = subset(load_smc_output("fig_smc"), ParameterName == "mu")
d$Power = as.numeric(gsub("[^0-9.eE+-]", "", sub("^[^=]*=", "", d$TargetParameters)))
targets = unique(d[, c("Target", "Power")]); print(targets)
chosen = targets$Target[unique(round(seq(1, nrow(targets), length.out = 3)))]
d = subset(d, Target %in% chosen); d$Weight = ave(d$LogWeight, d$Target, FUN = function(w) exp(w - max(w))/sum(exp(w - max(w))))
d$Label = factor(signif(d$Power, 2))
save_figure("smc-powers", ggplot(d, aes(Value, weight = Weight, colour = Label)) + geom_density() +
              labs(x = expression(mu), y = "density", colour = "power"))

recipe = compile("tracking.ilike")
PF(recipe, algorithm = "bootstrap", results_name = results("fig_pf"), seed = 1)
d = subset(load_smc_output("fig_pf"), Dimension == 1)
data("constant_velocity_x", package = "ilike"); data("constant_velocity_y", package = "ilike")
q = function(v, w, p) { o = order(v); v[o][which(cumsum(w[o]) >= p*sum(w))[1]] }
s = do.call(rbind, lapply(split(d, d$Target), function(o) { w = exp(o$LogWeight - max(o$LogWeight)); data.frame(mean = sum(w*o$Value)/sum(w), low = q(o$Value, w, 0.025), high = q(o$Value, w, 0.975)) }))
s$time = seq_len(nrow(s)) - 1; s$truth = as.matrix(constant_velocity_x)[seq_len(nrow(s)), 1]; s$y = as.numeric(constant_velocity_y)[seq_len(nrow(s))]
save_figure("tracking", ggplot(s, aes(time)) + geom_ribbon(aes(ymin = low, ymax = high), fill = "steelblue", alpha = 0.3) +
              geom_line(aes(y = mean, linetype = "filtered mean")) + geom_line(aes(y = truth, linetype = "truth")) +
              geom_point(aes(y = y), size = 1.2) + labs(y = "position", linetype = NULL))

recipe = compile("simulator.ilike")
MCMC(recipe, algorithm = "mcmc", results_name = results("fig_abc_mcmc"), initial_values = list(list(theta = 1)), seed = 1)
SMC(recipe, algorithm = "abc_smc", results_name = results("fig_abc_smc"), seed = 1)
a = subset(load_mcmc_output("fig_abc_mcmc"), ParameterName == "theta" & Iteration > 1000)
b = subset(load_smc_output("fig_abc_smc"), ParameterName == "theta"); b = subset(b, Target == max(Target)); print(unique(b$TargetParameters))
w = exp(b$LogWeight - max(b$LogWeight))
d = rbind(data.frame(theta = a$Value, w = 1/nrow(a), Method = "ABC-MCMC, tolerance 0.5"), data.frame(theta = b$Value, w = w/sum(w), Method = "ABC-SMC, last tolerance"))
save_figure("simulator-abc", ggplot(d, aes(theta, weight = w, colour = Method)) + geom_density() +
              stat_function(fun = dnorm, args = list(mean = 0.880, sd = 0.442), aes(colour = "exact"), linetype = 2) +
              labs(x = expression(theta), y = "density", colour = NULL))

lv = do.call(rbind, lapply(readRDS(file.path(stored, "lv_abc_mcmc.rds")), function(r) r$output)); lv = subset(lv, Iteration > 5000)
lv$rate = exp(lv$Value); lv$Parameter = paste0("theta[", lv$Dimension, "]")
save_figure("lv-mcmc", ggplot(lv, aes(rate, colour = factor(Epsilon))) + geom_density() + facet_wrap(~Parameter, scales = "free", labeller = label_parsed) + scale_x_continuous(n.breaks = 4) + labs(y = "density", colour = "tolerance"))
smc = readRDS(file.path(stored, "lv_abc_smc.rds"))$output; smc$Tolerance = as.numeric(gsub("epsilon=|;", "", smc$TargetParameters))
save_figure("lv-smc-tolerances", ggplot(unique(smc[, c("Target", "Tolerance")]), aes(Target, Tolerance)) + geom_line() + geom_point() + scale_y_log10() + labs(x = "SMC step", y = "tolerance"), 2.6)
f = subset(smc, Target == max(Target)); f$w = ave(f$LogWeight, f$Dimension, FUN = function(w) exp(w - max(w))/sum(exp(w - max(w))))
m = subset(lv, Epsilon == 0.5)
d = rbind(data.frame(rate = exp(f$Value), Dimension = f$Dimension, w = f$w, Method = "ABC-SMC"), data.frame(rate = m$rate, Dimension = m$Dimension, w = 1/sum(m$Dimension == 1), Method = "ABC-MCMC"))
d$Parameter = paste0("theta[", d$Dimension, "]")
save_figure("lv-smc", ggplot(d, aes(rate, weight = w, colour = Method)) + geom_density() + facet_wrap(~Parameter, scales = "free", labeller = label_parsed) + scale_x_continuous(n.breaks = 4) + labs(y = "density", colour = NULL))

recipe = compile("trend.ilike")
fit = INLA(recipe, initial_values = list(s = 0.2, mu = 0), theta_derivatives = "differences", draws = 4000)
lines = readLines("trend.ilike"); y = eval(parse(text = sub("\\]", ")", sub(".*\\[", "c(", grep("y = \\[", lines, value = TRUE)[1]))))
rate = exp(fit$draws$mu + as.matrix(fit$draws[, paste0("x[", seq_along(y), "]")]))
d = data.frame(week = seq_along(y), y = y, mean = colMeans(rate), low = apply(rate, 2, quantile, 0.025), high = apply(rate, 2, quantile, 0.975))
save_figure("trend", ggplot(d, aes(week)) + geom_ribbon(aes(ymin = low, ymax = high), fill = "steelblue", alpha = 0.3) + geom_line(aes(y = mean)) + geom_point(aes(y = y), size = 1.4) + labs(y = "count"))
