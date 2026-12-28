# Runs the R code of the tutorials, a chapter at a time: Rscript tools/run_tutorials.R <folder of compile_examples.py> [chapter labels]
args = commandArgs(TRUE); out = normalizePath(args[1]); here = normalizePath(".")
lines = readLines(file.path(here, "tutorials.Rmd")); library(ilike); options(ilike.progress = FALSE, width = 110)
heads = grep("^# .*\\{#", lines); labels = sub(".*\\{#([a-z-]+)\\}.*", "\\1", lines[heads]); ends = c(heads[-1] - 1, length(lines))
setwd(file.path(out, "tutorials")); file.copy(file.path(here, "examples", c("lv_model.ilike", "two_clusters.ilike")), ".")
# (compile_examples.py adds a model to a file that has none; these are compiled together with a file of the package)
write_alone = function() for (f in c("split_moves.ilike", "long_path.ilike")) { b = which(lines == paste("//", f)); writeLines(lines[b:(b + which(lines[-(1:b)] == "```")[1] - 1)], f) }
write_alone()
pdf(NULL)
for (h in seq_along(heads))
{
  if ((length(args) > 1) && !(labels[h] %in% args[-1])) next
  chunk = lines[heads[h]:ends[h]]; starts = grep("^```\\{r, eval=FALSE\\}", chunk); env = new.env()
  for (s in starts)
  {
    e = s + which(chunk[-(1:s)] == "```")[1]; cat("\n#### ", labels[h], " line ", heads[h] + s - 1, "\n", sep = ""); t0 = proc.time()[3]
    for (x in tryCatch(parse(text = chunk[(s + 1):(e - 1)]), error = function(e) { cat("PARSE ERROR", conditionMessage(e), "\n"); NULL }))
    {
      r = tryCatch(withCallingHandlers(withVisible(eval(x, env)), warning = function(w) { cat("WARNING:", conditionMessage(w), "\n"); invokeRestart("muffleWarning") }),
                   error = function(e) { cat("ERROR in", substr(deparse(x)[1], 1, 80), ":", conditionMessage(e), "\n"); NULL })
      if (!is.null(r) && r$visible) { v = r$value; if (is.list(v) && !is.data.frame(v)) str(v, max.level = 1, list.len = 12) else print(if (is.data.frame(v)) utils::head(v, 12) else utils::head(v, 40)) }
    }
    cat("(", round(proc.time()[3] - t0, 1), "s)\n", sep = "")
  }
}
