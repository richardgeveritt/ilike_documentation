# Compiles each example written by compile_examples.py: Rscript tools/compile_examples.R <folder>. Results in <folder>/results.tsv
out = normalizePath(commandArgs(TRUE)[1]); library(ilike); cat("ilike", as.character(packageVersion("ilike")), "\n")
index = read.delim(file.path(out, "index.tsv"), header = FALSE); log = file.path(out, "results.tsv"); done = character(0)
if (file.exists(log)) done = sub("\t.*", "", readLines(log))
for (i in seq_len(nrow(index)))
{
  file = index[i, 4]; if (file %in% done) next
  setwd(file.path(out, dirname(file)))
  r = tryCatch(check_ilike_model(basename(file)), error = function(e) paste("ERROR:", conditionMessage(e)))
  cat(file, "\t", gsub("[\n\t]+", " | ", substr(r, 1, 700)), "\n", sep = "", file = log, append = TRUE)
}
