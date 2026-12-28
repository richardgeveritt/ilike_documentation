# Keeps old links working: for every page of the old book that the new one does
# not have (old_pages.txt), writes a small page in docs/ that sends the reader
# to the place that now has its label. Run after rendering the book.
output_dir = if (length(commandArgs(TRUE)) > 0) commandArgs(TRUE)[1] else "docs"
old = readLines("old_pages.txt")
pages = setdiff(list.files(output_dir, "[.]html$"), "404.html")
marker = "<!-- redirect from the old book -->"
content = lapply(file.path(output_dir, pages), function(f) paste(readLines(f, warn = FALSE), collapse = "\n"))
redirects = grepl(marker, content, fixed = TRUE)
pages = pages[!redirects]; content = content[!redirects]
ids = lapply(content, function(x) unique(sub("id=\"([^\"]+)\"", "\\1", regmatches(x, gregexpr("id=\"[^\"]+\"", x))[[1]])))
# sections that have gone, and where their readers should go
moved = c("mcmc-gaussian" = "mcmc", "reinforcement-learning" = "gallery-generalised-bayes", "choosing-missing" = "choosing",
          "moves" = "mcmc", "settings-of-the-run" = "inference", "writing-a-state-space-model" = "ssm")
# (the old book had a page for each error message)
messages = "^(cppf-|error-in-|parameters-operator-|the-constant-|the-recipe-has-)"
made = 0; home = character(0)
for (page in setdiff(old, pages))
{
  label = sub("[.]html$", "", page)
  if (label %in% names(moved)) label = moved[[label]]
  if (grepl(messages, label)) label = "debugging"
  at = which(vapply(ids, function(i) label %in% i, TRUE))[1]
  target = if (paste0(label, ".html") %in% pages) paste0(label, ".html") else if (is.na(at)) "index.html" else paste0(pages[at], "#", label)
  if (target == "index.html") home = c(home, page)
  writeLines(c("<!DOCTYPE html>", marker, "<html><head><meta charset=\"utf-8\"><title>This page has moved</title>",
               paste0("<meta http-equiv=\"refresh\" content=\"0; url=", target, "\">"),
               "<meta name=\"robots\" content=\"noindex\"></head>",
               paste0("<body><p>This page has moved to <a href=\"", target, "\">", target, "</a>.</p></body></html>")),
             file.path(output_dir, page))
  made = made + 1
}
cat(made, "redirects;", length(home), "to the first page:", home, "\n")
