# Writes the book as plain markdown for AI assistants (https://llmstxt.org):
#
#   docs/llms.txt       an index: what ilike is, and a link to each chapter
#   docs/llms-full.txt  the whole book, as one markdown file
#   docs/llms-core.txt  the part needed to write ilike files, as one file: some
#                       chapters whole (core_chapters), and from others
#                       (short_chapters) what each entry is, its syntax and its
#                       example. It is sent whole to a model at the start of
#                       every chat of ilike_assistant(), so keep it small.
#
# GitHub Pages serves them next to the book, so assistants can fetch
# https://richardgeveritt.github.io/ilike_documentation/llms-full.txt, and
# ilike::ilike_assistant() reads llms-core.txt and llms-full.txt from there.
#
# Uses base R only, and does not run the book's R code: it reads the .Rmd
# sources. Code chunks the reader sees are kept as code; a hidden chunk that
# prints an example file (cat(readLines(...)), show_file(), show_algorithm())
# is replaced by the file's text; other hidden chunks (set-up, plots) are
# dropped. Run from this folder, after rendering the book (_build.sh does):
#   Rscript _llms.R

site = "https://richardgeveritt.github.io/ilike_documentation"
output_dir = if (length(commandArgs(TRUE)) > 0) commandArgs(TRUE)[1] else "docs"
core_chapters = c("index.Rmd", "choosing.Rmd", "file.Rmd", "statements.Rmd", "distributions.Rmd")
short_chapters = c("factors.Rmd", "integrated.Rmd", "state-space.Rmd", "algorithms.Rmd", "moves.Rmd", "adaptation.Rmd",
                   "smc-settings.Rmd", "optimisers.Rmd", "functions.Rmd", "results.Rmd")

yml = readLines("_bookdown.yml")
chapters = trimws(strsplit(sub(".*\\[(.*)\\].*", "\\1", grep("^rmd_files:", yml, value = TRUE)), ",")[[1]])
chapters = gsub("\"", "", chapters)

# The book's helpers for showing example files (examples.Rmd).
example_file = function(name) readLines(file.path("examples", name))
show_file = function(name) cat(example_file(name), sep = "\n")
show_algorithm = function(name, algorithm)
{
  lines = example_file(name)
  start = grep(paste("^algorithm ", algorithm, " ", sep = ""), lines)
  end = start - 1 + which(lines[start:length(lines)] == "}")[1]
  while (start > 1 && grepl("^//", lines[start - 1])) start = start - 1
  cat(lines[start:end], sep = "\n")
}
shows_a_file = "^\\s*(cat\\(readLines\\(\"[^\"]+\"\\), sep = \"\\\\n\"\\)|show_file\\(\"[^\"]+\"\\)|show_algorithm\\(\"[^\"]+\", \"[^\"]+\"\\))\\s*$"

# Labels {#label} of every heading, with the heading's text, so that
# \@ref(label) can be written as the name of the section it points to.
headings = list()
for (chapter in chapters)
{
  for (line in grep("^#+ .*\\{#[^}]+\\}", readLines(chapter), value = TRUE))
  {
    label = sub(".*\\{#([^}]+)\\}.*", "\\1", line)
    headings[[label]] = trimws(sub("\\{#[^}]+\\}", "", sub("^#+ ", "", line)))
  }
}

to_markdown = function(chapter)
{
  lines = readLines(chapter, warn = FALSE)
  fence = grepl("^---\\s*$", lines)
  if (length(lines) > 0 && fence[1])
    lines = lines[-(1:which(fence)[2])]
  out = character(0)
  i = 1
  while (i <= length(lines))
  {
    line = lines[i]
    if (grepl("^```\\{[A-Za-z]+", line))
    {
      engine = tolower(sub("^```\\{([A-Za-z]+).*", "\\1", line))
      end = i + which(grepl("^```\\s*$", lines[(i + 1):length(lines)]))[1]
      code = lines[(i + 1):(end - 1)]
      hidden = grepl("include\\s*=\\s*FALSE|echo\\s*=\\s*FALSE", line)
      language = if (engine == "rcpp") "cpp" else engine
      if (hidden && length(code) == 1 && grepl(shows_a_file, code))
        out = c(out, "```", capture.output(eval(parse(text = code))), "```")
      else if (!hidden)
        out = c(out, paste0("```", language), code, "```")
      i = end + 1
      next
    }
    if (!grepl("^# \\(APPENDIX\\)", line))
      out = c(out, line)
    i = i + 1
  }
  text = paste(out, collapse = "\n")
  text = gsub("<!--.*?-->", "", text, perl = TRUE)
  text = gsub("`r [^`]+[^` ] *`", "", text)
  text = gsub("!\\[([^]]*)\\]\\([^)]*\\)", "(Figure: \\1)", text)
  text = gsub("\\s*\\{#[^}]+\\}", "", text)
  text = gsub("\\s*\\{-\\}", "", text)
  for (label in regmatches(text, gregexpr("\\\\@ref\\(([^)]+)\\)", text))[[1]])
  {
    key = sub("\\\\@ref\\(([^)]+)\\)", "\\1", label)
    name = if (is.null(headings[[key]])) key else headings[[key]]
    text = gsub(label, paste0("\"", name, "\""), text, fixed = TRUE)
  }
  text
}

markdown = vapply(chapters, to_markdown, character(1))
# (the index of names is for readers of the pages: here it would only repeat the headings)
markdown = markdown[chapters != "names.Rmd"]

# A chapter cut down to its opening and, for each section, the heading, the
# first paragraph, the syntax and the example.
shorten = function(text)
{
  lines = strsplit(text, "\n", fixed = TRUE)[[1]]
  fenced = cumsum(grepl("^\\s*```", lines)) %% 2 == 1 | grepl("^\\s*```", lines)
  # blocks: runs of lines between empty lines, a fence being one block
  empty = lines == "" & !fenced
  block = cumsum(empty | (!fenced & grepl("^#+ ", lines)))
  out = character(0); first = TRUE; chapter = FALSE; example = FALSE
  for (b in unique(block[!empty]))
  {
    piece = lines[block == b & !empty]
    if (length(piece) == 0) next
    if (grepl("^#+ ", piece[1]) && !fenced[which(block == b & !empty)[1]])
    {
      chapter = grepl("^# ", piece[1]); first = TRUE; example = FALSE
      out = c(out, "", piece[1])
      piece = piece[-1]
      if (length(piece) == 0) next
    }
    code = grepl("^\\s*```", piece[1])
    keep = first || chapter || grepl("^\\*\\*(Syntax|Kind|Example)", piece[1]) || (code && example)
    if (keep) out = c(out, "", piece)
    first = FALSE
    example = grepl("^\\*\\*(Example|Syntax)", piece[1])
  }
  paste(out, collapse = "\n")
}
# (no date in the files: the same sources give the same files, whether they are
# made here or by the workflow .github/workflows/llms.yaml, so the two never
# conflict in git)
# (plain text, not an HTML comment: NotebookLM refused a file that began with "<!--")
note = paste0("This is the documentation of the R package ilike (", site, "), as plain text. ",
              "Model files are written in the ilike language; check one with ilike::compile().\n\n")
writeLines(paste0(note, paste(markdown, collapse = "\n\n")), file.path(output_dir, "llms-full.txt"))
short_note = paste0("The chapters below are shortened: each entry has what it does, its syntax and an example. For the arguments, ",
                    "defaults, refusals and advice, see the whole book (", site, "/llms-full.txt).\n\n")
writeLines(paste0(note, paste(markdown[core_chapters], collapse = "\n\n"), "\n\n", short_note,
                  paste(vapply(markdown[short_chapters], shorten, character(1)), collapse = "\n\n")),
           file.path(output_dir, "llms-core.txt"))

# The index: one line per chapter, linking to its page in the book.
links = vapply(chapters, function(chapter)
{
  # (a file may hold several chapters)
  first = grep("^# .*\\{#[^}]+\\}\\s*$", readLines(chapter), value = TRUE)
  if (length(first) == 0)
    return(NA_character_)
  label = sub(".*\\{#([^}]+)\\}.*", "\\1", first)
  title = trimws(sub("\\{#[^}]+\\}", "", sub("^# ", "", first)))
  page = paste0(label, ".html")
  if (chapter == "index.Rmd") page[1] = "index.html"
  paste0("- [", title, "](", site, "/", page, ")", collapse = "\n")
}, character(1))
links = links[!is.na(links)]
writeLines(c(
  "# ilike",
  "",
  "> ilike is an R package for Bayesian computation with intractable likelihoods. Models and the settings of the inference algorithms (MCMC, importance sampling, SMC, particle filters, Kalman and ensemble Kalman filters, ABC, synthetic likelihood) are written in .ilike files, in the ilike language, and compiled with ilike::compile().",
  "",
  "The ilike language is specific to this package, so its syntax should be taken from these documents rather than guessed from Stan, BUGS or R. A model file can be checked by compiling it with ilike::compile(\"model.ilike\"); errors give the file, line and column.",
  "",
  "## The book, as single files",
  "",
  paste0("- [llms-core.txt](", site, "/llms-core.txt): what is needed to write an ilike file: the language, models and distributions, and the syntax of every algorithm, move and setting"),
  paste0("- [llms-full.txt](", site, "/llms-full.txt): the whole book"),
  "",
  "## Chapters",
  "",
  links,
  "",
  "## Optional",
  "",
  "- [Package reference](https://richardgeveritt.github.io/ilike/): the R functions (with its own llms.txt)",
  "- [Source code](https://github.com/richardgeveritt/ilike): example model files are in inst/extdata"
), file.path(output_dir, "llms.txt"))

cat("Wrote", file.path(output_dir, c("llms.txt", "llms-core.txt", "llms-full.txt")), sep = "\n  ")
