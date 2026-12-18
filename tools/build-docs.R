# Run from the repository root with pkgdown and Pandoc installed.
# Rscript tools/build-docs.R /path/to/new-site-directory
build_docs <- function(output) {
  stopifnot(
    "Run this script from the WhatsR repository root" =
      identical(unname(read.dcf("DESCRIPTION", fields = "Package")[1, 1]), "WhatsR"),
    "Choose a new output directory" = !file.exists(output),
    "Create the parent of the output directory first" = dir.exists(dirname(output))
  )

  stage <- tempfile("whatsr-pkgdown-")
  dir.create(stage)
  on.exit(unlink(stage, recursive = TRUE))

  sources <- c("DESCRIPTION", "NAMESPACE", "LICENSE", "NEWS.md", "CITATION.cff",
               ".Rbuildignore",
               "_pkgdown.yml", "R", "man", "inst")
  stopifnot(all(file.copy(sources, stage, recursive = TRUE)))

  # Use a single copy of the figures in Git. pkgdown publishes man/figures
  # under reference/figures and rewrites matching image links on the homepage.
  figures <- file.path("docs", "reference", "figures")
  staged_figures <- file.path(stage, "man", "figures")
  dir.create(staged_figures, showWarnings = FALSE)
  assets <- list.files(figures, full.names = TRUE)
  stopifnot(length(assets) > 0L, all(file.copy(assets, staged_figures)))
  cat("^man/figures$\n", file = file.path(stage, ".Rbuildignore"), append = TRUE)

  readme <- readLines("README.md", encoding = "UTF-8")
  # The README guides live on GitHub, outside the generated website.
  readme <- gsub("](guides/", "](https://github.com/gesiscss/WhatsR/blob/master/guides/",
                 readme, fixed = TRUE)
  readme <- gsub("docs/reference/figures/)", "reference/figures/index.html)",
                readme, fixed = TRUE)
  readme <- gsub("docs/reference/figures/([[:alnum:]_-]+\\.html)(#[[:alnum:]_-]+)?\\)",
                "reference/figures/\\1\\2)", readme)
  readme <- gsub("docs/reference/figures/", "man/figures/", readme, fixed = TRUE)
  writeLines(readme, file.path(stage, "README.md"), useBytes = TRUE)

  pkgdown::build_site(
    stage, examples = FALSE, preview = FALSE, devel = FALSE, new_process = FALSE
  )
  files <- list.files(file.path(stage, "docs"), full.names = TRUE,
                      all.files = TRUE, no.. = TRUE)
  stopifnot(dir.create(output), all(file.copy(files, output, recursive = TRUE)))
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) {
  stop("Usage: Rscript tools/build-docs.R <new-output-directory>", call. = FALSE)
}
build_docs(args[[1L]])
