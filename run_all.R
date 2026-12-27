# Run each analysis in a clean R session from the repository root.
stopifnot(dir.exists("scripts"), dir.exists("data"))
files <- sort(list.files("scripts", pattern = "[.]R$", recursive = TRUE, full.names = TRUE))
stopifnot(length(files) == 11L)
if ("--svg" %in% commandArgs(trailingOnly = TRUE)) Sys.setenv(REVIEW_SVG = "1")
for (f in files) {
  message("Running ", f)
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(f)))
  if (status != 0L) stop("Failed to run ", f)
}
message("All analyses completed.")
