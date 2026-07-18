# Run every public figure and table script (data/public must already exist).
this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
r_dir <- dirname(normalizePath(this_script))
targets <- c(sprintf("Figure_%s.R", 1:5), "Table_1.R",
             sprintf("Supplementary_Figure_S%s.R", 1:6), "Supplementary_Tables.R")
for (target in targets) {
  message("Running ", target)
  status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(file.path(r_dir, target)))
  if (!identical(status, 0L)) stop("Script failed: ", target, call. = FALSE)
}
message("All public figures and tables were generated successfully.")
