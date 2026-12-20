# Runs the whole replication from the raw z-Tree files. From the package folder:  Rscript run_all.R
root <- Sys.getenv("REPLICATION_ROOT", unset = getwd()); Sys.setenv(REPLICATION_ROOT = root)
need <- c("dplyr", "tidyr", "ggplot2", "fixest")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) stop("Install these R packages first: ", paste(miss, collapse = ", "))
unlink(file.path(root, "output", "numbers.csv"))
for (s in c("01_build_data.R", "02_analysis.R", "03_figures.R", "04_check_against_stata.R", "05_paper_map.R")) {
  cat("\n=====", s, "=====\n"); t0 <- Sys.time(); sys.source(file.path(root, "R", s), envir = new.env())
  cat(sprintf("(%.0f s)\n", as.numeric(Sys.time() - t0, units = "secs")))
}
writeLines(capture.output(sessionInfo()), file.path(root, "output", "sessionInfo.txt"))
cat("\nAll done. Numbers: output/numbers.csv; tables: output/tables; figures: output/figures\n")
