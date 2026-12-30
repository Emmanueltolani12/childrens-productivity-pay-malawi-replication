# run_all.R -- runs the analysis in order, from the package root:  Rscript run_all.R
# One log per script in logs/; stops at the first error. Results go to output/; Results/ holds those of the paper.
if (!file.exists("code/00_setup.R")) stop("Run run_all.R from the package root (the folder that holds code/).")
missing <- file.path("data", unique(read.csv("data/codebook.csv")$file))
missing <- missing[!file.exists(missing)]
if (length(missing)) stop("Missing data files, see README.md:\n", paste(missing, collapse = "\n"))
Sys.setenv(OMP_NUM_THREADS = 4)
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
dir.create("logs", showWarnings = FALSE)
steps <- sort(list.files("code", pattern = "^[0-9]{2}_.*[.]R$"))
steps <- steps[!startsWith(steps, "00_")]
cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "start\n")
for (s in steps) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), s, "\n")
  log <- file.path("logs", sub("[.]R$", ".log", s))
  if (system2(rscript, file.path("code", s), stdout = log, stderr = log) != 0) stop(s, " failed; see ", log)
}
cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "finished\n")
