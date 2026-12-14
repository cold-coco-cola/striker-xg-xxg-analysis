# Run each stage in its own R process to release model matrices between fits.
scripts <- list.files("R", pattern = "^[0-9].*\\.R$", full.names = TRUE)
scripts <- scripts[order(sub("_.*", "", basename(scripts)), method = "radix")]
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
for (script in scripts) {
  message("Running ", script)
  status <- system2(rscript, shQuote(script))
  if (status != 0L) stop(script, " exited with status ", status)
}
