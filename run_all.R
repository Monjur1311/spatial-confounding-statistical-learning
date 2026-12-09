# Run from repository root. Core spatial analysis works without Job Corps data.
packages <- c("mgcv", "MASS", "spdep", "spatialreg", "gstat")
if (file.exists("data/dataJC.csv")) packages <- c(packages, "car", "corrplot", "glmnet")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install packages first: ", paste(missing, collapse = ", "))
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
files <- sort(list.files("R", pattern = "[.]R$", full.names = TRUE))
if (!file.exists("data/dataJC.csv")) files <- files[!grepl("/0[12]_", files)]
run_section <- function(path) {
  name <- tools::file_path_sans_ext(basename(path))
  pdf(file.path("outputs/figures", paste0(name, ".pdf")), width = 10, height = 8)
  on.exit(dev.off(), add = TRUE)
  source(path, local = .GlobalEnv, print.eval = TRUE)
}
for (path in files) run_section(path)
writeLines(capture.output(sessionInfo()), "outputs/session-info.txt")
