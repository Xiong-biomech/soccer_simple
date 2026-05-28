required_pkgs <- c(
  "dplyr", "purrr", "readr", "readxl", "ggplot2", "tidyr", "tibble", "jsonlite"
)

ensure_packages <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, FUN.VALUE = logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    message("Installing missing packages: ", paste(missing, collapse = ", "))
    install.packages(missing)
  }
}

# Optional package for GIF creation. If unavailable, GIF export is skipped.
ensure_magick_if_requested <- function() {
  want_magick <- tolower(Sys.getenv("SOCCER_INSTALL_MAGICK", unset = "false"))
  if (want_magick != "true") {
    return(invisible(NULL))
  }

  if (!requireNamespace("magick", quietly = TRUE)) {
    message("Installing optional package: magick")
    install.packages("magick")
  }
}

message("Step 1/4: Checking required packages")
ensure_packages(required_pkgs)
ensure_magick_if_requested()

message("Step 2/4: Batch visualization and tidy export")
source(file.path("Scripts", "R", "soccer_visual_batch.R"), local = FALSE)

message("Step 3/4: Batch COM and angle extraction")
source(file.path("Scripts", "R", "soccer_joint_batch.R"), local = FALSE)

message("Step 4/4: Team-body modeling features")
source(file.path("Scripts", "R", "soccer_team_body_modeling.R"), local = FALSE)

message("Pipeline complete.")
