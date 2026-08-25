# Launcher for the harmonization script generator Shiny app.
# Run with shiny::runApp() from the repository root (or on Terra via RStudio).
# All app code lives in the hsgen package (R/); this file only loads it.
# shiny::runApp() sets the working directory to the app directory, so a
# development checkout (package not installed) is loaded from ".".
if (requireNamespace("hsgen", quietly = TRUE)) {
  library(hsgen)
} else {
  pkgload::load_all(".", quiet = TRUE)
}
hsgen::run_app()
