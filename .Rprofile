# Create directory structure (base R only - nothing loaded yet)
dirs <- c(
  "data-processed",
  "data-raw",
  "figures",
  "outputs",
  "R",
  "reports"
)

lapply(dirs, function(d) {
  dir.create(file.path(getwd(), d), showWarnings = FALSE, recursive = TRUE)
})

# Bootstrap and load renv
if (!file.exists("renv/activate.R")) {
  renv::init()
} else {
  source("renv/activate.R")
}

cat("\nWelcome to your R-Project:", basename(getwd()), "\n")
