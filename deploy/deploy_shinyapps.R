# Deploy the web app to shinyapps.io from the package source.
# Run it from the root of the package folder:  source("deploy/deploy_shinyapps.R")
# It builds a small folder with the app and the package code, then deploys that folder.
stopifnot(file.exists("DESCRIPTION"), file.exists("inst/app/app.R"))
dir <- file.path(tempdir(), "FishLBI-app"); unlink(dir, recursive = TRUE); dir.create(file.path(dir, "R"), recursive = TRUE)
file.copy("inst/app/app.R", dir)
file.copy("inst/app/www", dir, recursive = TRUE)
skip <- c("zzz.R", "FishLBI-package.R")
for (f in list.files("R", full.names = TRUE)) if (!basename(f) %in% skip) file.copy(f, file.path(dir, "R"))
rsconnect::deployApp(dir, appName = "FishLBI")
