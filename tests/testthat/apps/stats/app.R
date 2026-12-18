# App used by the Outliers browser tests in test-browser.R.
# When testing a development copy, CHERRYPICKER_DEV_PATH points at it.
dev_path <- Sys.getenv("CHERRYPICKER_DEV_PATH")
if (nzchar(dev_path)) {
  pkgload::load_all(dev_path, quiet = TRUE, export_all = FALSE)
} else {
  library(cherryPicker)
}

# y: 1..48 plus two far values (rows 49 and 50)
test_data <- data.frame(x = 1:50, y = c(1:48, 150, 200))

run_app(c("outliers", "impute", "stats"), data = test_data, local = FALSE)