# App used by the browser tests in test-browser.R.
# When testing a development copy, CHERRYPICKER_DEV_PATH points at it.
dev_path <- Sys.getenv("CHERRYPICKER_DEV_PATH")
if (nzchar(dev_path)) {
  pkgload::load_all(dev_path, quiet = TRUE, export_all = FALSE)
} else {
  library(cherryPicker)
}

test_data <- data.frame(
  x = 1:50,
  y = (1:50) %% 7,
  group = rep(c("a", "b"), 25)
)

run_app("picker", data = test_data, local = FALSE)
