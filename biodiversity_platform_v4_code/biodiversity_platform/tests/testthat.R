# Run from the project root:  Rscript tests/testthat.R
library(testthat)
Sys.setenv(BIODIV_AUTO_FETCH = "false", BIODIV_DATA_DIR = file.path(tempdir(), "biodiv_test"))
source("bootstrap.R")
test_dir("tests/testthat", reporter = "summary", stop_on_failure = TRUE)
