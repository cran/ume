Sys.setenv(
  OMP_THREAD_LIMIT = "1",
  OMP_NUM_THREADS = "1",
  R_DATATABLE_NUM_THREADS = "1"
)

library(testthat)
library(ume)

data.table::setDTthreads(1)

test_check("ume")
