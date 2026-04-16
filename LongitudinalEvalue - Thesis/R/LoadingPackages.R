# File: R/zzz.R

.onLoad <- function(libname, pkgname) {
  # Check and load ggplot2
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    install.packages("ggplot2")
  }
  library(ggplot2)

  # Check and load dplyr
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    install.packages("dplyr")
  }
  library(dplyr)

  # Check and load yuima
  if (!requireNamespace("yuima", quietly = TRUE)) {
    install.packages("yuima")
  }
  library(yuima)


if (!requireNamespace("np", quietly = TRUE)) {
  install.packages("np")
}
library(np)


if (!requireNamespace("matrixStats", quietly = TRUE)) {
  install.packages("matrixStats")
}
library(matrixStats)
}
