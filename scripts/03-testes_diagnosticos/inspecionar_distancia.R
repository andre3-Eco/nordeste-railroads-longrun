library(tidyverse)

f <- "01-dados/processados/base_distancia_continua.rds"
if (file.exists(f)) {
  d <- readRDS(f)
  cat("base_distancia_continua.rds:\n")
  cat("Dim:", dim(d), "\n")
  cat("Colnames matching dist:\n")
  print(head(grep("dist", names(d), value = TRUE), 30))
} else {
  cat("base_distancia_continua.rds does not exist\n")
}

f_buffer <- "01-dados/processados/base_completa_integrada_buffer.rds"
if (file.exists(f_buffer)) {
  b <- readRDS(f_buffer)
  cat("\nbase_completa_integrada_buffer.rds:\n")
  cat("Dim:", dim(b), "\n")
  cat("Colnames matching dist:\n")
  print(grep("dist", names(b), value = TRUE))
}
