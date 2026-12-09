library(tidyverse)

arquivos <- c(
  "03-resultados/csv/first_stage_buffer_density_sem_pontas_baseline.csv",
  "03-resultados/csv/second_stage_persistencia_longo_prazo.csv",
  "03-resultados/csv/second_stage_multidimensional_results_1950.csv",
  "03-resultados/csv/ols_baseline_results.csv",
  "03-resultados/csv/second_stage_distancia_continua.csv",
  "03-resultados/csv/second_stage_distancia_multidimensional.csv"
)

for (f in arquivos) {
  if (file.exists(f)) {
    cat("\n=======================================================\n")
    cat("ARQUIVO:", f, "\n")
    cat("=======================================================\n")
    df <- read_csv(f, n_max = 5, show_col_types = FALSE)
    print(colnames(df))
    print(head(df, 2))
  }
}
