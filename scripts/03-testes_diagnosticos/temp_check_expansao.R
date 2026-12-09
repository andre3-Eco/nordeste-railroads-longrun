suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
})

base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
if (inherits(base, "sf")) base <- st_drop_geometry(base)

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base <- base |> filter(state_abbr %in% ne_states)

cat("=== COMPARAÇÃO DAS VARIÁVEIS DE BUFFER REAL (1950 a 2003) ===\n")
cat("Diferença entre 1950 e 1969:\n")
cat(sprintf("  AMCs com densidade real alterada: %d de %d\n", sum(abs(base$densidade_buffer_real_1969 - base$densidade_buffer_real_1950) > 1e-6, na.rm=TRUE), nrow(base)))
cat(sprintf("  Média da densidade real 1950: %.6f\n", mean(base$densidade_buffer_real_1950, na.rm=TRUE)))
cat(sprintf("  Média da densidade real 1969: %.6f\n", mean(base$densidade_buffer_real_1969, na.rm=TRUE)))
cat(sprintf("  Média da densidade real 1985: %.6f\n", mean(base$densidade_buffer_real_1985, na.rm=TRUE)))
cat(sprintf("  Média da densidade real 2003: %.6f\n", mean(base$densidade_buffer_real_2003, na.rm=TRUE)))

cat("\n=== COMPARAÇÃO DAS VARIÁVEIS DE BUFFER SINTÉTICO (1950 a 2003) ===\n")
cat(sprintf("  Média da densidade sintética 1950: %.6f\n", mean(base$densidade_buffer_sintetica_1950, na.rm=TRUE)))
cat(sprintf("  Média da densidade sintética 1969: %.6f\n", mean(base$densidade_buffer_sintetica_1969, na.rm=TRUE)))
cat(sprintf("  Média da densidade sintética 1985: %.6f\n", mean(base$densidade_buffer_sintetica_1985, na.rm=TRUE)))
cat(sprintf("  Média da densidade sintética 2003: %.6f\n", mean(base$densidade_buffer_sintetica_2003, na.rm=TRUE)))

cat("\n=== COMPARAÇÃO DE PONTAS DE LINHA (NÓS TERMINAIS) ===\n")
painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)
for (y in c(1950, 1969, 1985, 1996, 2003)) {
  p_y <- painel_pontas |> filter(ano_corte == y) |> pull(code_amc) |> unique()
  cat(sprintf("  Ano %d: %d pontas excluídas | Amostra sem pontas: %d\n", y, length(p_y), nrow(base) - length(p_y)))
}
