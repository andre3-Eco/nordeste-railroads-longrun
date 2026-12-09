# Test data loading and check columns
suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(sf)
})

base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
if (inherits(base, "sf")) base <- st_drop_geometry(base)

outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
if (inherits(outcomes_interp, "sf")) outcomes_interp <- st_drop_geometry(outcomes_interp)

base_dist <- readRDS("01-dados/processados/base_distancia_continua.rds")
if (inherits(base_dist, "sf")) base_dist <- st_drop_geometry(base_dist)

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base <- base |> filter(state_abbr %in% ne_states)

colunas_sobrepostas <- setdiff(intersect(names(base), names(outcomes_interp)), "code_amc")
base <- base |> 
  select(-all_of(colunas_sobrepostas)) |>
  left_join(outcomes_interp, by = "code_amc")

colunas_dist_sobrepostas <- setdiff(intersect(names(base), names(base_dist)), "code_amc")
base <- base |> 
  select(-all_of(colunas_dist_sobrepostas)) |>
  left_join(base_dist, by = "code_amc")

painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)
codes_pontas_1950 <- painel_pontas |> filter(ano_corte == 1950) |> pull(code_amc) |> unique()

df <- base |> filter(
  !(code_amc %in% codes_pontas_1950),
  is.finite(densidade_buffer_real_1950),
  !is.na(state_abbr)
)

cat(sprintf("Working sample N: %d AMCs\n", nrow(df)))
cat("Check distance variables:\n")
print(grep("dist_real|dist_sint|distancia", names(df), value = TRUE))
cat("Check control variables:\n")
ctrls <- c("bio_1", "bio_12", "bio_15", "dist_rio_km", "densidade_hidro_km_km2", "pct_solo_latossolos", "pct_solo_neossolos")
print(sapply(df[ctrls], function(x) sum(is.na(x))))
cat("Check outcomes:\n")
outs <- c("pib_2010", "pibag_2010", "pibi_2010", "pibse_2010", "adh_idhm_2010", "tx_urbanizacao_2022", "pop_total_2022")
print(sapply(df[outs], function(x) sum(!is.na(x) & x > 0)))
