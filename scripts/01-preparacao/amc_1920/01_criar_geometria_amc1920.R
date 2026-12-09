# ==============================================================================
# ETAPA 01 - AMC 1920: GEOMETRIA E MAPEAMENTO MUNICIPAL
# Projeto: Ferrovias Nordeste - Robustez MAUP (AMC 1920-2010)
# Saída: amcs_geometria_1920.rds, amcs_geometria_1920_utm.rds, amc_map_1920.csv
# ==============================================================================

library(sf)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(geobr)

cat("=== ETAPA 1: Baixando e preparando geometrias das AMCs 1920 ===\n")

# 1. Download das AMCs 1920-2010
amcs_all <- read_comparable_areas(start_year = 1920, end_year = 2010)
cat(sprintf("Total Brasil AMCs 1920: %d\n", nrow(amcs_all)))

# 2. Filtrar Nordeste (estados 21 a 29)
has_ne_muni <- sapply(amcs_all$list_code_muni_2010, function(x) {
  codes <- trimws(unlist(strsplit(as.character(x), ",")))
  any(substr(codes, 1, 1) == "2")
})

amcs_ne <- amcs_all[has_ne_muni, ] |>
  distinct(code_amc, .keep_all = TRUE) |>
  st_make_valid()

cat(sprintf("Total Nordeste AMCs 1920: %d\n", nrow(amcs_ne)))

# 3. Mapeamento de Estados
estado_map <- data.frame(
  codigo_estado = c(11, 12, 13, 14, 15, 16, 17, 21, 22, 23, 24, 25, 26, 27, 28, 29,
                    31, 32, 33, 35, 41, 42, 43, 50, 51, 52, 53),
  state_abbr    = c("RO", "AC", "AM", "RR", "PA", "AP", "TO", "MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA",
                    "MG", "ES", "RJ", "SP", "PR", "SC", "RS", "MS", "MT", "GO", "DF"),
  stringsAsFactors = FALSE
)

# Extrair UF a partir do primeiro município do NE presente na lista
amcs_ne$codigo_estado <- as.integer(sapply(amcs_ne$list_code_muni_2010, function(x) {
  codes <- trimws(unlist(strsplit(as.character(x), ",")))
  ne_c <- codes[substr(codes, 1, 1) == "2"]
  substr(ne_c[1], 1, 2)
}))

amcs_ne <- amcs_ne |>
  left_join(estado_map, by = "codigo_estado")

# 4. Projeção UTM e Cálculo de Área
crs_utm <- 31984 # SIRGAS 2000 / UTM Zone 24S
amcs_ne_utm <- st_transform(amcs_ne, crs = crs_utm)
amcs_ne$area_amc_km2 <- as.numeric(st_area(amcs_ne_utm)) / 1e6
amcs_ne_utm$area_amc_km2 <- amcs_ne$area_amc_km2

cat("Distribuição por UF:\n")
print(table(amcs_ne$state_abbr, useNA = "always"))

# 5. Mapeamento Município 2010 -> AMC 1920
amc_map_1920 <- amcs_ne |>
  st_drop_geometry() |>
  select(code_amc, state_abbr, list_code_muni_2010) |>
  separate_longer_delim(list_code_muni_2010, delim = ",") |>
  mutate(
    code_muni = as.integer(trimws(list_code_muni_2010)),
    code_amc  = as.integer(code_amc)
  ) |>
  filter(!is.na(code_muni)) |>
  select(code_muni, code_amc, state_abbr) |>
  distinct()

cat(sprintf("Mapeamento gerado: %d municípios vinculados a %d AMCs de 1920\n",
            nrow(amc_map_1920), n_distinct(amc_map_1920$code_amc)))

# 6. Salvar Arquivos
dir_out <- "01-dados/processados/amc_1920"
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

saveRDS(amcs_ne, file.path(dir_out, "amcs_geometria_1920.rds"))
saveRDS(amcs_ne_utm, file.path(dir_out, "amcs_geometria_1920_utm.rds"))
write_csv(amc_map_1920, file.path(dir_out, "amc_map_1920.csv"))

cat("✓ Etapa 1 concluída com sucesso!\n")
