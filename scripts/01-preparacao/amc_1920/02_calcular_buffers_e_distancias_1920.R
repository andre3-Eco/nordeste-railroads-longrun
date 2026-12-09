# ==============================================================================
# ETAPA 02 - AMC 1920: DENSIDADE DE BUFFER E DISTÂNCIA CONTÍNUA
# Projeto: Ferrovias Nordeste - Robustez MAUP (AMC 1920-2010)
# Saídas: base_densidade_buffer_1920.rds/.csv, base_distancia_continua_1920.rds/.csv
# ==============================================================================

library(sf)
library(dplyr)
library(tidyr)
library(readr)

sf_use_s2(FALSE)

cat("=== ETAPA 2: Calculando Densidade de Buffer (5km) e Distâncias Contínuas ===\n")

dir_dados <- "01-dados/processados/amc_1920"

# 1. Carregar Geometrias
amcs_ne_utm <- readRDS(file.path(dir_dados, "amcs_geometria_1920_utm.rds"))
ferrovias_reais <- st_read("05-geometrias/ferrovias_cronologicas.gpkg", quiet = TRUE)
ferrovias_sinteticas <- st_read("05-geometrias/Rotas_LCP_OD_Real.gpkg", quiet = TRUE)

crs_utm <- 31984
ferro_reais_utm <- st_transform(ferrovias_reais, crs = crs_utm)
ferro_sinteticas_utm <- st_transform(ferrovias_sinteticas, crs = crs_utm)

# Base de áreas
amcs_base <- amcs_ne_utm |>
  st_drop_geometry() |>
  select(code_amc, state_abbr, area_amc_km2)

# Centroides para distância contínua
amcs_centroides <- st_centroid(amcs_ne_utm)

# 2. Identificar Anos Disponíveis
anos_disponiveis <- sort(unique(c(
  na.omit(ferro_reais_utm$ano_inaug),
  na.omit(ferro_sinteticas_utm$ano_inaug)
)))

cat(sprintf("Processando %d anos de expansão ferroviária (%d a %d)...\n",
            length(anos_disponiveis), min(anos_disponiveis), max(anos_disponiveis)))

# 3. Função de cálculo de densidade de buffer
calcular_densidade <- function(ferrovias_filtradas, amcs_geo, base_areas) {
  if (nrow(ferrovias_filtradas) == 0) {
    return(rep(0, nrow(base_areas)))
  }
  
  malha_unida <- st_union(ferrovias_filtradas)
  buffer_5km <- st_buffer(malha_unida, dist = 5000)
  intersecao <- suppressWarnings(st_intersection(amcs_geo, buffer_5km))
  
  if (nrow(intersecao) == 0) {
    return(rep(0, nrow(base_areas)))
  }
  
  intersecao$area_intersecao_km2 <- as.numeric(st_area(intersecao)) / 1e6
  
  intersecao_areas <- intersecao |>
    st_drop_geometry() |>
    group_by(code_amc) |>
    summarise(area_intersecao_km2 = sum(area_intersecao_km2, na.rm = TRUE), .groups = "drop")
  
  vetor_densidade <- base_areas |>
    left_join(intersecao_areas, by = "code_amc") |>
    mutate(
      area_intersecao_km2 = replace_na(area_intersecao_km2, 0),
      densidade = area_intersecao_km2 / area_amc_km2
    ) |>
    pull(densidade)
  
  return(vetor_densidade)
}

# 4. Loop por Ano
lista_buffers <- list()
lista_distancias <- list()

for (j in seq_along(anos_disponiveis)) {
  ano <- anos_disponiveis[j]
  
  reais_ano <- ferro_reais_utm |> filter(ano_inaug <= ano)
  sinteticas_ano <- ferro_sinteticas_utm |> filter(ano_inaug <= ano)
  
  # A. Densidade de Buffer
  dens_real <- calcular_densidade(reais_ano, amcs_ne_utm, amcs_base)
  dens_sint <- calcular_densidade(sinteticas_ano, amcs_ne_utm, amcs_base)
  
  df_buffer_ano <- data.frame(
    real = dens_real,
    sintetica = dens_sint
  )
  colnames(df_buffer_ano) <- c(
    paste0("densidade_buffer_real_", ano),
    paste0("densidade_buffer_sintetica_", ano)
  )
  lista_buffers[[as.character(ano)]] <- df_buffer_ano
  
  # B. Distância Contínua (km do centroide à linha mais próxima)
  if (nrow(reais_ano) > 0) {
    dist_r <- as.numeric(st_distance(amcs_centroides, st_union(reais_ano))) / 1000
  } else {
    dist_r <- rep(NA_real_, nrow(amcs_centroides))
  }
  
  if (nrow(sinteticas_ano) > 0) {
    dist_s <- as.numeric(st_distance(amcs_centroides, st_union(sinteticas_ano))) / 1000
  } else {
    dist_s <- rep(NA_real_, nrow(amcs_centroides))
  }
  
  df_dist_ano <- data.frame(
    dist_real = dist_r,
    dist_sintetica = dist_s
  )
  colnames(df_dist_ano) <- c(
    paste0("distancia_ferrovia_real_", ano),
    paste0("distancia_ferrovia_sintetica_", ano)
  )
  lista_distancias[[as.character(ano)]] <- df_dist_ano
  
  if (j %% 15 == 0 || j == length(anos_disponiveis)) {
    cat(sprintf("  ✓ Ano %d concluído (%d/%d)\n", ano, j, length(anos_disponiveis)))
  }
}

# 5. Consolidar e Salvar
base_buffer_final <- bind_cols(amcs_base, bind_cols(lista_buffers))
base_dist_final   <- bind_cols(amcs_base, bind_cols(lista_distancias))

saveRDS(base_buffer_final, file.path(dir_dados, "base_densidade_buffer_1920.rds"))
write_csv(base_buffer_final, file.path(dir_dados, "base_densidade_buffer_1920.csv"))

saveRDS(base_dist_final, file.path(dir_dados, "base_distancia_continua_1920.rds"))
write_csv(base_dist_final, file.path(dir_dados, "base_distancia_continua_1920.csv"))

cat("✓ Etapa 2 concluída: buffers e distâncias gerados para 394 AMCs!\n")
