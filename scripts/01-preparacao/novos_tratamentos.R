# ==============================================================================
# NOVOS TRATAMENTOS: Testes de Robustez (Alternativas de Cálculo)
# 1. Distância Contínua Euclidiana: Centroide da AMC à Ferrovia mais próxima
# ==============================================================================

library(sf)
library(tidyverse)

if (!exists("data.wd")) data.wd <- getwd()
setwd(data.wd)
sf_use_s2(FALSE)

# 1. CARREGAR DADOS GEOESPACIAIS
amcs_nordeste <- readRDS("01-dados/processados/amcs_geometria.rds")
ferrovias_reais <- st_read("05-geometrias/ferrovias_cronologicas.gpkg", quiet = TRUE)
ferrovias_sinteticas <- st_read("05-geometrias/Rotas_LCP_OD_Real.gpkg", quiet = TRUE)

crs_projeto <- 31984

amcs_ne_utm <- st_transform(amcs_nordeste, crs = crs_projeto)
ferro_reais_utm <- st_transform(ferrovias_reais, crs = crs_projeto)
ferro_sinteticas_utm <- st_transform(ferrovias_sinteticas, crs = crs_projeto)

amcs_centroides <- st_centroid(amcs_ne_utm)

anos_disponiveis <- sort(unique(c(
  na.omit(ferro_reais_utm$ano_inaug), 
  na.omit(ferro_sinteticas_utm$ano_inaug)
)))

base_final <- amcs_ne_utm |> st_drop_geometry() |> select(code_amc)

lista_resultados <- list()

for (ano in anos_disponiveis) {
  
  reais_ano <- ferro_reais_utm |> filter(ano_inaug <= ano)
  sinteticas_ano <- ferro_sinteticas_utm |> filter(ano_inaug <= ano)
  
  if (nrow(reais_ano) > 0) {
    dist_real <- st_distance(amcs_centroides, st_union(reais_ano))
    dist_real_km <- as.numeric(dist_real) / 1000
  } else {
    dist_real_km <- rep(NA, nrow(amcs_centroides))
  }
  
  if (nrow(sinteticas_ano) > 0) {
    dist_sint <- st_distance(amcs_centroides, st_union(sinteticas_ano))
    dist_sint_km <- as.numeric(dist_sint) / 1000
  } else {
    dist_sint_km <- rep(NA, nrow(amcs_centroides))
  }
  
  df_ano <- data.frame(real = dist_real_km, sintetica = dist_sint_km)
  colnames(df_ano) <- c(paste0("distancia_ferrovia_real_", ano), 
                        paste0("distancia_ferrovia_sintetica_", ano))
  
  lista_resultados[[as.character(ano)]] <- df_ano
}

resultados_combinados <- bind_cols(lista_resultados)
base_final <- base_final |> bind_cols(resultados_combinados)

# Exportar
output_dir <- paste0(data.wd, "/01-dados/processados")
if(!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

write_csv(base_final, paste0(output_dir, "/base_distancia_continua.csv"))
saveRDS(base_final, paste0(output_dir, "/base_distancia_continua.rds"))

cat("Distâncias contínuas calculadas e salvas com sucesso.\n")
