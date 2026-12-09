# ==============================================================================
# Etapa 38
# CRIAR BASE DE DENSIDADE DE BUFFER USANDO REDE LCP ALEATÓRIA
# Placebo: rotas geradas por Least Cost Path entre cidades aleatórias.
# ==============================================================================

library(sf)
library(tidyverse)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

sf_use_s2(FALSE)

# -------------------- PARÂMETROS E PARALELIZAÇÃO --------------------
raios_m <- c(5000, 10000, 20000, 50000)   # 5, 10, 20, 50 km
raios_km <- raios_m / 1000



# -------------------- CARREGAMENTO DE DADOS --------------------
crs_projeto <- 31984

amcs_ne_utm <- readRDS("01-dados/processados/amcs_geometria.rds") %>% 
  st_transform(crs = crs_projeto)

amcs_base <- amcs_ne_utm %>%
  mutate(area_amc_km2 = as.numeric(st_area(.)) / 1e6) %>%
  st_drop_geometry() %>%
  select(code_amc, area_amc_km2)

# --- REDE REAL (Para extrair a distribuição de anos) ---
real_utm <- st_read("05-geometrias/Rotas_LCP_OD_Real.gpkg", quiet = TRUE)
anos_reais <- real_utm$ano_inaug[!is.na(real_utm$ano_inaug)]

# --- REDE PLACEBO (LCP Falso) ---
ferro_placebo_utm <- st_read("05-geometrias/Rotas_Aleatorias_LCP_Sinteticas.gpkg", quiet = TRUE) %>% 
  st_transform(crs = crs_projeto)

# SORTEIO CRONOLÓGICO: Atribuindo anos históricos às rotas aleatórias
set.seed(42) # para reprodutibilidade
ferro_placebo_utm <- ferro_placebo_utm %>%
  mutate(ano_inaug = sample(anos_reais, size = n(), replace = TRUE))

cat(sprintf("Sorteados anos de inauguração para %d rotas fake LCP.\n", nrow(ferro_placebo_utm)))

# -------------------- PRÉ-CÁLCULO DE BUFFERS --------------------
buffers_precalc_placebo <- list()

for (r in raios_m) {
  nome_raio <- as.character(r)
  cat(sprintf("Pré-calculando buffers LCP Falso de %d metros...\n", r))
  buffers_precalc_placebo[[nome_raio]] <- ferro_placebo_utm %>%
    st_buffer(dist = r) %>%
    select(ano_inaug)
}

# -------------------- FUNÇÃO AUXILIAR --------------------
calcular_densidade_rapida <- function(linhas_buffer, amcs_geo, amcs_areas) {
  if (nrow(linhas_buffer) == 0) return(rep(0, nrow(amcs_areas)))
  
  buffer_unido <- st_union(linhas_buffer)
  
  amcs_intersecao_idx <- st_intersects(amcs_geo, buffer_unido, sparse = FALSE)[, 1]
  amcs_alvo <- amcs_geo[amcs_intersecao_idx, ]
  
  if (nrow(amcs_alvo) == 0) return(rep(0, nrow(amcs_areas)))
  
  intersecao <- st_intersection(amcs_alvo, buffer_unido)
  intersecao$area_intersecao_km2 <- as.numeric(st_area(intersecao)) / 1e6
  
  intersecao_areas <- intersecao %>%
    st_drop_geometry() %>%
    group_by(code_amc) %>%
    summarise(area_intersecao_km2 = sum(area_intersecao_km2, na.rm = TRUE))
  
  vetor_densidade <- amcs_areas %>%
    left_join(intersecao_areas, by = "code_amc") %>%
    mutate(
      area_intersecao_km2 = replace_na(area_intersecao_km2, 0),
      densidade = area_intersecao_km2 / area_amc_km2
    ) %>%
    pull(densidade)
  
  return(vetor_densidade)
}

# -------------------- ANOS DISPONÍVEIS --------------------
anos_disponiveis <- sort(unique(anos_reais)) # Usamos todo o range real para ter o mesmo painel temporal

cat(sprintf("  Encontrados %d anos únicos (%d a %d)\n\n",
            length(anos_disponiveis), min(anos_disponiveis), max(anos_disponiveis)))

# -------------------- PROCESSAMENTO PARALELO (LONG FORMAT) --------------------
processar_ano <- function(ano) {
  df_res_ano <- amcs_base %>%
    select(code_amc) %>%
    mutate(ano = ano)
  
  for (k in seq_along(raios_m)) {
    r_m <- raios_m[k]
    r_nome <- as.character(r_m)
    r_km <- raios_km[k]
    
    placebo_ano <- buffers_precalc_placebo[[r_nome]] %>% filter(ano_inaug <= ano)
    dens_placebo <- calcular_densidade_rapida(placebo_ano, amcs_ne_utm, amcs_base)
    
    df_res_ano[[paste0("dens_placebo_", r_km, "km")]] <- dens_placebo
  }
  return(df_res_ano)
}

cat("Iniciando cruzamento espacial no tempo... (isso pode levar uns minutos)\n")
lista_res <- lapply(anos_disponiveis, function(ano) {
  cat("  -> Processando ano", ano, "...\n")
  processar_ano(ano)
})
painel_densidade_placebo <- bind_rows(lista_res)

# -------------------- EXPORTAÇÃO FINAL --------------------
output_dir <- "01-dados/processados"
arquivo_csv <- paste0(output_dir, "/painel_densidade_placebo_lcp_long.csv")
write_csv(painel_densidade_placebo, arquivo_csv)

cat("✅ Concluído! Base longa do placebo LCP salva.\n")
