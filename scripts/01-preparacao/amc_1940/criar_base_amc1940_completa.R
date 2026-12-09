# ==============================================================================
# PIPELINE INTEGRADO: CONSTRUÇÃO DA BASE DE DADOS AMC 1940 (MAUP ROBUSTEZ)
# Projeto: Ferrovias Nordeste - Robustez Espacial (AMC 1940-2010)
# Saída: 01-dados/processados/amc_1940/base_completa_integrada_buffer_1940.rds
# ==============================================================================

library(sf)
library(terra)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(elevatr)
library(readxl)
library(geobr)

sf_use_s2(FALSE)

dir_dados <- "01-dados/processados/amc_1940"
dir.create(dir_dados, showWarnings = FALSE, recursive = TRUE)

cat("========================================================================\n")
cat("INICIANDO CONSTRUÇÃO DA BASE COMPLETA: AMC 1940 (N = 550)\n")
cat("========================================================================\n\n")

# ==============================================================================
# ETAPA 1: GEOMETRIA E MAPEAMENTO MUNICIPAL
# ==============================================================================
cat("--- ETAPA 1: Baixando e preparando geometrias das AMCs 1940 ---\n")
amcs_all <- read_comparable_areas(start_year = 1940, end_year = 2010)
cat(sprintf("Total Brasil AMCs 1940: %d\n", nrow(amcs_all)))

has_ne_muni <- sapply(amcs_all$list_code_muni_2010, function(x) {
  codes <- trimws(unlist(strsplit(as.character(x), ",")))
  any(substr(codes, 1, 1) == "2")
})

amcs_ne <- amcs_all[has_ne_muni, ] |>
  distinct(code_amc, .keep_all = TRUE) |>
  st_make_valid()

cat(sprintf("Total Nordeste AMCs 1940: %d\n", nrow(amcs_ne)))

estado_map <- data.frame(
  codigo_estado = c(11, 12, 13, 14, 15, 16, 17, 21, 22, 23, 24, 25, 26, 27, 28, 29,
                    31, 32, 33, 35, 41, 42, 43, 50, 51, 52, 53),
  state_abbr    = c("RO", "AC", "AM", "RR", "PA", "AP", "TO", "MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA",
                    "MG", "ES", "RJ", "SP", "PR", "SC", "RS", "MS", "MT", "GO", "DF"),
  stringsAsFactors = FALSE
)

amcs_ne$codigo_estado <- as.integer(sapply(amcs_ne$list_code_muni_2010, function(x) {
  codes <- trimws(unlist(strsplit(as.character(x), ",")))
  ne_c <- codes[substr(codes, 1, 1) == "2"]
  substr(ne_c[1], 1, 2)
}))

amcs_ne <- amcs_ne |> left_join(estado_map, by = "codigo_estado")

crs_utm <- 31984
amcs_ne_utm <- st_transform(amcs_ne, crs = crs_utm)
amcs_ne$area_amc_km2 <- as.numeric(st_area(amcs_ne_utm)) / 1e6
amcs_ne_utm$area_amc_km2 <- amcs_ne$area_amc_km2

cat("Distribuição por UF em 1940:\n")
print(table(amcs_ne$state_abbr, useNA = "always"))

amc_map_1940 <- amcs_ne |>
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

cat(sprintf("✓ Mapeamento gerado: %d municípios vinculados a %d AMCs de 1940\n",
            nrow(amc_map_1940), n_distinct(amc_map_1940$code_amc)))

saveRDS(amcs_ne, file.path(dir_dados, "amcs_geometria_1940.rds"))
saveRDS(amcs_ne_utm, file.path(dir_dados, "amcs_geometria_1940_utm.rds"))
write_csv(amc_map_1940, file.path(dir_dados, "amc_map_1940.csv"))

# ==============================================================================
# ETAPA 2: DENSIDADE DE BUFFER (5KM) E DISTÂNCIAS CONTÍNUAS
# ==============================================================================
cat("\n--- ETAPA 2: Calculando Densidade de Buffer e Distâncias Contínuas ---\n")
ferrovias_reais <- st_read("05-geometrias/ferrovias_cronologicas.gpkg", quiet = TRUE)
ferrovias_sinteticas <- st_read("05-geometrias/Rotas_LCP_OD_Real.gpkg", quiet = TRUE)

ferro_reais_utm <- st_transform(ferrovias_reais, crs = crs_utm)
ferro_sinteticas_utm <- st_transform(ferrovias_sinteticas, crs = crs_utm)

amcs_base <- amcs_ne_utm |>
  st_drop_geometry() |>
  select(code_amc, state_abbr, area_amc_km2)

amcs_centroides <- st_centroid(amcs_ne_utm)

anos_disponiveis <- sort(unique(c(
  na.omit(ferro_reais_utm$ano_inaug),
  na.omit(ferro_sinteticas_utm$ano_inaug)
)))

cat(sprintf("Processando %d anos de expansão ferroviária (1858 a 2003)...\n", length(anos_disponiveis)))

calcular_densidade <- function(ferrovias_filtradas, amcs_geo, base_areas) {
  if (nrow(ferrovias_filtradas) == 0) return(rep(0, nrow(base_areas)))
  
  malha_unida <- st_union(ferrovias_filtradas)
  buffer_5km <- st_buffer(malha_unida, dist = 5000)
  intersecao <- suppressWarnings(st_intersection(amcs_geo, buffer_5km))
  if (nrow(intersecao) == 0) return(rep(0, nrow(base_areas)))
  
  intersecao$area_intersecao_km2 <- as.numeric(st_area(intersecao)) / 1e6
  intersecao_areas <- intersecao |>
    st_drop_geometry() |>
    group_by(code_amc) |>
    summarise(area_intersecao_km2 = sum(area_intersecao_km2, na.rm = TRUE), .groups = "drop")
  
  base_areas |>
    left_join(intersecao_areas, by = "code_amc") |>
    mutate(
      area_intersecao_km2 = replace_na(area_intersecao_km2, 0),
      densidade = area_intersecao_km2 / area_amc_km2
    ) |>
    pull(densidade)
}

lista_buffers <- list()
lista_distancias <- list()

for (j in seq_along(anos_disponiveis)) {
  ano <- anos_disponiveis[j]
  reais_ano <- ferro_reais_utm |> filter(ano_inaug <= ano)
  sinteticas_ano <- ferro_sinteticas_utm |> filter(ano_inaug <= ano)
  
  dens_real <- calcular_densidade(reais_ano, amcs_ne_utm, amcs_base)
  dens_sint <- calcular_densidade(sinteticas_ano, amcs_ne_utm, amcs_base)
  
  df_b <- data.frame(real = dens_real, sintetica = dens_sint)
  colnames(df_b) <- c(paste0("densidade_buffer_real_", ano), paste0("densidade_buffer_sintetica_", ano))
  lista_buffers[[as.character(ano)]] <- df_b
  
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
  df_d <- data.frame(dist_real = dist_r, dist_sintetica = dist_s)
  colnames(df_d) <- c(paste0("distancia_ferrovia_real_", ano), paste0("distancia_ferrovia_sintetica_", ano))
  lista_distancias[[as.character(ano)]] <- df_d
  
  if (j %% 15 == 0 || j == length(anos_disponiveis)) {
    cat(sprintf("  ✓ Ano %d processado (%d/%d)\n", ano, j, length(anos_disponiveis)))
  }
}

base_buffer_final <- bind_cols(amcs_base, bind_cols(lista_buffers))
base_dist_final   <- bind_cols(amcs_base, bind_cols(lista_distancias))

saveRDS(base_buffer_final, file.path(dir_dados, "base_densidade_buffer_1940.rds"))
saveRDS(base_dist_final, file.path(dir_dados, "base_distancia_continua_1940.rds"))
cat("✓ Buffers e distâncias concluídos!\n")

# ==============================================================================
# ETAPA 3: IDENTIFICAÇÃO DE PONTAS
# ==============================================================================
cat("\n--- ETAPA 3: Identificando Terminais/Pontas das Ferrovias ---\n")
snap_tol <- 50
anos_expansao <- sort(unique(na.omit(ferro_reais_utm$ano_inaug)))
lista_pontas_ano <- list()

for (ano_atual in anos_expansao) {
  rede_ano <- ferro_reais_utm |> filter(ano_inaug <= ano_atual)
  if (nrow(rede_ano) == 0) next
  
  terminais_df <- rede_ano |>
    arrange(id, cod_part) |>
    group_by(id, Nome) |>
    group_modify(~ {
      pts_list <- lapply(seq_len(nrow(.x)), function(i) {
        coords <- st_coordinates(st_geometry(.x[i, ]))[, 1:2]
        rbind(coords[1, ], coords[nrow(coords), ])
      })
      todos <- as.data.frame(do.call(rbind, pts_list))
      names(todos) <- c("X", "Y")
      todos$Xr <- round(todos$X / snap_tol) * snap_tol
      todos$Yr <- round(todos$Y / snap_tol) * snap_tol
      
      todos |>
        dplyr::count(Xr, Yr) |>
        dplyr::filter(n == 1) |>
        dplyr::left_join(
          todos |> dplyr::distinct(Xr, Yr, .keep_all = TRUE) |> dplyr::select(Xr, Yr, X, Y),
          by = c("Xr", "Yr")
        )
    }) |>
    ungroup()
  
  if (nrow(terminais_df) == 0) next
  terminais_sf <- st_as_sf(terminais_df, coords = c("X", "Y"), crs = crs_utm)
  pontas_amc <- suppressWarnings(st_join(terminais_sf, amcs_ne_utm, join = st_intersects)) |>
    filter(!is.na(code_amc))
  
  if (nrow(pontas_amc) > 0) {
    res_ano <- pontas_amc |>
      st_drop_geometry() |>
      select(id_ferrovia = id, nome_ferrovia = Nome, code_amc, state_abbr) |>
      mutate(ano_corte = ano_atual) |>
      distinct()
    lista_pontas_ano[[as.character(ano_atual)]] <- res_ano
  }
}

painel_pontas_1940 <- bind_rows(lista_pontas_ano) |> arrange(code_amc, ano_corte)
write_csv(painel_pontas_1940, file.path(dir_dados, "painel_amcs_pontas_ano_a_ano_1940.csv"))
cat(sprintf("✓ Pontas identificadas: %d registros de nós terminais\n", nrow(painel_pontas_1940)))

# ==============================================================================
# ETAPA 4: CONTROLES AMBIENTAIS E GEOGRÁFICOS
# ==============================================================================
cat("\n--- ETAPA 4: Extraindo Controles Ambientais e Geográficos ---\n")

# 1. Clima
cat("  • Clima (WorldClim BIO 1-19)...\n")
dir_bio <- "02_dados_espaciais/raster_clima/bio_10m_esri/bio"
bio_paths <- file.path(dir_bio, paste0("bio_", 1:19))
bio_stack <- rast(bio_paths)
names(bio_stack) <- paste0("bio_", 1:19)

bio_ext <- terra::extract(bio_stack, vect(amcs_ne), fun = mean, na.rm = TRUE)
bio_ext <- bio_ext |> mutate(across(paste0("bio_", 1:11), ~ . / 10))
bio_ext$code_amc <- amcs_ne$code_amc
controles_clima <- bio_ext |> select(code_amc, starts_with("bio_"))

# 2. Solos
cat("  • Solos (IBGE/EMBRAPA)...\n")
solos_shp <- "02_dados_espaciais/VETORES_AMBIENTAIS/brasil_solos_5m_20201104/brasil_solos_5m_20201104.shp"
solos <- st_read(solos_shp, quiet = TRUE) |>
  select(ordem1, geometry) |>
  st_transform(st_crs(amcs_ne)) |>
  st_make_valid() |>
  mutate(ordem1 = if_else(is.na(ordem1), "AGUA_DUNAS", ordem1))

solos_amcs <- suppressWarnings(st_intersection(solos, amcs_ne |> select(code_amc)))
solos_amcs <- solos_amcs |> mutate(area_frag_km2 = as.numeric(st_area(geometry)) / 1e6)
solos_tbl <- st_drop_geometry(solos_amcs)

area_total_amc <- solos_tbl |>
  group_by(code_amc) |>
  summarise(area_mapeada_km2 = sum(area_frag_km2, na.rm = TRUE), .groups = "drop")

pct_ordens <- solos_tbl |>
  group_by(code_amc, ordem1) |>
  summarise(area_ordem_km2 = sum(area_frag_km2, na.rm = TRUE), .groups = "drop") |>
  left_join(area_total_amc, by = "code_amc") |>
  mutate(pct = 100 * area_ordem_km2 / area_mapeada_km2) |>
  select(code_amc, ordem1, pct)

pct_wide <- pct_ordens |>
  pivot_wider(names_from = ordem1, values_from = pct, values_fill = 0, names_prefix = "pct_solo_") |>
  rename_with(~ str_to_lower(.) |> str_replace_all(" ", "_") |> str_replace_all("[^a-z0-9_]", ""), starts_with("pct_solo_"))

classe_dom <- pct_ordens |>
  group_by(code_amc) |>
  slice_max(pct, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(code_amc, solo_dominante = ordem1, pct_dominante = pct)

controles_solo <- tibble(code_amc = amcs_ne$code_amc) |>
  left_join(pct_wide, by = "code_amc") |>
  left_join(classe_dom, by = "code_amc") |>
  left_join(area_total_amc, by = "code_amc") |>
  mutate(across(starts_with("pct_solo_"), ~ replace_na(., 0)))

# 3. Hidrografia
cat("  • Hidrografia (ANA BHO)...\n")
rios_shp <- "02_dados_espaciais/VETORES_AMBIENTAIS/GEOFT_BHO_REF_RIO/GEOFT_BHO_REF_RIO.shp"
rios_raw <- st_read(rios_shp, quiet = TRUE)
rios <- rios_raw |>
  mutate(
    otto_digits = nchar(gsub("_.*", "", CORIO)),
    nivel_rio   = case_when(otto_digits <= 7 ~ "principal", otto_digits <= 9 ~ "medio", TRUE ~ "tributario")
  )
bbox_ne <- st_bbox(amcs_ne_utm)
rios_utm <- rios |> st_transform(crs_utm) |> suppressWarnings(st_crop(bbox_ne))
centroides <- st_centroid(amcs_ne_utm)

dist_qualquer <- st_distance(centroides, rios_utm)
dist_rio_km   <- as.numeric(apply(dist_qualquer, 1, min)) / 1000

rios_principais <- filter(rios_utm, nivel_rio == "principal")
dist_principal  <- st_distance(centroides, rios_principais)
dist_principal_km <- as.numeric(apply(dist_principal, 1, min)) / 1000

rios_in_amcs <- suppressWarnings(st_intersection(rios_utm |> select(NORIOCOMP, nivel_rio, otto_digits), amcs_ne_utm |> select(code_amc))) |>
  mutate(comp_segmento_km = as.numeric(st_length(geometry)) / 1000)

stats_rios <- st_drop_geometry(rios_in_amcs) |>
  group_by(code_amc) |>
  summarise(
    comp_total_rios_km      = sum(comp_segmento_km, na.rm = TRUE),
    comp_rios_principais_km = sum(comp_segmento_km[nivel_rio == "principal"], na.rm = TRUE),
    comp_maior_rio_km       = max(comp_segmento_km, na.rm = TRUE),
    n_segmentos_rios        = n(),
    n_rios_distintos        = n_distinct(NORIOCOMP[!is.na(NORIOCOMP)]),
    otto_min                = min(otto_digits, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(otto_min = if_else(is.infinite(otto_min), NA_real_, as.numeric(otto_min)))

controles_rios <- tibble(code_amc = amcs_ne_utm$code_amc, dist_rio_km = dist_rio_km, dist_rio_principal_km = dist_principal_km) |>
  left_join(stats_rios, by = "code_amc") |>
  left_join(amcs_ne_utm |> st_drop_geometry() |> select(code_amc, area_amc_km2), by = "code_amc") |>
  mutate(
    comp_total_rios_km      = replace_na(comp_total_rios_km, 0),
    comp_rios_principais_km = replace_na(comp_rios_principais_km, 0),
    comp_maior_rio_km       = replace_na(comp_maior_rio_km, 0),
    n_segmentos_rios        = replace_na(n_segmentos_rios, 0),
    n_rios_distintos        = replace_na(n_rios_distintos, 0),
    densidade_hidro_km_km2  = comp_total_rios_km / area_amc_km2
  ) |>
  select(-area_amc_km2)

# 4. Relevo
cat("  • Relevo (SRTM)...\n")
bbox_poly <- st_sf(id = 1, geometry = st_as_sfc(st_bbox(amcs_ne)))
elev_ras <- get_elev_raster(locations = bbox_poly, z = 5, clip = "bbox")
dem <- rast(elev_ras)
names(dem) <- "altitude_m"
slope <- terrain(dem, v = "slope", unit = "degrees")
names(slope) <- "declividade_graus"
tri <- terrain(dem, v = "TRI")
names(tri) <- "rugosidade_tri"

extraidos_topo <- terra::extract(c(dem, slope, tri), vect(amcs_ne), fun = mean, na.rm = TRUE)
controles_relevo <- tibble(
  code_amc          = amcs_ne$code_amc,
  altitude_media_m  = extraidos_topo$altitude_m,
  declividade_media = extraidos_topo$declividade_graus,
  rugosidade_media  = extraidos_topo$rugosidade_tri
) |>
  mutate(across(c(altitude_media_m, declividade_media, rugosidade_media), ~ ifelse(is.na(.), mean(., na.rm = TRUE), .)))

# 5. Semiárido
cat("  • Semiárido...\n")
p_semiarido <- "01-dados/brutos/lista_municipios_Semiarido_2022.xlsx"
df_semi <- read_excel(p_semiarido)
codigos_semiarido <- as.character(df_semi$CD_MUN)

amcs_semiarido <- amc_map_1940 |>
  group_by(code_amc) |>
  summarise(semiarido = as.integer(any(as.character(code_muni) %in% codigos_semiarido)), .groups = "drop")

controles_unificados <- amcs_ne_utm |>
  st_drop_geometry() |>
  select(code_amc, state_abbr, area_amc_km2) |>
  left_join(controles_clima, by = "code_amc") |>
  left_join(controles_solo, by = "code_amc") |>
  left_join(controles_rios, by = "code_amc") |>
  left_join(controles_relevo, by = "code_amc") |>
  left_join(amcs_semiarido, by = "code_amc")

saveRDS(controles_unificados, file.path(dir_dados, "controles_ambientais_unificados_1940.rds"))
cat("✓ Controles ambientais concluídos!\n")

# ==============================================================================
# ETAPA 5: AGREGAÇÃO DE OUTCOMES MUNICIPAIS
# ==============================================================================
cat("\n--- ETAPA 5: Agregando Outcomes Municipais para AMC 1940 ---\n")
ne_amcs <- sort(unique(amc_map_1940$code_amc))

# População
raw_pop <- read_csv("01-dados/brutos/outcomes/populacao_municipal_ne.csv", show_col_types = FALSE)
pop_amc <- raw_pop |>
  inner_join(amc_map_1940, by = "code_muni") |>
  group_by(code_amc, ano, serie) |>
  summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = serie, values_from = value) |>
  mutate(pop_total = coalesce(POPUR, 0) + coalesce(POPRU, 0))

anos_pop <- c(1940, 1950, 1960, 1970, 1980, 1991, 1996, 2000, 2010, 2022)
pop_wide <- pop_amc |>
  filter(ano %in% anos_pop) |>
  select(code_amc, ano, pop_total, POPUR, POPRU) |>
  rename(pop_urbana = POPUR, pop_rural = POPRU) |>
  pivot_wider(names_from = ano, values_from = c(pop_total, pop_urbana, pop_rural), names_glue = "{.value}_{ano}")

# PIB
raw_pib <- read_csv("01-dados/brutos/outcomes/pib_vab_municipal_ne.csv", show_col_types = FALSE)
anos_pib <- c(1920, 1939, 1949, 1959, 1970, 1975, 1980, 1985, 1996, 1999, 2000, 2003, 2010, 2021)

pib_total_amc <- raw_pib |>
  filter(serie == "PIB", ano %in% anos_pib) |>
  inner_join(amc_map_1940, by = "code_muni") |>
  group_by(code_amc, ano) |>
  summarise(pib = sum(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = ano, values_from = pib, names_prefix = "pib_")

# Censo 1920
df_1920_raw <- read_csv("01-dados/dados_1920_final_completo.csv", show_col_types = FALSE) |>
  rename(sabem_7a14 = `sabem(7a14)`, nsabem_7a14 = `nsabem(7a14)`, sabem_15a = `sabem(15a)`, nsabem_15a = `nsabem(15a)`)

censo_1920_amc <- df_1920_raw |>
  inner_join(amc_map_1940, by = "code_muni") |>
  group_by(code_amc) |>
  summarise(
    sabem_7a14 = sum(sabem_7a14, na.rm = TRUE),
    nsabem_7a14 = sum(nsabem_7a14, na.rm = TRUE),
    sabem_15a = sum(sabem_15a, na.rm = TRUE),
    nsabem_15a = sum(nsabem_15a, na.rm = TRUE),
    numeroestabelecimento = sum(numeroestabelecimento, na.rm = TRUE),
    commaquinas = sum(commaquinas, na.rm = TRUE),
    cominstruagra = sum(cominstruagra, na.rm = TRUE),
    fabeofi = sum(fabeofi, na.rm = TRUE),
    casaneg = sum(casaneg, na.rm = TRUE),
    popu_1920 = sum(popu, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    pop_total_censo_1920 = sabem_15a + nsabem_15a,
    taxa_alfab_15a_1920  = ifelse(pop_total_censo_1920 > 0, 100 * sabem_15a / pop_total_censo_1920, NA_real_),
    prop_estab_maquinas_1920 = ifelse(numeroestabelecimento > 0, 100 * commaquinas / numeroestabelecimento, NA_real_)
  )

outcomes_amc_wide <- tibble(code_amc = ne_amcs) |>
  left_join(pib_total_amc, by = "code_amc") |>
  left_join(pop_wide, by = "code_amc") |>
  left_join(censo_1920_amc, by = "code_amc") |>
  mutate(
    pib_per_capita_2010 = ifelse(!is.na(pib_2010) & pop_total_2010 > 0, 1000 * pib_2010 / pop_total_2010, NA_real_),
    pib_per_capita_1950 = ifelse(!is.na(pib_1949) & pop_total_1950 > 0, 1000 * pib_1949 / pop_total_1950, NA_real_)
  )

saveRDS(outcomes_amc_wide, file.path(dir_dados, "outcomes_amc_1940_wide.rds"))
cat("✓ Outcomes consolidados!\n")

# ==============================================================================
# ETAPA 6: UNIFICAÇÃO DA BASE FINAL
# ==============================================================================
cat("\n--- ETAPA 6: Unificação Final da Base Integrada ---\n")
base_unificada <- base_buffer_final |>
  left_join(base_dist_final |> select(-any_of(c("state_abbr", "area_amc_km2"))), by = "code_amc") |>
  left_join(controles_unificados |> select(-any_of(c("state_abbr", "area_amc_km2"))), by = "code_amc") |>
  left_join(outcomes_amc_wide, by = "code_amc")

if (any(duplicated(colnames(base_unificada)))) {
  base_unificada <- base_unificada[, !duplicated(colnames(base_unificada))]
}

base_unificada <- base_unificada |>
  mutate(
    ln_pib_2010       = log(pib_2010),
    ln_pib_2003       = log(pib_2003),
    ln_pib_2000       = log(pib_2000),
    ln_pib_1996       = log(pib_1996),
    ln_pib_1985       = log(pib_1985),
    ln_pib_1970       = log(pib_1970),
    ln_pib_1950       = log(pib_1949),
    ln_pib_1920       = log(pib_1920),
    
    ln_pop_total_2022 = log(pop_total_2022),
    ln_pop_total_2010 = log(pop_total_2010),
    ln_pop_total_2000 = log(pop_total_2000),
    ln_pop_total_1970 = log(pop_total_1970),
    ln_pop_total_1950 = log(pop_total_1950),
    ln_pop_total_1940 = log(pop_total_1940),
    
    ln_commaquinas_1920 = log(commaquinas + 1),
    ln_fabeofi_1920     = log(fabeofi + 1)
  )

arq_rds <- file.path(dir_dados, "base_completa_integrada_buffer_1940.rds")
arq_csv <- file.path(dir_dados, "base_completa_integrada_buffer_1940.csv")

saveRDS(base_unificada, arq_rds)
write_csv(base_unificada, arq_csv)

cat(sprintf("\n✅ SUCESSO TOTAL: Base AMC 1940 construída com %d linhas × %d colunas!\n",
            nrow(base_unificada), ncol(base_unificada)))
