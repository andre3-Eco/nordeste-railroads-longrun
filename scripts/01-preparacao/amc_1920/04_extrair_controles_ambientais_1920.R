# ==============================================================================
# ETAPA 04 - AMC 1920: EXTRAÇÃO DE CONTROLES AMBIENTAIS E GEOGRÁFICOS
# Projeto: Ferrovias Nordeste - Robustez MAUP (AMC 1920-2010)
# Saídas: controles_clima_1920.rds, controles_solo_1920.rds,
#         controles_rios_1920.rds, controles_relevo_1920.rds,
#         controles_ambientais_unificados_1920.rds/.csv
# ==============================================================================

library(sf)
library(terra)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(elevatr)
library(readxl)

sf_use_s2(FALSE)

cat("=== ETAPA 4: Extraindo Controles Ambientais e Geográficos para AMC 1920 ===\n")

dir_dados <- "01-dados/processados/amc_1920"

# Carregar geometrias
amcs_wgs84 <- readRDS(file.path(dir_dados, "amcs_geometria_1920.rds"))
amcs_utm   <- readRDS(file.path(dir_dados, "amcs_geometria_1920_utm.rds"))

crs_utm <- 31984

# ==============================================================================
# 1. CONTROLES CLIMÁTICOS (WorldClim - 10 arcmin)
# ==============================================================================
cat("\n--- 1. Clima (WorldClim BIO 1-19) ---\n")
dir_bio <- "02_dados_espaciais/raster_clima/bio_10m_esri/bio"
bio_paths <- file.path(dir_bio, paste0("bio_", 1:19))
bio_stack <- rast(bio_paths)
names(bio_stack) <- paste0("bio_", 1:19)

bio_ext <- terra::extract(bio_stack, vect(amcs_wgs84), fun = mean, na.rm = TRUE)
bio_ext <- bio_ext |>
  mutate(across(paste0("bio_", 1:11), ~ . / 10)) # °C / 10 para BIO1-BIO11
bio_ext$code_amc <- amcs_wgs84$code_amc
controles_clima <- bio_ext |>
  select(code_amc, starts_with("bio_"))

saveRDS(controles_clima, file.path(dir_dados, "controles_clima_1920.rds"))
cat(sprintf("✓ Clima extraído: %d AMCs × %d variáveis\n", nrow(controles_clima), ncol(controles_clima) - 1))

# ==============================================================================
# 2. CONTROLES PEDOLÓGICOS (Solos do Brasil - IBGE/EMBRAPA)
# ==============================================================================
cat("\n--- 2. Solos (IBGE/EMBRAPA) ---\n")
solos_shp <- "02_dados_espaciais/VETORES_AMBIENTAIS/brasil_solos_5m_20201104/brasil_solos_5m_20201104.shp"
solos <- st_read(solos_shp, quiet = TRUE) |>
  select(ordem1, geometry) |>
  st_transform(st_crs(amcs_wgs84)) |>
  st_make_valid() |>
  mutate(ordem1 = if_else(is.na(ordem1), "AGUA_DUNAS", ordem1))

solos_amcs <- suppressWarnings(st_intersection(
  solos,
  amcs_wgs84 |> select(code_amc)
))

solos_amcs <- solos_amcs |>
  mutate(area_frag_km2 = as.numeric(st_area(geometry)) / 1e6)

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
  pivot_wider(
    names_from = ordem1,
    values_from = pct,
    values_fill = 0,
    names_prefix = "pct_solo_"
  ) |>
  rename_with(
    ~ str_to_lower(.) |>
      str_replace_all(" ", "_") |>
      str_replace_all("[^a-z0-9_]", ""),
    starts_with("pct_solo_")
  )

classe_dom <- pct_ordens |>
  group_by(code_amc) |>
  slice_max(pct, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(code_amc, solo_dominante = ordem1, pct_dominante = pct)

controles_solo <- tibble(code_amc = amcs_wgs84$code_amc) |>
  left_join(pct_wide, by = "code_amc") |>
  left_join(classe_dom, by = "code_amc") |>
  left_join(area_total_amc, by = "code_amc") |>
  mutate(across(starts_with("pct_solo_"), ~ replace_na(., 0)))

saveRDS(controles_solo, file.path(dir_dados, "controles_solo_1920.rds"))
cat(sprintf("✓ Solos extraídos: %d AMCs × %d variáveis\n", nrow(controles_solo), ncol(controles_solo) - 1))

# ==============================================================================
# 3. CONTROLES HIDROGRÁFICOS (ANA - BHO)
# ==============================================================================
cat("\n--- 3. Hidrografia (ANA BHO) ---\n")
rios_shp <- "02_dados_espaciais/VETORES_AMBIENTAIS/GEOFT_BHO_REF_RIO/GEOFT_BHO_REF_RIO.shp"
rios_raw <- st_read(rios_shp, quiet = TRUE)

rios <- rios_raw |>
  mutate(
    otto_digits = nchar(gsub("_.*", "", CORIO)),
    nivel_rio   = case_when(
      otto_digits <= 7 ~ "principal",
      otto_digits <= 9 ~ "medio",
      TRUE             ~ "tributario"
    )
  )

bbox_ne <- st_bbox(amcs_utm)
rios_utm <- rios |>
  st_transform(crs_utm) |>
  suppressWarnings(st_crop(bbox_ne))

centroides <- st_centroid(amcs_utm)

# Distância a qualquer rio
dist_qualquer <- st_distance(centroides, rios_utm)
dist_rio_km   <- as.numeric(apply(dist_qualquer, 1, min)) / 1000

# Distância a rios principais
rios_principais <- filter(rios_utm, nivel_rio == "principal")
dist_principal  <- st_distance(centroides, rios_principais)
dist_principal_km <- as.numeric(apply(dist_principal, 1, min)) / 1000

dist_df <- tibble(
  code_amc              = amcs_utm$code_amc,
  dist_rio_km           = dist_rio_km,
  dist_rio_principal_km = dist_principal_km
)

# Interseção de segmentos com AMCs
rios_in_amcs <- suppressWarnings(st_intersection(
  rios_utm |> select(NORIOCOMP, nivel_rio, otto_digits),
  amcs_utm |> select(code_amc)
)) |>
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

area_amc <- amcs_utm |>
  st_drop_geometry() |>
  select(code_amc, area_amc_km2)

controles_rios <- dist_df |>
  left_join(stats_rios, by = "code_amc") |>
  left_join(area_amc, by = "code_amc") |>
  mutate(
    comp_total_rios_km      = replace_na(comp_total_rios_km, 0),
    comp_rios_principais_km = replace_na(comp_rios_principais_km, 0),
    comp_maior_rio_km       = replace_na(comp_maior_rio_km, 0),
    n_segmentos_rios        = replace_na(n_segmentos_rios, 0),
    n_rios_distintos        = replace_na(n_rios_distintos, 0),
    densidade_hidro_km_km2  = comp_total_rios_km / area_amc_km2
  ) |>
  select(-area_amc_km2)

saveRDS(controles_rios, file.path(dir_dados, "controles_rios_1920.rds"))
cat(sprintf("✓ Rios extraídos: %d AMCs × %d variáveis\n", nrow(controles_rios), ncol(controles_rios) - 1))

# ==============================================================================
# 4. CONTROLES TOPOGRÁFICOS / RELEVO (SRTM via elevatr)
# ==============================================================================
bbox_poly <- st_sf(id = 1, geometry = st_as_sfc(st_bbox(amcs_wgs84)))
elev_ras <- get_elev_raster(locations = bbox_poly, z = 5, clip = "bbox")
dem <- rast(elev_ras)
names(dem) <- "altitude_m"
slope <- terrain(dem, v = "slope", unit = "degrees")
names(slope) <- "declividade_graus"
tri <- terrain(dem, v = "TRI")
names(tri) <- "rugosidade_tri"

topo_stack <- c(dem, slope, tri)
amc_terra <- vect(amcs_wgs84)
extraidos_topo <- terra::extract(topo_stack, amc_terra, fun = mean, na.rm = TRUE)

controles_relevo <- tibble(
  code_amc          = amcs_wgs84$code_amc,
  altitude_media_m  = extraidos_topo$altitude_m,
  declividade_media = extraidos_topo$declividade_graus,
  rugosidade_media  = extraidos_topo$rugosidade_tri
) |>
  mutate(across(c(altitude_media_m, declividade_media, rugosidade_media),
                ~ ifelse(is.na(.), mean(., na.rm = TRUE), .)))

saveRDS(controles_relevo, file.path(dir_dados, "controles_relevo_1920.rds"))
cat(sprintf("✓ Relevo extraído: %d AMCs × %d variáveis\n", nrow(controles_relevo), ncol(controles_relevo) - 1))

# ==============================================================================
# 5. DUMMY SEMIÁRIDO
# ==============================================================================
cat("\n--- 5. Dummy Semiárido ---\n")
p_semiarido <- "01-dados/brutos/lista_municipios_Semiarido_2022.xlsx"
df_semi <- read_excel(p_semiarido)
codigos_semiarido <- as.character(df_semi$CD_MUN)

amc_map_1920 <- read_csv(file.path(dir_dados, "amc_map_1920.csv"), show_col_types = FALSE)

amcs_semiarido <- amc_map_1920 |>
  group_by(code_amc) |>
  summarise(
    semiarido = as.integer(any(as.character(code_muni) %in% codigos_semiarido)),
    .groups = "drop"
  )

saveRDS(amcs_semiarido, file.path(dir_dados, "dummy_semiarido_1920.rds"))
cat(sprintf("✓ Semiárido: %d de %d AMCs pertencem ao semiárido\n",
            sum(amcs_semiarido$semiarido), nrow(amcs_semiarido)))

# ==============================================================================
# 6. UNIFICAÇÃO DOS CONTROLES AMBIENTAIS
# ==============================================================================
cat("\n--- 6. Unificando Controles Ambientais ---\n")
controles_unificados <- amcs_utm |>
  st_drop_geometry() |>
  select(code_amc, state_abbr, area_amc_km2) |>
  left_join(controles_clima, by = "code_amc") |>
  left_join(controles_solo, by = "code_amc") |>
  left_join(controles_rios, by = "code_amc") |>
  left_join(controles_relevo, by = "code_amc") |>
  left_join(amcs_semiarido, by = "code_amc")

saveRDS(controles_unificados, file.path(dir_dados, "controles_ambientais_unificados_1920.rds"))
write_csv(controles_unificados, file.path(dir_dados, "controles_ambientais_unificados_1920.csv"))

cat(sprintf("✓ Controles unificados com sucesso: %d AMCs × %d colunas!\n",
            nrow(controles_unificados), ncol(controles_unificados)))
