# ==============================================================================
# MODULO 1 - SCRIPT 01: CONSTRUCAO DAS 3 BASES HARMONIZADAS E AUDITORIA
# Revisao Metodologica (Pareceres) - Ferrovias Nordeste
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(readxl)
  library(stringr)
  library(purrr)
})

sf::sf_use_s2(FALSE)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

cat("=== INICIANDO MODULO 1 (01_construir_bases_integradas.R) ===\n")

# Carregar configuracao do setup
cfg <- readRDS("01-dados/processados/revisao_pareceres/config_revisao.rds")
obg_data_dir <- file.path(cfg$obg_dir, "data")
out_data_dir <- "01-dados/processados/revisao_pareceres"
out_res_dir  <- "03-resultados/revisao_pareceres/modulo1"

dir.create(out_data_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(out_res_dir, showWarnings = FALSE, recursive = TRUE)

crs_metric <- 31984L # SIRGAS 2000 / UTM zone 24S
ne_states  <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
ne_codes   <- 21:29

# ==============================================================================
# 1. FUNCOES AUXILIARES ESPACIAIS E TOPOLOGICAS
# ==============================================================================

extrair_nos_ferrovia <- function(ferro_real, ferro_sint, corte = NULL, snap_tol = 50) {
  if (!is.null(corte)) {
    fr <- ferro_real |> filter(!is.na(ano_inaug) & ano_inaug <= corte)
    fs <- ferro_sint |> filter(!is.na(ano_inaug) & ano_inaug <= corte)
  } else {
    fr <- ferro_real |> filter(!is.na(ano_inaug))
    fs <- ferro_sint |> filter(!is.na(ano_inaug))
  }

  empty_pts <- st_sf(geometry = st_sfc(crs = st_crs(ferro_real)))

  # --- Nos da rede real (pontas grau=1 e entroncamentos grau>=3) ---
  if (nrow(fr) > 0) {
    fr_lines <- suppressWarnings(st_cast(st_geometry(fr), "LINESTRING"))
    pts_list <- lapply(seq_along(fr_lines), function(i) {
      cc <- st_coordinates(fr_lines[i])
      if (nrow(cc) < 2) return(NULL)
      rbind(cc[1, 1:2, drop = FALSE], cc[nrow(cc), 1:2, drop = FALSE])
    })
    todos <- as.data.frame(do.call(rbind, pts_list))
    names(todos) <- c("X", "Y")
    todos <- todos |>
      mutate(
        Xr = round(X / snap_tol) * snap_tol,
        Yr = round(Y / snap_tol) * snap_tol
      )

    contagem <- todos |>
      group_by(Xr, Yr) |>
      summarise(
        n = n(),
        X = first(X),
        Y = first(Y),
        .groups = "drop"
      )

    df_ponta    <- contagem |> filter(n == 1L)
    df_junction <- contagem |> filter(n >= 3L)

    pts_ponta <- if (nrow(df_ponta) > 0) {
      st_as_sf(df_ponta, coords = c("X", "Y"), crs = st_crs(ferro_real))
    } else empty_pts

    pts_junction <- if (nrow(df_junction) > 0) {
      st_as_sf(df_junction, coords = c("X", "Y"), crs = st_crs(ferro_real))
    } else empty_pts
  } else {
    pts_ponta    <- empty_pts
    pts_junction <- empty_pts
  }

  # --- Nos O-D da rede sintetica LCP ---
  if (nrow(fs) > 0) {
    fs_lines <- suppressWarnings(st_cast(st_geometry(fs), "LINESTRING"))
    od_list <- lapply(seq_along(fs_lines), function(i) {
      cc <- st_coordinates(fs_lines[i])
      if (nrow(cc) < 2) return(NULL)
      rbind(cc[1, 1:2, drop = FALSE], cc[nrow(cc), 1:2, drop = FALSE])
    })
    od_df <- as.data.frame(do.call(rbind, od_list))
    names(od_df) <- c("X", "Y")
    od_df <- od_df |>
      mutate(
        Xr = round(X / snap_tol) * snap_tol,
        Yr = round(Y / snap_tol) * snap_tol
      ) |>
      distinct(Xr, Yr, .keep_all = TRUE)

    pts_lcp_od <- if (nrow(od_df) > 0) {
      st_as_sf(od_df, coords = c("X", "Y"), crs = st_crs(ferro_sint))
    } else empty_pts
  } else {
    pts_lcp_od <- empty_pts
  }

  list(
    pts_ponta    = pts_ponta,
    pts_junction = pts_junction,
    pts_lcp_od   = pts_lcp_od
  )
}

flag_intersecao_pts <- function(poly_sf, pts_sf) {
  if (nrow(pts_sf) == 0) return(rep(0L, nrow(poly_sf)))
  as.integer(lengths(st_intersects(poly_sf, pts_sf)) > 0L)
}

calc_densidade_buffer <- function(poly_utm, id_col, area_col, lines_utm, dist_m) {
  n_poly <- nrow(poly_utm)
  if (nrow(lines_utm) == 0) return(rep(0, n_poly))

  buf <- st_union(st_buffer(lines_utm, dist = dist_m))
  idx <- which(lengths(st_intersects(poly_utm, buf)) > 0L)
  if (length(idx) == 0) return(rep(0, n_poly))

  sub_poly <- poly_utm[idx, id_col, drop = FALSE]
  inter <- suppressWarnings(st_intersection(sub_poly, buf))
  if (nrow(inter) == 0) return(rep(0, n_poly))

  inter$area_int_km2 <- as.numeric(st_area(inter)) / 1e6
  agg <- inter |>
    st_drop_geometry() |>
    group_by(.data[[id_col]]) |>
    summarise(area_int_km2 = sum(area_int_km2, na.rm = TRUE), .groups = "drop")

  df_ref <- poly_utm |>
    st_drop_geometry() |>
    select(all_of(c(id_col, area_col))) |>
    left_join(agg, by = id_col) |>
    mutate(
      area_int_km2 = replace_na(area_int_km2, 0),
      dens = area_int_km2 / .data[[area_col]],
      dens = pmin(pmax(dens, 0), 1)
    )

  return(df_ref$dens)
}

# ==============================================================================
# 2. CARREGAR REDES FERROVIARIAS E ROTAS LCP DE 1872
# ==============================================================================
cat("\n1. Carregando geometrias ferroviarias e rotas LCP de 1872...\n")

ferro_real <- st_read("05-geometrias/ferrovias_cronologicas.gpkg", quiet = TRUE) |>
  st_transform(crs_metric) |>
  st_make_valid()

ferro_sint <- st_read("05-geometrias/Rotas_LCP_OD_Real.gpkg", quiet = TRUE) |>
  st_transform(crs_metric) |>
  st_make_valid()

tri_routes <- st_read(file.path(obg_data_dir, "shapes/TRI_shape/TRI_path_time.shp"), quiet = TRUE) |>
  st_transform(crs_metric) |>
  mutate(
    or_cdmn_num  = as.integer(as.character(or_cdmn)),
    dst_cdm_num  = as.integer(as.character(dst_cdm)),
    or_uf        = floor(or_cdmn_num / 1e5),
    dst_uf       = floor(dst_cdm_num / 1e5)
  ) |>
  filter(or_uf %in% ne_codes | dst_uf %in% ne_codes)

cat(sprintf("   Ferrovia real: %d segmentos | LCP real: %d rotas | TRI NE: %d rotas\n",
            nrow(ferro_real), nrow(ferro_sint), nrow(tri_routes)))
stopifnot(nrow(tri_routes) == 863L)

# Extrair nos por corte e acumulado
nos_1920 <- extrair_nos_ferrovia(ferro_real, ferro_sint, corte = 1920)
nos_1950 <- extrair_nos_ferrovia(ferro_real, ferro_sint, corte = 1950)
nos_1958 <- extrair_nos_ferrovia(ferro_real, ferro_sint, corte = 1958)
nos_ever <- extrair_nos_ferrovia(ferro_real, ferro_sint, corte = NULL)

# ==============================================================================
# 3. BASE 1: MUNICIPIOS 2010 DO NORDESTE (N = 1.794)
# ==============================================================================
cat("\n2. Construindo BASE 1 (Municipios 2010 NE, N=1.794)...\n")

muns10_sf <- st_read(file.path(obg_data_dir, "shapes/mun2010/muns2010.shp"), quiet = TRUE) |>
  filter(code_state %in% ne_codes) |>
  st_transform(crs_metric) |>
  st_make_valid()
muns10_sf$area_mun_km2 <- as.numeric(st_area(muns10_sf)) / 1e6

mun10data_ne <- read_csv(file.path(obg_data_dir, "mun10data.csv"), show_col_types = FALSE) |>
  filter(code_state %in% ne_codes, sample == 2010)

stopifnot(nrow(muns10_sf) == 1794L, nrow(mun10data_ne) == 1794L)

mun_sf <- muns10_sf |>
  inner_join(mun10data_ne |> select(-code_state), by = "code_muni") |>
  arrange(code_muni)

stopifnot(nrow(mun_sf) == 1794L)

# 3.1 Densidades de buffer 5km (acumulado e pos-1872) + 10km/20km
cortes_5km <- c(1872L, 1920L, 1950L, 1958L)
for (yr in cortes_5km) {
  cat(sprintf("   Calculando buffers 5km ate %d...\n", yr))
  mun_sf[[paste0("dens_real_5km_", yr)]] <- calc_densidade_buffer(
    mun_sf, "code_muni", "area_mun_km2",
    ferro_real |> filter(!is.na(ano_inaug) & ano_inaug <= yr), 5000
  )
  mun_sf[[paste0("dens_sint_5km_", yr)]] <- calc_densidade_buffer(
    mun_sf, "code_muni", "area_mun_km2",
    ferro_sint |> filter(!is.na(ano_inaug) & ano_inaug <= yr), 5000
  )
}

for (yr in c(1920L, 1950L, 1958L)) {
  cat(sprintf("   Calculando buffers pos-1872 (1873-%d)...\n", yr))
  mun_sf[[paste0("dens_real_post72_5km_", yr)]] <- calc_densidade_buffer(
    mun_sf, "code_muni", "area_mun_km2",
    ferro_real |> filter(!is.na(ano_inaug) & ano_inaug > 1872 & ano_inaug <= yr), 5000
  )
  mun_sf[[paste0("dens_sint_post72_5km_", yr)]] <- calc_densidade_buffer(
    mun_sf, "code_muni", "area_mun_km2",
    ferro_sint |> filter(!is.na(ano_inaug) & ano_inaug > 1872 & ano_inaug <= yr), 5000
  )
}

for (yr in c(1920L, 1950L)) {
  for (r_km in c(10L, 20L)) {
    cat(sprintf("   Calculando buffers %dkm ate %d...\n", r_km, yr))
    mun_sf[[paste0("dens_real_", r_km, "km_", yr)]] <- calc_densidade_buffer(
      mun_sf, "code_muni", "area_mun_km2",
      ferro_real |> filter(!is.na(ano_inaug) & ano_inaug <= yr), r_km * 1000
    )
    mun_sf[[paste0("dens_sint_", r_km, "km_", yr)]] <- calc_densidade_buffer(
      mun_sf, "code_muni", "area_mun_km2",
      ferro_sint |> filter(!is.na(ano_inaug) & ano_inaug <= yr), r_km * 1000
    )
  }
}

# 3.2 Flags de nos, sedes 1872 e vizinhanca
mun_sf$hasSeat72_int <- as.integer(as.logical(mun_sf$hasSeat72))

map_nos_mun <- list("1920" = nos_1920, "1950" = nos_1950, "1958" = nos_1958, "ever" = nos_ever)
for (tag in names(map_nos_mun)) {
  ns <- map_nos_mun[[tag]]
  p_flag <- flag_intersecao_pts(mun_sf, ns$pts_ponta)
  j_flag <- flag_intersecao_pts(mun_sf, ns$pts_junction)
  o_flag <- flag_intersecao_pts(mun_sf, ns$pts_lcp_od)
  any_flag <- as.integer(p_flag == 1L | j_flag == 1L | o_flag == 1L)
  exc_flag <- as.integer(mun_sf$hasSeat72_int == 1L | any_flag == 1L)

  mun_sf[[paste0("is_ponta_", tag)]]                    <- p_flag
  mun_sf[[paste0("is_junction_", tag)]]                 <- j_flag
  mun_sf[[paste0("is_lcp_od_", tag)]]                   <- o_flag
  mun_sf[[paste0("is_any_rail_node_", tag)]]            <- any_flag
  mun_sf[[paste0("exclude_nodes_and_seats72_", tag)]]   <- exc_flag
}

# Vizinhanca do corredor sintetico (similar ao tritime_neighbor)
touch_mat <- st_touches(mun_sf, sparse = FALSE)
for (yr in c(1920L, 1950L)) {
  col_s <- paste0("dens_sint_5km_", yr)
  in_corridor <- mun_sf[[col_s]] > 0
  touches_corridor <- as.logical(touch_mat %*% as.numeric(in_corridor) > 0)
  mun_sf[[paste0("rail_sint_neighbor_", yr)]] <- as.integer(in_corridor | touches_corridor)
}

# 3.3 Placebos LCP entre sedes 1872 nao conectadas por trilhos
cat("   Calculando placebos de LCPs 1872 sem trilhos...\n")
atend_1920 <- mun_sf$code_muni[mun_sf$dens_real_5km_1920 > 0]
atend_1950 <- mun_sf$code_muni[mun_sf$dens_real_5km_1950 > 0]

tri_no_rail_1920 <- tri_routes |> filter(!(or_cdmn_num %in% atend_1920 & dst_cdm_num %in% atend_1920))
tri_no_rail_1950 <- tri_routes |> filter(!(or_cdmn_num %in% atend_1950 & dst_cdm_num %in% atend_1950))
tri_puro_1950    <- tri_no_rail_1950 |> filter(is.na(mail) & is.na(trade))

cat(sprintf("   Rotas TRI NE nao conectadas por trilhos: 1920=%d | 1950=%d | Puro (sem tropa/correio)=%d\n",
            nrow(tri_no_rail_1920), nrow(tri_no_rail_1950), nrow(tri_puro_1950)))

mun_sf$lcp1872_sem_trilho_1920_5km <- calc_densidade_buffer(
  mun_sf, "code_muni", "area_mun_km2", tri_no_rail_1920, 5000
)
mun_sf$lcp1872_sem_trilho_1950_5km <- calc_densidade_buffer(
  mun_sf, "code_muni", "area_mun_km2", tri_no_rail_1950, 5000
)
mun_sf$lcp1872_puro_sem_trilho_sem_tropa_1950_5km <- calc_densidade_buffer(
  mun_sf, "code_muni", "area_mun_km2", tri_puro_1950, 5000
)

# 3.4 Semiarido e Outcomes Brutos Municipais
cat("   Integrando semiarido e outcomes brutos municipais...\n")
semi_df <- read_excel("01-dados/brutos/lista_municipios_Semiarido_2022.xlsx")
semi_codes <- unique(as.integer(semi_df$CD_MUN))
mun_sf$semiarido_2022 <- as.integer(mun_sf$code_muni %in% semi_codes)

# PIB e VAB municipal
raw_pib_1 <- read_csv("01-dados/brutos/outcomes/pib_vab_municipal_ne.csv", show_col_types = FALSE) |>
  filter(floor(code_muni / 1e5) %in% ne_codes)
raw_pib_2 <- read_csv("01-dados/brutos/outcomes_recentes/pib_municipal_ne_21_23.csv", show_col_types = FALSE) |>
  filter(floor(code_muni / 1e5) %in% ne_codes)

# Verificar e remover eventual duplicata entre arquivos dando preferencia ao recente para 2021-2023
raw_pib_all <- bind_rows(
  raw_pib_1 |> filter(!(ano >= 2021 & serie == "PIB")),
  raw_pib_2
) |>
  group_by(code_muni, ano, serie) |>
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop")

pib_wide_mun <- raw_pib_all |>
  filter(
    serie %in% c("PIB", "PIBAG", "PIBI", "PIBSE"),
    ano %in% c(1970, 1980, 1996, 2000, 2010, 2019, 2021, 2023)
  ) |>
  pivot_wider(
    names_from = c(serie, ano),
    values_from = value,
    names_glue = "{tolower(serie)}_{ano}"
  )

# Populacao municipal
raw_pop <- read_csv("01-dados/brutos/outcomes/populacao_municipal_ne.csv", show_col_types = FALSE) |>
  filter(floor(code_muni / 1e5) %in% ne_codes, ano %in% c(1970, 1980, 1991, 2000, 2010, 2022)) |>
  group_by(code_muni, ano, serie) |>
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop")

pop_wide_mun <- raw_pop |>
  pivot_wider(names_from = serie, values_from = value) |>
  mutate(
    pop_urbana = coalesce(POPUR, 0),
    pop_rural  = coalesce(POPRU, 0),
    pop_total  = pop_urbana + pop_rural,
    tx_urb     = ifelse(pop_total > 0, 100 * pop_urbana / pop_total, NA_real_)
  ) |>
  select(code_muni, ano, pop_urbana, pop_rural, pop_total, tx_urb) |>
  pivot_wider(
    names_from = ano,
    values_from = c(pop_urbana, pop_rural, pop_total, tx_urb),
    names_glue = "{.value}_{ano}"
  )

# Indicadores sociais (IDHM, Gini, Pobreza)
raw_soc <- read_csv("01-dados/brutos/outcomes/social_idhm_gini_pobreza_municipal_ne.csv", show_col_types = FALSE) |>
  filter(floor(code_muni / 1e5) %in% ne_codes, ano %in% c(1991, 2000, 2010)) |>
  group_by(code_muni, ano, serie) |>
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop")

soc_wide_mun <- raw_soc |>
  pivot_wider(
    names_from = c(serie, ano),
    values_from = value,
    names_glue = "{tolower(serie)}_{ano}"
  )

# Join final na Base 1 e variaveis derivadas
base_mun2010_ne <- mun_sf |>
  st_drop_geometry() |>
  left_join(pib_wide_mun, by = "code_muni") |>
  left_join(pop_wide_mun, by = "code_muni") |>
  left_join(soc_wide_mun, by = "code_muni") |>
  mutate(
    ln_pib_2010    = ifelse(!is.na(pib_2010) & pib_2010 > 0, log(pib_2010), NA_real_),
    ln_pib_pc_2010 = ifelse(!is.na(pib_2010) & pib_2010 > 0 & !is.na(pop_total_2010) & pop_total_2010 > 0,
                            log(pib_2010 / pop_total_2010), NA_real_),
    ln_pibi_2010   = ifelse(!is.na(pibi_2010) & pibi_2010 > 0, log(pibi_2010), NA_real_),
    ln_pibse_2010  = ifelse(!is.na(pibse_2010) & pibse_2010 > 0, log(pibse_2010), NA_real_),
    ln_pibag_2010  = ifelse(!is.na(pibag_2010) & pibag_2010 > 0, log(pibag_2010), NA_real_),
    ln_pop_2010    = ifelse(!is.na(pop_total_2010) & pop_total_2010 > 0, log(pop_total_2010), NA_real_),
    ln_popden_2010 = ifelse(!is.na(pop_total_2010) & pop_total_2010 > 0, log(pop_total_2010 / area_mun_km2), NA_real_),
    ln_pib_2021    = ifelse(!is.na(pib_2021) & pib_2021 > 0, log(pib_2021), NA_real_),
    ln_pop_2022    = ifelse(!is.na(pop_total_2022) & pop_total_2022 > 0, log(pop_total_2022), NA_real_),
    ln_pib_pc_2021 = ifelse(!is.na(pib_2021) & pib_2021 > 0 & !is.na(pop_total_2022) & pop_total_2022 > 0,
                            log(pib_2021 / pop_total_2022), NA_real_)
  )

stopifnot(
  nrow(base_mun2010_ne) == 1794L,
  length(unique(base_mun2010_ne$CODAMC1872_1997)) == 209L
)

dens_cols_m1 <- grep("^(dens_|lcp1872_)", names(base_mun2010_ne), value = TRUE)
for (dc in dens_cols_m1) {
  stopifnot(all(!is.na(base_mun2010_ne[[dc]])), all(base_mun2010_ne[[dc]] >= 0 & base_mun2010_ne[[dc]] <= 1))
}

saveRDS(mun_sf |> select(code_muni, code_state, CODAMC1872_1997, area_mun_km2),
        file.path(out_data_dir, "geom_mun2010_ne_utm.rds"))
saveRDS(base_mun2010_ne, file.path(out_data_dir, "base_mun2010_ne.rds"))
write_csv(base_mun2010_ne, file.path(out_data_dir, "base_mun2010_ne.csv"))
cat("✓ BASE 1 salva: base_mun2010_ne.rds (1.794 municipios, 209 clusters AMC 1872)\n")

# ==============================================================================
# 4. BASE 2: PAINEL AMC 1920 (N = 394) E MCA20 OLD BUT GOLD (N = 390)
# ==============================================================================
cat("\n3. Construindo BASE 2 (AMC 1920 N=394 e MCA20 OBG N=390)...\n")

amc20_geom <- readRDS("01-dados/processados/amc_1920/amcs_geometria_1920.rds") |>
  st_transform(crs_metric) |>
  st_make_valid()
amc20_geom$area_amc20_km2 <- as.numeric(st_area(amc20_geom)) / 1e6

base_1920_orig <- readRDS("01-dados/processados/amc_1920/base_completa_integrada_buffer_1920.rds") |>
  filter(state_abbr %in% ne_states)
censo_1920 <- readRDS("01-dados/processados/amc_1920/outcomes_censo_1920.rds")
amc_map_1920 <- read_csv("01-dados/processados/amc_1920/amc_map_1920.csv", show_col_types = FALSE)

# Agregar PIB e VAB setorial em todos os anos censitarios (1920-2023) por AMC 1920
anos_pib_painel <- c(1920, 1939, 1949, 1959, 1970, 1980, 1996, 2000, 2010, 2021, 2023)
pib_amc20 <- raw_pib_all |>
  filter(serie %in% c("PIB", "PIBAG", "PIBI", "PIBSE"), ano %in% anos_pib_painel) |>
  inner_join(amc_map_1920, by = "code_muni") |>
  group_by(code_amc, ano, serie) |>
  summarise(v = sum(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(
    names_from = c(serie, ano),
    values_from = v,
    names_glue = "{tolower(serie)}_{ano}"
  )

# Agregar Populacao 1940-2022 por AMC 1920
raw_pop_full <- read_csv("01-dados/brutos/outcomes/populacao_municipal_ne.csv", show_col_types = FALSE) |>
  filter(ano %in% c(1940, 1950, 1960, 1970, 1980, 1991, 2000, 2010, 2022)) |>
  group_by(code_muni, ano, serie) |>
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop")

pop_amc20 <- raw_pop_full |>
  inner_join(amc_map_1920, by = "code_muni") |>
  group_by(code_amc, ano, serie) |>
  summarise(v = sum(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = serie, values_from = v) |>
  mutate(
    pop_urbana = coalesce(POPUR, 0),
    pop_rural  = coalesce(POPRU, 0),
    pop_total  = pop_urbana + pop_rural,
    tx_urb     = ifelse(pop_total > 0, 100 * pop_urbana / pop_total, NA_real_)
  ) |>
  select(code_amc, ano, pop_urbana, pop_rural, pop_total, tx_urb) |>
  pivot_wider(
    names_from = ano,
    values_from = c(pop_urbana, pop_rural, pop_total, tx_urb),
    names_glue = "{.value}_{ano}"
  )

# Carregar mca_20_00.shp + mca20data.csv do Old But Gold (N=390 no NE)
mca20_obg_shp <- st_read(file.path(obg_data_dir, "shapes/mca1920-2000/mca_20_00.shp"), quiet = TRUE) |>
  st_transform(crs_metric) |>
  st_make_valid()
mca20data_ne <- read_csv(file.path(obg_data_dir, "mca20data.csv"), show_col_types = FALSE) |>
  filter(code_state %in% ne_codes)

mca20_obg_ne_sf <- mca20_obg_shp |>
  inner_join(mca20data_ne, by = "CODAMC1")
mca20_obg_ne_sf$area_mca_km2 <- as.numeric(st_area(mca20_obg_ne_sf)) / 1e6

stopifnot(nrow(mca20_obg_ne_sf) == 390L, nrow(amc20_geom) == 394L)

# Intersecao espacial ponderada por area: mca_20_00 (390) -> amcs_geometria_1920 (394)
inter_20 <- suppressWarnings(st_intersection(
  amc20_geom |> select(code_amc),
  mca20_obg_ne_sf |> select(
    CODAMC1, tritimedensity, centrality,
    starts_with("road"), starts_with("OMA"),
    log_agriculture_density1920, log_industry_density1920, log_services_density1920,
    log_rug_median, log_elev_median, log_prec_median, log_temp_median,
    log_dist_to_river, log_dist_to_coast,
    starts_with("log_popden"), starts_with("urbrate")
  )
))
inter_20$w_area <- as.numeric(st_area(inter_20))

vars_obg_transfer <- setdiff(names(st_drop_geometry(inter_20)), c("code_amc", "CODAMC1", "w_area"))
obg_para_amc20 <- inter_20 |>
  st_drop_geometry() |>
  group_by(code_amc) |>
  summarise(
    CODAMC1_obg_dom = CODAMC1[which.max(w_area)],
    across(all_of(vars_obg_transfer), ~ {
      ok <- !is.na(.x) & w_area > 0
      if (!any(ok)) NA_real_ else sum(.x[ok] * w_area[ok]) / sum(w_area[ok])
    }),
    .groups = "drop"
  )

stopifnot(nrow(obg_para_amc20) == 394L)

# Flags de nos e densidades pos-1872 na geometria AMC 1920 (394)
for (yr in c(1872L, 1920L, 1950L, 1958L)) {
  amc20_geom[[paste0("dens_real_5km_", yr)]] <- calc_densidade_buffer(
    amc20_geom, "code_amc", "area_amc20_km2",
    ferro_real |> filter(!is.na(ano_inaug) & ano_inaug <= yr), 5000
  )
  amc20_geom[[paste0("dens_sint_5km_", yr)]] <- calc_densidade_buffer(
    amc20_geom, "code_amc", "area_amc20_km2",
    ferro_sint |> filter(!is.na(ano_inaug) & ano_inaug <= yr), 5000
  )
}
for (yr in c(1920L, 1950L, 1958L)) {
  amc20_geom[[paste0("dens_real_post72_5km_", yr)]] <- calc_densidade_buffer(
    amc20_geom, "code_amc", "area_amc20_km2",
    ferro_real |> filter(!is.na(ano_inaug) & ano_inaug > 1872 & ano_inaug <= yr), 5000
  )
  amc20_geom[[paste0("dens_sint_post72_5km_", yr)]] <- calc_densidade_buffer(
    amc20_geom, "code_amc", "area_amc20_km2",
    ferro_sint |> filter(!is.na(ano_inaug) & ano_inaug > 1872 & ano_inaug <= yr), 5000
  )
}

for (tag in c("1920", "1950", "1958", "ever")) {
  ns <- map_nos_mun[[tag]]
  p_flag <- flag_intersecao_pts(amc20_geom, ns$pts_ponta)
  j_flag <- flag_intersecao_pts(amc20_geom, ns$pts_junction)
  o_flag <- flag_intersecao_pts(amc20_geom, ns$pts_lcp_od)
  amc20_geom[[paste0("is_ponta_", tag)]]         <- p_flag
  amc20_geom[[paste0("is_junction_", tag)]]      <- j_flag
  amc20_geom[[paste0("is_lcp_od_", tag)]]        <- o_flag
  amc20_geom[[paste0("is_any_rail_node_", tag)]] <- as.integer(p_flag == 1L | j_flag == 1L | o_flag == 1L)
}

# Centroides lon/lat das AMCs 1920 para inferencia espacial
cent20_ll <- amc20_geom |> st_centroid() |> st_transform(4326)
cc20 <- st_coordinates(cent20_ll)
amc20_geom$lon_amc20 <- cc20[, 1]
amc20_geom$lat_amc20 <- cc20[, 2]

# Consolidar base_amc1920_painel_ne (N = 394)
cols_novas_20 <- setdiff(names(st_drop_geometry(amc20_geom)), "code_amc")
base_amc1920_painel_ne <- base_1920_orig |>
  select(-any_of(cols_novas_20)) |>
  left_join(st_drop_geometry(amc20_geom), by = "code_amc") |>
  select(-any_of(setdiff(names(censo_1920), "code_amc"))) |>
  left_join(censo_1920, by = "code_amc") |>
  select(-any_of(setdiff(names(pib_amc20), "code_amc"))) |>
  left_join(pib_amc20, by = "code_amc") |>
  select(-any_of(setdiff(names(pop_amc20), "code_amc"))) |>
  left_join(pop_amc20, by = "code_amc") |>
  select(-any_of(setdiff(names(obg_para_amc20), "code_amc"))) |>
  left_join(obg_para_amc20, by = "code_amc") |>
  mutate(
    pop_total_1920 = popu_1920,
    ln_popden_1920 = ifelse(!is.na(popu_1920) & popu_1920 > 0, log(popu_1920 / area_amc20_km2), NA_real_)
  )

# Gerar ln_pib_*, ln_pibi_*, ln_pop_*, ln_popden_* para o painel 1920-2023
for (yr in anos_pib_painel) {
  for (pref in c("pib", "pibag", "pibi", "pibse")) {
    cn <- paste0(pref, "_", yr)
    if (cn %in% names(base_amc1920_painel_ne)) {
      v <- base_amc1920_painel_ne[[cn]]
      base_amc1920_painel_ne[[paste0("ln_", cn)]]  <- ifelse(!is.na(v) & v > 0, log(v), NA_real_)
      base_amc1920_painel_ne[[paste0("ihs_", cn)]] <- asinh(replace_na(v, 0))
    }
  }
}
for (yr in c(1940, 1950, 1960, 1970, 1980, 1991, 2000, 2010, 2022)) {
  cn <- paste0("pop_total_", yr)
  if (cn %in% names(base_amc1920_painel_ne)) {
    v <- base_amc1920_painel_ne[[cn]]
    base_amc1920_painel_ne[[paste0("ln_pop_", yr)]]    <- ifelse(!is.na(v) & v > 0, log(v), NA_real_)
    base_amc1920_painel_ne[[paste0("ln_popden_", yr)]] <- ifelse(!is.na(v) & v > 0, log(v / base_amc1920_painel_ne$area_amc20_km2), NA_real_)
  }
}

stopifnot(nrow(base_amc1920_painel_ne) == 394L)
saveRDS(base_amc1920_painel_ne, file.path(out_data_dir, "base_amc1920_painel_ne.rds"))
write_csv(base_amc1920_painel_ne, file.path(out_data_dir, "base_amc1920_painel_ne.csv"))

# Tambem gerar base_mca20_obg_ne (N = 390 direto nos poligonos do Old But Gold)
for (yr in c(1872L, 1920L, 1950L, 1958L)) {
  mca20_obg_ne_sf[[paste0("dens_real_5km_", yr)]] <- calc_densidade_buffer(
    mca20_obg_ne_sf, "CODAMC1", "area_mca_km2",
    ferro_real |> filter(!is.na(ano_inaug) & ano_inaug <= yr), 5000
  )
  mca20_obg_ne_sf[[paste0("dens_sint_5km_", yr)]] <- calc_densidade_buffer(
    mca20_obg_ne_sf, "CODAMC1", "area_mca_km2",
    ferro_sint |> filter(!is.na(ano_inaug) & ano_inaug <= yr), 5000
  )
}
for (yr in c(1920L, 1950L, 1958L)) {
  mca20_obg_ne_sf[[paste0("dens_real_post72_5km_", yr)]] <- calc_densidade_buffer(
    mca20_obg_ne_sf, "CODAMC1", "area_mca_km2",
    ferro_real |> filter(!is.na(ano_inaug) & ano_inaug > 1872 & ano_inaug <= yr), 5000
  )
  mca20_obg_ne_sf[[paste0("dens_sint_post72_5km_", yr)]] <- calc_densidade_buffer(
    mca20_obg_ne_sf, "CODAMC1", "area_mca_km2",
    ferro_sint |> filter(!is.na(ano_inaug) & ano_inaug > 1872 & ano_inaug <= yr), 5000
  )
}
for (tag in c("1920", "1950", "1958", "ever")) {
  ns <- map_nos_mun[[tag]]
  p_flag <- flag_intersecao_pts(mca20_obg_ne_sf, ns$pts_ponta)
  j_flag <- flag_intersecao_pts(mca20_obg_ne_sf, ns$pts_junction)
  o_flag <- flag_intersecao_pts(mca20_obg_ne_sf, ns$pts_lcp_od)
  mca20_obg_ne_sf[[paste0("is_ponta_", tag)]]         <- p_flag
  mca20_obg_ne_sf[[paste0("is_junction_", tag)]]      <- j_flag
  mca20_obg_ne_sf[[paste0("is_lcp_od_", tag)]]        <- o_flag
  mca20_obg_ne_sf[[paste0("is_any_rail_node_", tag)]] <- as.integer(p_flag == 1L | j_flag == 1L | o_flag == 1L)
}
base_mca20_obg_ne <- mca20_obg_ne_sf |> st_drop_geometry()
stopifnot(nrow(base_mca20_obg_ne) == 390L)
saveRDS(base_mca20_obg_ne, file.path(out_data_dir, "base_mca20_obg_ne.rds"))

cat("✓ BASE 2 salva: base_amc1920_painel_ne.rds (394 AMCs) e base_mca20_obg_ne.rds (390 MCAs OBG)\n")

# ==============================================================================
# 5. BASE 3: AMCs DE 1872 DO NORDESTE (N = 209) PARA PLACEBO PRE-TRATAMENTO
# ==============================================================================
cat("\n4. Construindo BASE 3 (AMCs 1872 NE, N=209)...\n")

amc72_sf <- mun_sf |>
  select(code_state, CODAMC1872_1997) |>
  group_by(code_state, CODAMC1872_1997) |>
  summarise(.groups = "drop") |>
  st_make_valid()
amc72_sf$area_amc72_km2 <- as.numeric(st_area(amc72_sf)) / 1e6

d72_ne <- read_csv(file.path(obg_data_dir, "mca72data.csv"), show_col_types = FALSE) |>
  filter(code_state %in% ne_codes)

stopifnot(nrow(amc72_sf) == 209L, nrow(d72_ne) == 209L)

pts72_utm <- st_as_sf(d72_ne, coords = c("longitude", "latitude"), crs = 4326) |>
  st_transform(crs_metric)
cent72_utm <- suppressWarnings(st_centroid(amc72_sf))
nearest_idx <- st_nearest_feature(pts72_utm, cent72_utm)

stopifnot(
  length(unique(nearest_idx)) == 209L,
  all(d72_ne$code_state == amc72_sf$code_state[nearest_idx])
)

d72_ne$CODAMC1872_1997 <- amc72_sf$CODAMC1872_1997[nearest_idx]

# Densidades de buffer 5km (acumulado e pos-1872) diretamente nos 209 poligonos de 1872
for (yr in c(1872L, 1920L, 1950L, 1958L)) {
  amc72_sf[[paste0("dens_real_5km_", yr)]] <- calc_densidade_buffer(
    amc72_sf, "CODAMC1872_1997", "area_amc72_km2",
    ferro_real |> filter(!is.na(ano_inaug) & ano_inaug <= yr), 5000
  )
  amc72_sf[[paste0("dens_sint_5km_", yr)]] <- calc_densidade_buffer(
    amc72_sf, "CODAMC1872_1997", "area_amc72_km2",
    ferro_sint |> filter(!is.na(ano_inaug) & ano_inaug <= yr), 5000
  )
}
for (yr in c(1920L, 1950L, 1958L)) {
  amc72_sf[[paste0("dens_real_post72_5km_", yr)]] <- calc_densidade_buffer(
    amc72_sf, "CODAMC1872_1997", "area_amc72_km2",
    ferro_real |> filter(!is.na(ano_inaug) & ano_inaug > 1872 & ano_inaug <= yr), 5000
  )
  amc72_sf[[paste0("dens_sint_post72_5km_", yr)]] <- calc_densidade_buffer(
    amc72_sf, "CODAMC1872_1997", "area_amc72_km2",
    ferro_sint |> filter(!is.na(ano_inaug) & ano_inaug > 1872 & ano_inaug <= yr), 5000
  )
}

# Agregar tritimedensity e centrality ponderados por area municipal
agg72_mun <- mun10data_ne |>
  group_by(CODAMC1872_1997) |>
  summarise(
    tritimedensity_w = weighted.mean(tritimedensity, w = area, na.rm = TRUE),
    centrality_w     = weighted.mean(centrality, w = area, na.rm = TRUE),
    n_muns_2010      = n(),
    n_seats_1872     = sum(as.integer(as.logical(hasSeat72)), na.rm = TRUE),
    .groups = "drop"
  )

# Flags de nos ferroviarios na AMC 1872
for (tag in c("1920", "1950")) {
  ns <- map_nos_mun[[tag]]
  amc72_sf[[paste0("is_ponta_", tag)]]    <- flag_intersecao_pts(amc72_sf, ns$pts_ponta)
  amc72_sf[[paste0("is_junction_", tag)]] <- flag_intersecao_pts(amc72_sf, ns$pts_junction)
  amc72_sf[[paste0("is_lcp_od_", tag)]]   <- flag_intersecao_pts(amc72_sf, ns$pts_lcp_od)
}

base_amc1872_placebo_ne <- amc72_sf |>
  st_drop_geometry() |>
  left_join(d72_ne |> select(-code_state), by = "CODAMC1872_1997") |>
  left_join(agg72_mun, by = "CODAMC1872_1997") |>
  mutate(
    had_rail_1872 = as.integer(dens_real_5km_1872 > 0),
    across(where(is.numeric), ~ ifelse(is.finite(.x), .x, NA_real_))
  )

stopifnot(nrow(base_amc1872_placebo_ne) == 209L)
saveRDS(base_amc1872_placebo_ne, file.path(out_data_dir, "base_amc1872_placebo_ne.rds"))
write_csv(base_amc1872_placebo_ne, file.path(out_data_dir, "base_amc1872_placebo_ne.csv"))
cat("✓ BASE 3 salva: base_amc1872_placebo_ne.rds (209 AMCs 1872)\n")

# ==============================================================================
# 6. AUDITORIA E TABELAS DESCRITIVAS DO MODULO 1
# ==============================================================================
cat("\n5. Gerando auditorias e tabelas descritivas do Modulo 1...\n")

# 6.1 Auditoria de amostras e nos
audit_rows <- list(
  tibble(
    base = "Mun2010_NE", corte = "Total",
    filtro = "Todos os municipios NE",
    n_obs = nrow(base_mun2010_ne),
    n_clusters_amc72 = n_distinct(base_mun2010_ne$CODAMC1872_1997),
    n_sedes_1872 = sum(base_mun2010_ne$hasSeat72_int == 1L),
    n_pontas = NA_integer_, n_entroncamentos = NA_integer_, n_lcp_od = NA_integer_
  )
)

for (tag in c("1920", "1950", "1958")) {
  df_no_ponta <- base_mun2010_ne |> filter(.data[[paste0("is_ponta_", tag)]] == 0L)
  df_no_node  <- base_mun2010_ne |> filter(.data[[paste0("is_any_rail_node_", tag)]] == 0L)
  df_clean    <- base_mun2010_ne |> filter(.data[[paste0("exclude_nodes_and_seats72_", tag)]] == 0L)
  df_viz      <- df_clean |> filter(.data[[paste0("rail_sint_neighbor_", ifelse(tag == "1958", "1950", tag))]] == 1L)

  n_p <- sum(base_mun2010_ne[[paste0("is_ponta_", tag)]] == 1L)
  n_j <- sum(base_mun2010_ne[[paste0("is_junction_", tag)]] == 1L)
  n_o <- sum(base_mun2010_ne[[paste0("is_lcp_od_", tag)]] == 1L)

  audit_rows <- c(audit_rows, list(
    tibble(base = "Mun2010_NE", corte = tag, filtro = "Exclui apenas pontas",
           n_obs = nrow(df_no_ponta), n_clusters_amc72 = n_distinct(df_no_ponta$CODAMC1872_1997),
           n_sedes_1872 = sum(df_no_ponta$hasSeat72_int == 1L),
           n_pontas = n_p, n_entroncamentos = n_j, n_lcp_od = n_o),
    tibble(base = "Mun2010_NE", corte = tag, filtro = "Exclui todos os nos (pontas + entroncamentos + O-D)",
           n_obs = nrow(df_no_node), n_clusters_amc72 = n_distinct(df_no_node$CODAMC1872_1997),
           n_sedes_1872 = sum(df_no_node$hasSeat72_int == 1L),
           n_pontas = n_p, n_entroncamentos = n_j, n_lcp_od = n_o),
    tibble(base = "Mun2010_NE", corte = tag, filtro = "Amostra Limpa (exclui sedes 1872 + todos os nos)",
           n_obs = nrow(df_clean), n_clusters_amc72 = n_distinct(df_clean$CODAMC1872_1997),
           n_sedes_1872 = 0L,
           n_pontas = n_p, n_entroncamentos = n_j, n_lcp_od = n_o),
    tibble(base = "Mun2010_NE", corte = tag, filtro = "Amostra Limpa + Vizinhos do corredor LCP",
           n_obs = nrow(df_viz), n_clusters_amc72 = n_distinct(df_viz$CODAMC1872_1997),
           n_sedes_1872 = 0L,
           n_pontas = n_p, n_entroncamentos = n_j, n_lcp_od = n_o)
  ))
}

# Adicionar resumo AMC 1920 e AMC 1872
for (tag in c("1920", "1950")) {
  d20_clean <- base_amc1920_painel_ne |> filter(.data[[paste0("is_any_rail_node_", tag)]] == 0L)
  audit_rows <- c(audit_rows, list(
    tibble(base = "AMC1920_NE", corte = tag, filtro = "Total vs sem nos ferroviarios",
           n_obs = nrow(d20_clean), n_clusters_amc72 = NA_integer_, n_sedes_1872 = NA_integer_,
           n_pontas = sum(base_amc1920_painel_ne[[paste0("is_ponta_", tag)]] == 1L),
           n_entroncamentos = sum(base_amc1920_painel_ne[[paste0("is_junction_", tag)]] == 1L),
           n_lcp_od = sum(base_amc1920_painel_ne[[paste0("is_lcp_od_", tag)]] == 1L))
  ))
}
audit_rows <- c(audit_rows, list(
  tibble(base = "AMC1872_NE", corte = "1872", filtro = "Total vs sem ferrovia pre-1873",
         n_obs = sum(base_amc1872_placebo_ne$had_rail_1872 == 0L),
         n_clusters_amc72 = nrow(base_amc1872_placebo_ne),
         n_sedes_1872 = nrow(base_amc1872_placebo_ne),
         n_pontas = NA_integer_, n_entroncamentos = NA_integer_, n_lcp_od = NA_integer_)
))

tab_auditoria <- bind_rows(audit_rows)
write_csv(tab_auditoria, file.path(out_res_dir, "01_auditoria_amostras_e_nos.csv"))

# 6.2 Matriz de correlacoes-chave
calc_cor_block <- function(df, vars, amostra_nome) {
  vars_ok <- vars[vars %in% names(df)]
  mat <- df[, vars_ok, drop = FALSE] |>
    mutate(across(everything(), ~ ifelse(is.finite(.x), .x, NA_real_)))
  cm <- cor(mat, use = "pairwise.complete.obs")
  as.data.frame(as.table(cm), stringsAsFactors = FALSE) |>
    rename(var1 = Var1, var2 = Var2, cor = Freq) |>
    filter(var1 < var2) |>
    mutate(amostra = amostra_nome, .before = 1)
}

vars_cor_m1 <- c(
  "dens_real_5km_1920", "dens_sint_5km_1920",
  "dens_real_5km_1950", "dens_sint_5km_1950",
  "tritimedensity", "centrality",
  "lcp1872_sem_trilho_1950_5km",
  "ln_pib_pc_2010", "ln_popden_2010", "log_lights_median"
)

cor_m1_total <- calc_cor_block(base_mun2010_ne, vars_cor_m1, "Mun2010_Total (N=1794)")
cor_m1_clean <- calc_cor_block(
  base_mun2010_ne |> filter(exclude_nodes_and_seats72_1950 == 0L),
  vars_cor_m1, "Mun2010_Limpa_1950 (sem sedes 1872 e nos)"
)
cor_amc72 <- calc_cor_block(
  base_amc1872_placebo_ne |> filter(had_rail_1872 == 0L),
  c("dens_real_post72_5km_1920", "dens_sint_post72_5km_1920",
    "dens_real_post72_5km_1950", "dens_sint_post72_5km_1950",
    "tritimedensity_w", "centrality_w", "log_popden72"),
  "AMC1872_sem_ferrovia_pre1873"
)

tab_cor <- bind_rows(cor_m1_total, cor_m1_clean, cor_amc72)
write_csv(tab_cor, file.path(out_res_dir, "02_matriz_correlacoes_chave.csv"))

# 6.3 Estatisticas descritivas na amostra limpa de 1950
df_desc <- base_mun2010_ne |> filter(exclude_nodes_and_seats72_1950 == 0L)
vars_desc <- c(
  "dens_real_5km_1920", "dens_sint_5km_1920",
  "dens_real_5km_1950", "dens_sint_5km_1950",
  "tritimedensity", "centrality", "lcp1872_sem_trilho_1950_5km",
  "semiarido_2022", "rug_median", "elev_median", "prec_median", "temp_median",
  "dist_to_river", "dist_to_coast", "area_mun_km2",
  "ln_pib_2010", "ln_pib_pc_2010", "ln_popden_2010", "log_lights_median", "tx_urb_2010", "adh_idhm_2010"
)
tab_desc <- map_dfr(vars_desc, function(v) {
  x <- df_desc[[v]]
  tibble(
    variavel = v,
    n_valido = sum(!is.na(x)),
    pct_nao_zero = 100 * mean(x != 0, na.rm = TRUE),
    media = mean(x, na.rm = TRUE),
    dp = sd(x, na.rm = TRUE),
    min = min(x, na.rm = TRUE),
    max = max(x, na.rm = TRUE)
  )
})
write_csv(tab_desc, file.path(out_res_dir, "03_estatisticas_descritivas_mun2010.csv"))

cat("\n=== RESUMO DA AUDITORIA (AMOSTRAS E NOS) ===\n")
print(as.data.frame(tab_auditoria))

cat("\n=== CORRELACOES PRINCIPAIS NA AMOSTRA LIMPA (SEM SEDES 1872 E NOS) ===\n")
print(as.data.frame(
  cor_m1_clean |>
    filter(var1 %in% c("dens_real_5km_1920", "dens_sint_5km_1920", "dens_real_5km_1950", "dens_sint_5km_1950") |
             var2 %in% c("tritimedensity", "centrality")) |>
    mutate(cor = round(cor, 4))
))

cat("\n=== MODULO 1 CONCLUIDO COM SUCESSO ===\n")
