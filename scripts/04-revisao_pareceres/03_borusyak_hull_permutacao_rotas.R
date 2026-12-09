# ==============================================================================
# MODULO 3 - SCRIPT 03: CENTRALIDADE FERROVIARIA 1,8% E RANDOMIZATION INFERENCE
# Borusyak & Hull (2023) - Recentered IV e Distribuicao de Rotas Contrafactuais
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(igraph)
  library(leastcostpath)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(fixest)
  library(ggplot2)
  library(patchwork)
})

set.seed(20261207L)
sf::sf_use_s2(FALSE)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

cat("=== INICIANDO MODULO 3 (03_borusyak_hull_permutacao_rotas.R) ===\n")

proc_dir <- "01-dados/processados/revisao_pareceres"
out_dir  <- "03-resultados/revisao_pareceres/modulo3"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cfg        <- readRDS(file.path(proc_dir, "config_revisao.rds"))
obg_dir    <- cfg$obg_dir
crs_metric <- 31984L
ne_codes   <- 21:29

b1 <- readRDS(file.path(proc_dir, "base_mun2010_ne.rds")) |>
  mutate(
    lat_z = as.numeric(scale(latitude)),
    lon_z = as.numeric(scale(longitude)),
    lat_z2 = lat_z^2,
    lon_z2 = lon_z^2,
    lat_lon_z = lat_z * lon_z
  )
g_mun <- readRDS(file.path(proc_dir, "geom_mun2010_ne_utm.rds"))
b3 <- readRDS(file.path(proc_dir, "base_amc1872_placebo_ne.rds")) |>
  mutate(
    lat_z = as.numeric(scale(latitude)),
    lon_z = as.numeric(scale(longitude)),
    lat_z2 = lat_z^2,
    lon_z2 = lon_z^2,
    lat_lon_z = lat_z * lon_z
  )

# ==============================================================================
# 1. SUPERFICIE DE CONDUTANCIA FERROVIARIA (1,8%) E GRAFO IGRAPH
# ==============================================================================
cat("\n1. Preparando superficie de condutancia ferroviaria (1,8%) e grafo global...\n")

cond_cache_file <- file.path(proc_dir, "cond_ferrovia_ne_810m.tif")

if (!file.exists(cond_cache_file)) {
  cat("   Agregando cost_raster_ferrovias_ne_1880_1920_90m.tif (fact = 9)...\n")
  r_cost <- terra::rast(cfg$cost_raster_path)
  cost_agg <- terra::aggregate(r_cost, fact = 9, fun = "mean", na.rm = TRUE)

  land_poly <- st_union(g_mun) |>
    st_buffer(dist = -2500) |>
    st_make_valid() |>
    st_transform(4326)

  cost_land <- terra::mask(cost_agg, terra::vect(land_poly))
  cond_land <- terra::ifel(!is.na(cost_land) & cost_land < 9999999, 1 / cost_land, 0)
  terra::writeRaster(cond_land, cond_cache_file, overwrite = TRUE,
                     wopt = list(gdal = c("COMPRESS=LZW")))
  cat("   ✓ Cache salvo em:", cond_cache_file, "\n")
} else {
  cat("   ✓ Lendo cache existente:", cond_cache_file, "\n")
  cond_land <- terra::rast(cond_cache_file)
}

cat("   Construindo grafo de condutancia (16 vizinhos)...\n")
cs <- leastcostpath::create_cs(cond_land, neighbours = 16)
cm_graph <- igraph::graph_from_adjacency_matrix(cs$conductanceMatrix, mode = "directed", weighted = TRUE)
igraph::E(cm_graph)$weight <- 1 / igraph::E(cm_graph)$weight

vals_cond <- terra::values(cond_land)[, 1]
pos_cells <- which(!is.na(vals_cond) & vals_cond > 0)
comp <- igraph::components(cm_graph, mode = "strong")
giant_id <- which.max(comp$csize)
valid_cells <- intersect(pos_cells, which(comp$membership == giant_id))

valid_xy_ll <- terra::xyFromCell(cond_land, valid_cells)
valid_pts_utm <- st_as_sf(as.data.frame(valid_xy_ll), coords = c("x", "y"), crs = 4326) |>
  st_transform(crs_metric)
valid_coords_utm <- st_coordinates(valid_pts_utm)

cat(sprintf("   Celulas no maior componente conexo: %d\n", length(valid_cells)))

snap_cell_seguro <- function(coords_utm_mat, max_snap_km = 25) {
  out <- integer(nrow(coords_utm_mat))
  for (i in seq_len(nrow(coords_utm_mat))) {
    dx <- valid_coords_utm[, 1] - coords_utm_mat[i, 1]
    dy <- valid_coords_utm[, 2] - coords_utm_mat[i, 2]
    d_km <- sqrt(dx * dx + dy * dy) / 1000
    j <- which.min(d_km)
    out[i] <- if (d_km[j] <= max_snap_km) valid_cells[j] else NA_integer_
  }
  out
}

# ==============================================================================
# 2. BIBLIOTECA DE ROTAS FERROVIARIAS CANDIDATAS (C_rail)
# ==============================================================================
cat("\n2. Construindo/carregando biblioteca de rotas candidatas (1,8%)...\n")

lcp_real <- st_read("05-geometrias/Rotas_LCP_OD_Real.gpkg", quiet = TRUE) |>
  st_transform(crs_metric) |>
  filter(!is.na(ano_inaug) & ano_inaug <= 1950)

coords_real_od <- lapply(seq_len(nrow(lcp_real)), function(i) {
  cc <- st_coordinates(st_geometry(lcp_real[i, ]))
  data.frame(
    rota_real_idx = i,
    id            = lcp_real$id[i],
    ano_inaug     = lcp_real$ano_inaug[i],
    ox            = cc[1, 1],
    oy            = cc[1, 2],
    dx            = cc[nrow(cc), 1],
    dy            = cc[nrow(cc), 2],
    dist_euclid_km = sqrt((cc[1, 1] - cc[nrow(cc), 1])^2 + (cc[1, 2] - cc[nrow(cc), 2])^2) / 1000
  )
})
df_real_od <- bind_rows(coords_real_od)
df_real_od$cell_orig     <- snap_cell_seguro(as.matrix(df_real_od[, c("ox", "oy")]), max_snap_km = 30)
df_real_od$cell_dest_obs <- snap_cell_seguro(as.matrix(df_real_od[, c("dx", "dy")]), max_snap_km = 30)

cat(sprintf("   Rotas reais <=1950 mapeadas no grafo: %d de %d\n",
            sum(!is.na(df_real_od$cell_orig) & !is.na(df_real_od$cell_dest_obs)), nrow(df_real_od)))

rotas_cache_file <- file.path(proc_dir, "rotas_candidatas_ferrovia_1p8.rds")

if (!file.exists(rotas_cache_file)) {
  seats_72_sf <- st_read(file.path(obg_dir, "data/shapes/mun2010/seats2010.shp"), quiet = TRUE) |>
    filter(code_mn %in% b1$code_muni[b1$hasSeat72_int == 1L]) |>
    st_transform(crs_metric)
  seats_coords <- st_coordinates(seats_72_sf)
  seats_cells  <- snap_cell_seguro(seats_coords, max_snap_km = 25)
  seats_ok     <- seats_cells[!is.na(seats_cells)]

  pool_dest_cells <- unique(c(seats_ok, na.omit(df_real_od$cell_dest_obs)))
  pool_dest_utm <- st_as_sf(as.data.frame(terra::xyFromCell(cond_land, pool_dest_cells)),
                            coords = c("x", "y"), crs = 4326) |>
    st_transform(crs_metric)
  pool_dest_coords <- st_coordinates(pool_dest_utm)

  orig_summary <- df_real_od |>
    filter(!is.na(cell_orig)) |>
    group_by(cell_orig) |>
    summarise(
      min_d = min(dist_euclid_km),
      max_d = max(dist_euclid_km),
      .groups = "drop"
    )

  cat(sprintf("   Calculando caminhos minimos LCP para %d origens historicas...\n", nrow(orig_summary)))
  cand_geoms <- list()
  cand_meta  <- list()
  crs_ll     <- terra::crs(cond_land)

  for (k in seq_len(nrow(orig_summary))) {
    oc <- orig_summary$cell_orig[k]
    o_xy_utm <- st_coordinates(
      st_as_sf(as.data.frame(terra::xyFromCell(cond_land, oc)), coords = c("x", "y"), crs = 4326) |>
        st_transform(crs_metric)
    )
    dists_km <- sqrt((pool_dest_coords[, 1] - o_xy_utm[1, 1])^2 +
                     (pool_dest_coords[, 2] - o_xy_utm[1, 2])^2) / 1000

    d_lo <- max(5, 0.45 * orig_summary$min_d[k] - 15)
    d_hi <- 1.55 * orig_summary$max_d[k] + 60
    idx_elig <- which(pool_dest_cells != oc & dists_km >= d_lo & dists_km <= d_hi)
    if (length(idx_elig) == 0) next

    dests_elig <- pool_dest_cells[idx_elig]
    dists_elig <- dists_km[idx_elig]

    sp <- igraph::shortest_paths(
      cm_graph, from = oc, to = dests_elig,
      weights = igraph::E(cm_graph)$weight, mode = "out", output = "vpath"
    )

    for (m in seq_along(sp$vpath)) {
      vp <- as.integer(sp$vpath[[m]])
      if (length(vp) < 2L) next
      xy <- terra::xyFromCell(cond_land, vp)
      cand_geoms[[length(cand_geoms) + 1L]] <- st_linestring(xy)
      cand_meta[[length(cand_meta) + 1L]] <- data.frame(
        cell_orig      = oc,
        cell_dest      = dests_elig[m],
        dist_euclid_km = dists_elig[m]
      )
    }
  }

  rotas_candidatas <- st_sf(
    bind_rows(cand_meta),
    geometry = st_sfc(cand_geoms, crs = crs_ll)
  ) |>
    st_transform(crs_metric)
  rotas_candidatas$cand_id     <- seq_len(nrow(rotas_candidatas))
  rotas_candidatas$len_rota_km <- as.numeric(st_length(rotas_candidatas)) / 1000

  saveRDS(rotas_candidatas, rotas_cache_file)
  cat(sprintf("   ✓ %d rotas candidatas salvas em %s\n", nrow(rotas_candidatas), rotas_cache_file))
} else {
  rotas_candidatas <- readRDS(rotas_cache_file)
  cat(sprintf("   ✓ %d rotas candidatas carregadas do cache.\n", nrow(rotas_candidatas)))
}

# Liberar grafo pesado da memoria
rm(cm_graph, cs, cond_land)
gc()

# ==============================================================================
# 3. GRADE UTM 1 KM E INCIDENCIA ESPARSA DE BUFFERS (5 KM E 10 KM)
# ==============================================================================
cat("\n3. Construindo grade UTM 1 km e matriz de incidencia de pixels...\n")

r_tmpl <- terra::rast(terra::vect(g_mun), res = 1000)
r_mun  <- terra::rasterize(terra::vect(g_mun), r_tmpl, field = "code_muni")
vals_mun <- terra::values(r_mun)[, 1]
active_pix <- which(!is.na(vals_mun))
n_active   <- length(active_pix)
mun_idx_of_pix <- match(vals_mun[active_pix], b1$code_muni)
n_pix_per_mun  <- tabulate(mun_idx_of_pix, nbins = nrow(b1))

stopifnot(length(unique(na.omit(vals_mun))) == 1794L, all(n_pix_per_mun > 0L))

r_id_active <- r_mun
terra::values(r_id_active) <- NA_integer_
r_id_active[active_pix] <- seq_len(n_active)

extrair_pix_lote <- function(lines_sf, dist_m, batch_size = 200L) {
  n_tot <- nrow(lines_sf)
  res_pix <- vector("list", n_tot)
  bufs <- st_buffer(lines_sf, dist = dist_m)
  batches <- split(seq_len(n_tot), ceiling(seq_len(n_tot) / batch_size))
  for (b_idx in batches) {
    ex <- terra::extract(r_id_active, terra::vect(bufs[b_idx, ]), ID = TRUE, cells = FALSE)
    ex <- ex[!is.na(ex[, 2]), , drop = FALSE]
    if (nrow(ex) > 0) {
      sp_list <- split(as.integer(ex[, 2]), ex[, 1])
      for (nm in names(sp_list)) {
        local_id <- as.integer(nm)
        res_pix[[b_idx[local_id]]] <- unique(sp_list[[nm]])
      }
    }
  }
  res_pix
}

cat("   Extraindo pixels 5 km e 10 km das rotas candidatas (1,8%)...\n")
pix_cand_5km  <- extrair_pix_lote(rotas_candidatas, 5000, batch_size = 200L)
pix_cand_10km <- extrair_pix_lote(rotas_candidatas, 10000, batch_size = 200L)

# Tambem carregar TRI_path_time NE (863 rotas) para Processo G2
tri_routes <- st_read(file.path(obg_dir, "data/shapes/TRI_shape/TRI_path_time.shp"), quiet = TRUE) |>
  st_transform(crs_metric) |>
  mutate(
    or_cdmn_num = as.integer(as.character(or_cdmn)),
    dst_cdm_num = as.integer(as.character(dst_cdm)),
    or_uf       = floor(or_cdmn_num / 1e5),
    dst_uf      = floor(dst_cdm_num / 1e5),
    uf_stratum  = ifelse(or_uf %in% ne_codes, or_uf, dst_uf),
    q_dist      = ntile(Geodesc, 4)
  ) |>
  filter(or_uf %in% ne_codes | dst_uf %in% ne_codes)

stopifnot(nrow(tri_routes) == 863L)
cat("   Extraindo pixels 5 km das 863 rotas de TRI_path_time (G2)...\n")
pix_tri_5km <- extrair_pix_lote(tri_routes, 5000, batch_size = 200L)

# ==============================================================================
# 4. SIMULACAO DE B = 1.000 MALHAS CONTRAFACTUAIS (G1 E G2)
# ==============================================================================
B <- 1000L

simular_G1 <- function(corte_ano) {
  sub_real <- df_real_od |> filter(ano_inaug <= corte_ano, !is.na(cell_orig))
  n_real <- nrow(sub_real)

  # Montar pool elegivel por rota real
  pools <- vector("list", n_real)
  for (m in seq_len(n_real)) {
    oc <- sub_real$cell_orig[m]
    lm <- sub_real$dist_euclid_km[m]
    cand_orig <- which(rotas_candidatas$cell_orig == oc)
    cand_band <- cand_orig[
      rotas_candidatas$dist_euclid_km[cand_orig] >= 0.65 * lm &
      rotas_candidatas$dist_euclid_km[cand_orig] <= 1.35 * lm
    ]
    if (length(cand_band) < 6L && length(cand_orig) > 0L) {
      ord <- order(abs(rotas_candidatas$dist_euclid_km[cand_orig] - lm))
      cand_band <- cand_orig[ord[seq_len(min(8L, length(cand_orig)))]]
    }
    pools[[m]] <- cand_band
  }

  n_sem_pool <- sum(lengths(pools) == 0L)
  cat(sprintf("   [G1 %d] Rotas reais: %d | Sem pool: %d | Mediana pool: %.0f\n",
              corte_ano, n_real, n_sem_pool, median(lengths(pools))))
  if (n_sem_pool > 0.15 * n_real) {
    stop("Mais de 15% das rotas reais ficaram sem pool valido em ", corte_ano)
  }

  valid_m <- which(lengths(pools) > 0L)
  orig_groups <- split(valid_m, sub_real$cell_orig[valid_m])

  Z5  <- matrix(0, nrow = nrow(b1), ncol = B)
  Z10 <- matrix(0, nrow = nrow(b1), ncol = B)

  for (b in seq_len(B)) {
    chosen <- integer(0)
    for (grp in orig_groups) {
      used_dest <- integer(0)
      for (m_idx in grp) {
        p_m <- pools[[m_idx]]
        avail <- setdiff(p_m, used_dest)
        if (length(avail) == 0L) avail <- p_m
        pick <- if (length(avail) == 1L) avail else sample(avail, 1L)
        chosen <- c(chosen, pick)
        used_dest <- c(used_dest, pick)
      }
    }

    hit5 <- logical(n_active)
    px5 <- unlist(pix_cand_5km[chosen], use.names = FALSE)
    if (length(px5) > 0L) hit5[px5] <- TRUE
    Z5[, b] <- tabulate(mun_idx_of_pix[hit5], nbins = nrow(b1)) / n_pix_per_mun

    hit10 <- logical(n_active)
    px10 <- unlist(pix_cand_10km[chosen], use.names = FALSE)
    if (length(px10) > 0L) hit10[px10] <- TRUE
    Z10[, b] <- tabulate(mun_idx_of_pix[hit10], nbins = nrow(b1)) / n_pix_per_mun
  }

  list(Z5 = Z5, Z10 = Z10)
}

simular_G2 <- function(corte_ano) {
  atend <- b1$code_muni[b1[[paste0("dens_real_5km_", corte_ano)]] > 0]
  is_conn <- (tri_routes$or_cdmn_num %in% atend) & (tri_routes$dst_cdm_num %in% atend)

  strata_all  <- split(seq_len(nrow(tri_routes)), paste0(tri_routes$uf_stratum, "_", tri_routes$q_dist))
  strata_conn <- table(paste0(tri_routes$uf_stratum[is_conn], "_", tri_routes$q_dist[is_conn]))

  cat(sprintf("   [G2 %d] Rotas TRI conectadas por ferrovia: %d de %d\n",
              corte_ano, sum(is_conn), nrow(tri_routes)))

  Z5 <- matrix(0, nrow = nrow(b1), ncol = B)
  for (b in seq_len(B)) {
    chosen <- integer(0)
    for (st_nm in names(strata_conn)) {
      k_need <- as.integer(strata_conn[[st_nm]])
      pool_st <- strata_all[[st_nm]]
      if (length(pool_st) >= k_need) {
        chosen <- c(chosen, sample(pool_st, k_need, replace = FALSE))
      } else {
        chosen <- c(chosen, sample(pool_st, k_need, replace = TRUE))
      }
    }
    hit5 <- logical(n_active)
    px5 <- unlist(pix_tri_5km[chosen], use.names = FALSE)
    if (length(px5) > 0L) hit5[px5] <- TRUE
    Z5[, b] <- tabulate(mun_idx_of_pix[hit5], nbins = nrow(b1)) / n_pix_per_mun
  }
  Z5
}

cat("\n4. Executando B = 1.000 simulacoes de malhas contrafactuais...\n")
sim_1920 <- simular_G1(1920L)
sim_1950 <- simular_G1(1950L)
sim_g2_1920 <- simular_G2(1920L)
sim_g2_1950 <- simular_G2(1950L)

mu_df <- tibble(
  code_muni          = b1$code_muni,
  mu_rail_5km_1920   = rowMeans(sim_1920$Z5),
  mu_rail_5km_1950   = rowMeans(sim_1950$Z5),
  mu_rail_10km_1920  = rowMeans(sim_1920$Z10),
  mu_rail_10km_1950  = rowMeans(sim_1950$Z10),
  mu_tri_g2_5km_1920 = rowMeans(sim_g2_1920),
  mu_tri_g2_5km_1950 = rowMeans(sim_g2_1950),
  z_rec_5km_1920     = b1$dens_sint_5km_1920  - rowMeans(sim_1920$Z5),
  z_rec_5km_1950     = b1$dens_sint_5km_1950  - rowMeans(sim_1950$Z5),
  z_rec_10km_1920    = b1$dens_sint_10km_1920 - rowMeans(sim_1920$Z10),
  z_rec_10km_1950    = b1$dens_sint_10km_1950 - rowMeans(sim_1950$Z10)
)
saveRDS(mu_df, file.path(proc_dir, "mu_rail_borusyak_hull_mun2010.rds"))
write_csv(mu_df, file.path(out_dir, "01_densidade_esperada_mu_rail.csv"))

b1 <- b1 |> left_join(mu_df, by = "code_muni")

# ==============================================================================
# 5. ESTIMACOES RECENTERED IV E CENTRALIDADE 1,8%
# ==============================================================================
cat("\n5. Estimando modelos com Centralidade 1,8% (mu_rail) e Recentered IV...\n")

ctrl_geo_mun <- paste(
  "log_rug_median", "log_elev_median", "log_prec_median", "log_temp_median",
  "log_area", "log_dist_to_river", "log_dist_to_coast",
  "lat_z", "lon_z", "lat_z2", "lon_z2", "lat_lon_z", "semiarido_2022",
  sep = " + "
)

outcomes_m3 <- c("ln_popden_2010", "ln_pib_2010", "ln_pib_pc_2010",
                 "log_lights_median", "ln_pibi_2010", "ln_pibse_2010")

extrair_vars <- function(rhs) trimws(unlist(strsplit(rhs, "\\+")))

filtrar_comum <- function(df, vars_req) {
  vars_req <- unique(vars_req[vars_req %in% names(df)])
  keep <- rep(TRUE, nrow(df))
  for (v in vars_req) {
    x <- df[[v]]
    keep <- keep & if (is.numeric(x)) is.finite(x) else !is.na(x)
  }
  df[keep, , drop = FALSE]
}

extrair_coef <- function(ct, cands) {
  for (nm in cands) {
    if (nm %in% rownames(ct)) return(list(est = ct[nm, 1], se = ct[nm, 2], t = ct[nm, 3], p = ct[nm, 4]))
  }
  list(est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_)
}

res_iv <- list()
for (yr in c(1920L, 1950L)) {
  df_clean <- b1 |> filter(.data[[paste0("exclude_nodes_and_seats72_", yr)]] == 0L)
  for (rk in c("5km", "10km")) {
    endo_v <- paste0("dens_real_", rk, "_", yr)
    inst_v <- paste0("dens_sint_", rk, "_", yr)
    mu_v   <- paste0("mu_rail_", rk, "_", yr)
    rec_v  <- paste0("z_rec_", rk, "_", yr)

    specs_bh <- list(
      list(nome = "BH1_Ctrl_MuRail",       inst = inst_v, rhs = paste(ctrl_geo_mun, mu_v, "tritimedensity", sep = " + ")),
      list(nome = "BH2_Ctrl_Ambos",        inst = inst_v, rhs = paste(ctrl_geo_mun, mu_v, "centrality", "tritimedensity", sep = " + ")),
      list(nome = "BH3_RecenteredIV_Puro", inst = rec_v,  rhs = paste(ctrl_geo_mun, "tritimedensity", sep = " + "))
    )

    for (sp in specs_bh) {
      for (outc in outcomes_m3) {
        vars_req <- c(outc, endo_v, sp$inst, "code_state", "CODAMC1872_1997", extrair_vars(sp$rhs))
        df_sub <- filtrar_comum(df_clean, vars_req)
        m_fs <- feols(as.formula(sprintf("%s ~ %s + %s | code_state", endo_v, sp$inst, sp$rhs)),
                      data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
        m_rf <- feols(as.formula(sprintf("%s ~ %s + %s | code_state", outc, sp$inst, sp$rhs)),
                      data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
        m_iv <- feols(as.formula(sprintf("%s ~ %s | code_state | %s ~ %s", outc, sp$rhs, endo_v, sp$inst)),
                      data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)

        c_fs <- extrair_coef(summary(m_fs)$coeftable, sp$inst)
        c_rf <- extrair_coef(summary(m_rf)$coeftable, sp$inst)
        c_iv <- extrair_coef(summary(m_iv)$coeftable, c(paste0("fit_", endo_v), endo_v))
        c_mu <- extrair_coef(summary(m_iv)$coeftable, mu_v)

        res_iv[[length(res_iv) + 1L]] <- tibble(
          ano_corte   = yr,
          raio        = rk,
          spec        = sp$nome,
          outcome     = outc,
          n_obs       = nobs(m_iv),
          n_clusters  = n_distinct(df_sub$CODAMC1872_1997),
          fs_coef     = c_fs$est,
          fs_fstat_kp = (c_fs$est / c_fs$se)^2,
          rf_coef     = c_rf$est,
          rf_se       = c_rf$se,
          rf_pval     = c_rf$p,
          iv_coef     = c_iv$est,
          iv_se       = c_iv$se,
          iv_pval     = c_iv$p,
          mu_iv_coef  = c_mu$est,
          mu_iv_se    = c_mu$se,
          mu_iv_pval  = c_mu$p
        )
      }
    }
  }
}

tab_iv <- bind_rows(res_iv)
write_csv(tab_iv, file.path(out_dir, "02_estimacoes_recentered_iv_mun2010.csv"))
cat("✓ Estimacoes Recentered IV salvas em 02_estimacoes_recentered_iv_mun2010.csv\n")

# ==============================================================================
# 6. RANDOMIZATION INFERENCE VETORIZADA VIA FWL (B = 1.000 REALIZACOES)
# ==============================================================================
cat("\n6. Rodando Randomization Inference (FWL vetorizado, B=1.000)...\n")

rodar_ri_fwl <- function(df_clean, idx_clean, Z_sim_full, inst_col, mu_col, outcome_var,
                         processo_nome, yr, rk, validar_feols = FALSE) {
  rhs <- paste(ctrl_geo_mun, mu_col, "centrality", "tritimedensity", sep = " + ")
  vars_req <- c(outcome_var, inst_col, "code_state", "CODAMC1872_1997", extrair_vars(rhs))

  keep <- rep(TRUE, nrow(df_clean))
  for (v in unique(vars_req)) {
    x <- df_clean[[v]]
    keep <- keep & if (is.numeric(x)) is.finite(x) else !is.na(x)
  }

  df_sub  <- df_clean[keep, , drop = FALSE]
  idx_sub <- idx_clean[keep]
  Z_sim   <- Z_sim_full[idx_sub, , drop = FALSE]

  W <- model.matrix(as.formula(paste("~", rhs, "+ factor(code_state)")), data = df_sub)
  qr_W <- qr(W)
  y_t  <- qr.resid(qr_W, df_sub[[outcome_var]])
  z_obs_t <- qr.resid(qr_W, df_sub[[inst_col]])
  Z_sim_t <- qr.resid(qr_W, Z_sim)

  cl <- factor(df_sub$CODAMC1872_1997)
  G <- nlevels(cl)
  N <- nrow(df_sub)
  K <- qr_W$rank + 1L
  adj_dof <- (G / (G - 1)) * ((N - 1) / (N - K))

  # Observado
  szz_obs   <- sum(z_obs_t^2)
  gamma_obs <- sum(z_obs_t * y_t) / szz_obs
  e_obs     <- y_t - gamma_obs * z_obs_t
  sc_obs    <- rowsum(z_obs_t * e_obs, cl, reorder = FALSE)
  se_obs    <- sqrt(adj_dof * sum(sc_obs^2)) / szz_obs
  t_obs     <- gamma_obs / se_obs

  if (validar_feols) {
    m_ref <- feols(as.formula(sprintf("%s ~ %s + %s | code_state", outcome_var, inst_col, rhs)),
                   data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
    ct_ref <- summary(m_ref)$coeftable
    stopifnot(
      abs(gamma_obs - ct_ref[inst_col, 1]) < 1e-8,
      abs(t_obs - ct_ref[inst_col, 3]) / abs(ct_ref[inst_col, 3]) < 1e-3
    )
    cat(sprintf("   ✓ Validacao FWL vs feols OK (%s %d %s): diff_coef=%.2e, rel_diff_t=%.2e\n",
                outcome_var, yr, rk, abs(gamma_obs - ct_ref[inst_col, 1]),
                abs(t_obs - ct_ref[inst_col, 3]) / abs(ct_ref[inst_col, 3])))
  }

  # 1000 simulacoes vetorizadas
  szz_sim   <- colSums(Z_sim_t^2)
  gamma_sim <- as.numeric(crossprod(Z_sim_t, y_t)) / szz_sim
  E_sim     <- matrix(y_t, nrow = N, ncol = B) - sweep(Z_sim_t, 2, gamma_sim, `*`)
  ZE_sim    <- Z_sim_t * E_sim
  SC_sim    <- rowsum(ZE_sim, cl, reorder = FALSE)
  se_sim    <- sqrt(adj_dof * colSums(SC_sim^2)) / szz_sim
  t_sim     <- gamma_sim / se_sim

  valid_sim <- is.finite(gamma_sim) & is.finite(t_sim)
  gamma_sim <- gamma_sim[valid_sim]
  t_sim     <- t_sim[valid_sim]
  B_eff     <- length(gamma_sim)

  mu_g <- mean(gamma_sim)
  res_row <- tibble(
    processo            = processo_nome,
    ano_corte           = yr,
    raio                = rk,
    outcome             = outcome_var,
    n_obs               = N,
    n_clusters          = G,
    B_efetivo           = B_eff,
    gamma_obs           = gamma_obs,
    se_obs              = se_obs,
    t_obs               = t_obs,
    media_sim           = mu_g,
    dp_sim              = sd(gamma_sim),
    q025_sim            = as.numeric(quantile(gamma_sim, 0.025)),
    q975_sim            = as.numeric(quantile(gamma_sim, 0.975)),
    pct_rank_obs        = 100 * mean(gamma_sim <= gamma_obs),
    p_ri_right          = (1 + sum(gamma_sim >= gamma_obs)) / (B_eff + 1),
    p_ri_twosided_coef  = (1 + sum(abs(gamma_sim - mu_g) >= abs(gamma_obs - mu_g))) / (B_eff + 1),
    p_ri_twosided_tstat = (1 + sum(abs(t_sim) >= abs(t_obs))) / (B_eff + 1)
  )

  list(res = res_row, gamma_sim = gamma_sim, t_sim = t_sim, gamma_obs = gamma_obs, t_obs = t_obs)
}

ri_rows <- list()
ri_dists <- list()
idx_b1_all <- seq_len(nrow(b1))

combos_ri <- list(
  list(proc = "G1_Ferrovia_1p8", yr = 1920L, rk = "5km",  Z = sim_1920$Z5,  mu = "mu_rail_5km_1920"),
  list(proc = "G1_Ferrovia_1p8", yr = 1920L, rk = "10km", Z = sim_1920$Z10, mu = "mu_rail_10km_1920"),
  list(proc = "G1_Ferrovia_1p8", yr = 1950L, rk = "5km",  Z = sim_1950$Z5,  mu = "mu_rail_5km_1950"),
  list(proc = "G1_Ferrovia_1p8", yr = 1950L, rk = "10km", Z = sim_1950$Z10, mu = "mu_rail_10km_1950"),
  list(proc = "G2_Grafo1872",    yr = 1920L, rk = "5km",  Z = sim_g2_1920,  mu = "mu_tri_g2_5km_1920"),
  list(proc = "G2_Grafo1872",    yr = 1950L, rk = "5km",  Z = sim_g2_1950,  mu = "mu_tri_g2_5km_1950")
)

primeira_valid <- TRUE
for (cb in combos_ri) {
  keep_clean <- b1[[paste0("exclude_nodes_and_seats72_", cb$yr)]] == 0L
  df_c  <- b1[keep_clean, , drop = FALSE]
  idx_c <- idx_b1_all[keep_clean]
  inst_v <- paste0("dens_sint_", cb$rk, "_", cb$yr)

  for (outc in outcomes_m3) {
    out_ri <- rodar_ri_fwl(
      df_c, idx_c, cb$Z, inst_v, cb$mu, outc,
      cb$proc, cb$yr, cb$rk, validar_feols = primeira_valid
    )
    primeira_valid <- FALSE
    key <- paste(cb$proc, cb$yr, cb$rk, outc, sep = "_")
    ri_rows[[key]]  <- out_ri$res
    ri_dists[[key]] <- list(
      gamma_sim = out_ri$gamma_sim, t_sim = out_ri$t_sim,
      gamma_obs = out_ri$gamma_obs, t_obs = out_ri$t_obs,
      meta = out_ri$res
    )
  }
}

tab_ri <- bind_rows(ri_rows)
write_csv(tab_ri, file.path(out_dir, "03_randomization_inference_resumo.csv"))
saveRDS(ri_dists, file.path(out_dir, "ri_distribuicoes_completas.rds"))
cat("✓ Randomization Inference salva em 03_randomization_inference_resumo.csv\n")

# ==============================================================================
# 7. RECHECAGEM DO PLACEBO DE 1872 COM MU_RAIL
# ==============================================================================
cat("\n7. Rechecando placebo temporal de 1872 com mu_rail (1,8%)...\n")

agg_mu_72 <- b1 |>
  group_by(CODAMC1872_1997) |>
  summarise(
    mu_rail_1920_w = weighted.mean(mu_rail_5km_1920, w = area_mun_km2, na.rm = TRUE),
    mu_rail_1950_w = weighted.mean(mu_rail_5km_1950, w = area_mun_km2, na.rm = TRUE),
    .groups = "drop"
  )

b3_mu <- b3 |>
  left_join(agg_mu_72, by = "CODAMC1872_1997") |>
  filter(had_rail_1872 == 0L, is.finite(log_popden72))

ctrl_geo_72 <- paste(
  "log_rug_median", "log_elev_median", "log_prec_median", "log_temp_median",
  "log_area", "log_dist_to_river", "log_dist_to_coast",
  "lat_z", "lon_z", "lat_z2", "lon_z2", "lat_lon_z",
  sep = " + "
)

res_p72 <- list()
for (yr in c(1920L, 1950L)) {
  endo_v <- paste0("dens_real_post72_5km_", yr)
  inst_v <- paste0("dens_sint_post72_5km_", yr)
  mu_w   <- paste0("mu_rail_", yr, "_w")

  specs72 <- list(
    list(nome = "P72_Geo_MuRail",          rhs = paste(ctrl_geo_72, mu_w, sep = " + ")),
    list(nome = "P72_Geo_MuRail_Cent_Mule",rhs = paste(ctrl_geo_72, mu_w, "centrality_w", "tritimedensity_w", sep = " + "))
  )
  for (sp in specs72) {
    df_s <- filtrar_comum(b3_mu, c("log_popden72", endo_v, inst_v, "code_state", "latitude", "longitude", extrair_vars(sp$rhs)))
    m_fs <- feols(as.formula(sprintf("%s ~ %s + %s | code_state", endo_v, inst_v, sp$rhs)), data = df_s, warn = FALSE, notes = FALSE)
    m_rf <- feols(as.formula(sprintf("log_popden72 ~ %s + %s | code_state", inst_v, sp$rhs)), data = df_s, warn = FALSE, notes = FALSE)
    m_iv <- feols(as.formula(sprintf("log_popden72 ~ %s | code_state | %s ~ %s", sp$rhs, endo_v, inst_v)), data = df_s, warn = FALSE, notes = FALSE)

    c_fs_c <- extrair_coef(summary(m_fs, vcov = vcov_conley(m_fs, lat = "latitude", lon = "longitude", cutoff = 150))$coeftable, inst_v)
    c_rf_h <- extrair_coef(summary(m_rf, se = "hetero")$coeftable, inst_v)
    c_rf_c <- extrair_coef(summary(m_rf, vcov = vcov_conley(m_rf, lat = "latitude", lon = "longitude", cutoff = 150))$coeftable, inst_v)
    c_iv_h <- extrair_coef(summary(m_iv, se = "hetero")$coeftable, c(paste0("fit_", endo_v), endo_v))
    c_iv_c <- extrair_coef(summary(m_iv, vcov = vcov_conley(m_iv, lat = "latitude", lon = "longitude", cutoff = 150))$coeftable, c(paste0("fit_", endo_v), endo_v))

    res_p72[[length(res_p72) + 1L]] <- tibble(
      ano_corte        = yr,
      spec             = sp$nome,
      n_obs            = nobs(m_iv),
      fs_f_conley150   = (c_fs_c$est / c_fs_c$se)^2,
      rf_coef          = c_rf_h$est,
      rf_se_hetero     = c_rf_h$se,
      rf_pval_hetero   = c_rf_h$p,
      rf_se_conley150  = c_rf_c$se,
      rf_pval_conley150= c_rf_c$p,
      iv_coef          = c_iv_h$est,
      iv_se_hetero     = c_iv_h$se,
      iv_pval_hetero   = c_iv_h$p,
      iv_se_conley150  = c_iv_c$se,
      iv_pval_conley150= c_iv_c$p
    )
  }
}

tab_p72 <- bind_rows(res_p72)
write_csv(tab_p72, file.path(out_dir, "04_placebo_1872_com_mu_rail.csv"))
cat("✓ Placebo 1872 com mu_rail salvo em 04_placebo_1872_com_mu_rail.csv\n")

# ==============================================================================
# 8. FIGURAS DO MODULO 3
# ==============================================================================
cat("\n8. Gerando figuras de Randomization Inference e mapa de mu_rail...\n")

plot_ri_painel <- function(ano_alvo, out_file) {
  sub_dists <- ri_dists[grepl(paste0("^G1_Ferrovia_1p8_", ano_alvo, "_"), names(ri_dists))]
  df_plot <- bind_rows(lapply(sub_dists, function(d) {
    m <- d$meta
    tibble(
      outcome    = m$outcome,
      raio       = m$raio,
      gamma_sim  = d$gamma_sim,
      gamma_obs  = m$gamma_obs,
      q025       = m$q025_sim,
      q975       = m$q975_sim,
      pct_rank   = m$pct_rank_obs,
      p_ri_t     = m$p_ri_twosided_tstat
    )
  })) |>
    mutate(
      outcome_lbl = factor(outcome,
        levels = c("ln_popden_2010", "ln_pib_2010", "ln_pib_pc_2010",
                   "log_lights_median", "ln_pibi_2010", "ln_pibse_2010"),
        labels = c("Log Dens. Pop. (2010)", "Log PIB (2010)", "Log PIB per capita (2010)",
                   "Log Luzes Noturnas", "Log VAB Industria (2010)", "Log VAB Servicos (2010)")
      ),
      raio_lbl = factor(raio, levels = c("5km", "10km"), labels = c("Buffer 5 km", "Buffer 10 km"))
    )

  ann_df <- df_plot |>
    group_by(outcome_lbl, raio_lbl) |>
    summarise(
      gamma_obs = first(gamma_obs),
      q025      = first(q025),
      q975      = first(q975),
      pct_rank  = first(pct_rank),
      p_ri_t    = first(p_ri_t),
      .groups   = "drop"
    ) |>
    mutate(
      label_txt = sprintf("Obs = %.3f\nPct = %.1f%% | p(RI-t) = %.3f", gamma_obs, pct_rank, p_ri_t)
    )

  p <- ggplot(df_plot, aes(x = gamma_sim)) +
    geom_rect(data = ann_df, aes(xmin = q025, xmax = q975, ymin = 0, ymax = Inf),
              inherit.aes = FALSE, fill = "#d6eaf8", alpha = 0.55) +
    geom_histogram(aes(y = after_stat(density)), bins = 35, fill = "#5d6d7e", color = "white", alpha = 0.78) +
    geom_vline(xintercept = 0, linetype = "dotted", color = "grey30", linewidth = 0.5) +
    geom_vline(data = ann_df, aes(xintercept = gamma_obs), color = "#c0392b", linewidth = 0.9) +
    geom_label(data = ann_df, aes(x = -Inf, y = Inf, label = label_txt),
               hjust = -0.04, vjust = 1.12, size = 2.5, fill = alpha("white", 0.85), label.size = 0.2) +
    facet_grid(outcome_lbl ~ raio_lbl, scales = "free") +
    labs(
      title = sprintf("Randomization Inference (Borusyak & Hull, 2023) — Corte %d (1.000 Malhas Contrafactuais 1,8%%)", ano_alvo),
      subtitle = "Distribuicao dos efeitos de forma reduzida contrafactuais (cinza), faixa 2,5%-97,5% (azul) e efeito observado real (linha vermelha)",
      x = "Coeficiente de Forma Reduzida Contrafactual vs. Observado",
      y = "Densidade"
    ) +
    theme_minimal(base_size = 9.5) +
    theme(
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )

  ggsave(out_file, p, width = 10.5, height = 12.5, dpi = 300, bg = "white")
}

plot_ri_painel(1950L, file.path(out_dir, "fig_mod3_distribuicao_rotas_1950.png"))
plot_ri_painel(1920L, file.path(out_dir, "fig_mod3_distribuicao_rotas_1920.png"))

# Figura 3: Mapa das rotas candidatas + mu_rail_5km_1950
g_mun_map <- g_mun |>
  left_join(mu_df |> select(code_muni, mu_rail_5km_1950), by = "code_muni")

set.seed(123)
sample_cand <- rotas_candidatas[sample(seq_len(nrow(rotas_candidatas)), min(250L, nrow(rotas_candidatas))), ]
lcp_1950 <- lcp_real |> filter(ano_inaug <= 1950)

p_map1 <- ggplot() +
  geom_sf(data = g_mun_map, fill = "grey96", color = "grey85", linewidth = 0.1) +
  geom_sf(data = sample_cand, color = "#5499c7", alpha = 0.25, linewidth = 0.25) +
  geom_sf(data = lcp_1950, color = "#c0392b", linewidth = 0.55) +
  labs(title = "A. Amostra de Rotas Candidatas (1,8%) vs. LCP 1950",
       subtitle = sprintf("Azul: 250 de %d rotas candidatas | Vermelho: 105 rotas LCP reais", nrow(rotas_candidatas))) +
  theme_void(base_size = 9.5)

p_map2 <- ggplot() +
  geom_sf(data = g_mun_map, aes(fill = mu_rail_5km_1950), color = NA) +
  scale_fill_viridis_c(option = "magma", direction = -1, name = expression(mu[i]^rail)) +
  labs(title = "B. Densidade Esperada Ferroviaria (Borusyak & Hull, 1950)",
       subtitle = "Exposicao media esperada (5 km) em 1.000 malhas contrafactuais 1,8%") +
  theme_void(base_size = 9.5) +
  theme(legend.position = "right")

p_mapa <- p_map1 + p_map2
ggsave(file.path(out_dir, "fig_mod3_mapa_mu_rail_1950.png"), p_mapa, width = 11.5, height = 5.5, dpi = 300, bg = "white")

cat("\n=== RESUMO NO CONSOLE: RANDOMIZATION INFERENCE (G1 1,8% - 1950 e 1920) ===\n")
print(as.data.frame(
  tab_ri |>
    filter(processo == "G1_Ferrovia_1p8") |>
    select(ano_corte, raio, outcome, gamma_obs, t_obs, media_sim, pct_rank_obs, p_ri_twosided_coef, p_ri_twosided_tstat) |>
    mutate(across(where(is.numeric), ~ round(.x, 4)))
))

cat("\n=== RESUMO NO CONSOLE: RECENTERED IV (BH1 vs BH2 vs BH3, 1950) ===\n")
print(as.data.frame(
  tab_iv |>
    filter(ano_corte == 1950) |>
    select(raio, spec, outcome, fs_fstat_kp, rf_coef, rf_pval, iv_coef, iv_pval) |>
    mutate(across(where(is.numeric), ~ round(.x, 4)))
))

cat("\n=== MODULO 3 CONCLUIDO ===\n")
