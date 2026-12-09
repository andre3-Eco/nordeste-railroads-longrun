# ==============================================================================
# MODULO 4 - SCRIPT 04: INFERENCIA ESPACIAL MODERNA (IMPLEMENTACAO EXATA)
# - Pilar 1: Cluster AMC 1872 + Cameron & Miller (2026) G* + Wild Cluster Bootstrap + Anderson-Rubin
# - Pilar 2: Conley Spatial HAC (100, 150, 250 km) via fixest
# - Pilar 3: Muller & Watson (2022, 2023) SCPC (RF, 2SLS linearizado, AR-SCPC)
# - Pilar 4: Diagnostico de persistencia espacial (Moran I, R2 baixa freq., variograma Matern)
# - Pilar 5: Conley & Kelly (2025) Thin-Plate Splines (GAM), B-Splines 2D + PCA BIC, BCH & IM (K=9,16)
# - Pilar 6: Calibracao de falsos positivos sob ruido espacial Matern (emp. + stress 250 km)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(fixest)
  library(mgcv)
  library(splines)
  library(geodist)
  library(spdep)
  library(ggplot2)
  library(patchwork)
})

set.seed(20261208L)
sf::sf_use_s2(FALSE)

setwd("C:/Users/André Elias/Documents/Pesquisa (Ferrovias)")

proc_dir <- "01-dados/processados/revisao_pareceres"
out_dir  <- "03-resultados/revisao_pareceres/modulo4"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("=== INICIANDO MODULO 4 (04_inferencia_espacial_moderna.R) ===\n")
t_start <- proc.time()

# ------------------------------------------------------------------------------
# 1. CARREGAR BASES E PREPARAR VARIAVEIS IDENTICAS AOS MODULOS 2 E 3
# ------------------------------------------------------------------------------
b1 <- readRDS(file.path(proc_dir, "base_mun2010_ne.rds"))
mu <- readRDS(file.path(proc_dir, "mu_rail_borusyak_hull_mun2010.rds"))

b1 <- b1 |>
  left_join(mu, by = "code_muni") |>
  mutate(
    lat_z     = as.numeric(scale(latitude)),
    lon_z     = as.numeric(scale(longitude)),
    lat_z2    = lat_z^2,
    lon_z2    = lon_z^2,
    lat_lon_z = lat_z * lon_z
  )

# Coordenadas metricas UTM 24S em km para macro-clusters contiguos (BCH / IM)
pts_utm <- st_as_sf(b1 |> select(code_muni, longitude, latitude),
                    coords = c("longitude", "latitude"), crs = 4326) |>
  st_transform(31984L)
xy_km <- st_coordinates(pts_utm) / 1000
b1$utm_x_km <- xy_km[, 1]
b1$utm_y_km <- xy_km[, 2]

ctrl_geo_mun <- paste(
  "log_rug_median", "log_elev_median", "log_prec_median", "log_temp_median",
  "log_area", "log_dist_to_river", "log_dist_to_coast",
  "lat_z", "lon_z", "lat_z2", "lon_z2", "lat_lon_z", "semiarido_2022",
  sep = " + "
)

ctrl_nongeo_mun <- paste(
  "log_rug_median", "log_elev_median", "log_prec_median", "log_temp_median",
  "log_area", "log_dist_to_river", "log_dist_to_coast", "semiarido_2022",
  sep = " + "
)

outcomes_m4 <- c(
  "ln_popden_2010", "ln_pib_2010", "ln_pib_pc_2010",
  "log_lights_median", "ln_pibi_2010", "ln_pibse_2010"
)

outcome_labels <- c(
  ln_popden_2010    = "Dens. Pop.\n(2010)",
  ln_pib_2010       = "PIB Total\n(2010)",
  ln_pib_pc_2010    = "PIB p.c.\n(2010)",
  log_lights_median = "Luzes Not.\n(2013)",
  ln_pibi_2010      = "VAB Ind.\n(2010)",
  ln_pibse_2010     = "VAB Serv.\n(2010)"
)

configs_m4 <- list(
  list(ano = 1950L, raio = "10km", spec = "BH2",
       rhs = function(yr, rk) paste(ctrl_geo_mun, paste0("mu_rail_", rk, "_", yr), "centrality", "tritimedensity", sep = " + ")),
  list(ano = 1950L, raio = "5km",  spec = "BH2",
       rhs = function(yr, rk) paste(ctrl_geo_mun, paste0("mu_rail_", rk, "_", yr), "centrality", "tritimedensity", sep = " + ")),
  list(ano = 1920L, raio = "10km", spec = "BH2",
       rhs = function(yr, rk) paste(ctrl_geo_mun, paste0("mu_rail_", rk, "_", yr), "centrality", "tritimedensity", sep = " + ")),
  list(ano = 1950L, raio = "10km", spec = "S6",
       rhs = function(yr, rk) paste(ctrl_geo_mun, "centrality", "tritimedensity", sep = " + ")),
  list(ano = 1950L, raio = "5km",  spec = "S6",
       rhs = function(yr, rk) paste(ctrl_geo_mun, "centrality", "tritimedensity", sep = " + "))
)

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
    if (nm %in% rownames(ct)) {
      return(list(est = unname(ct[nm, 1]), se = unname(ct[nm, 2]),
                  t = unname(ct[nm, 3]), p = unname(ct[nm, 4])))
    }
  }
  list(est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_)
}

# ------------------------------------------------------------------------------
# 2. FUNCOES AUXILIARES: CAMERON-MILLER G*, WCB, ANDERSON-RUBIN, BCH/IM, SCPC
# ------------------------------------------------------------------------------

# 2A. Numero efetivo de clusters G* (Carter, Schnepel & Steigerwald 2017; Cameron & Miller 2026)
calc_g_eff <- function(z_tilde, cl_idx, rho = 0.5) {
  G <- max(cl_idx)
  z2_g   <- as.numeric(rowsum(z_tilde^2, cl_idx, reorder = TRUE))
  zsum_g <- as.numeric(rowsum(z_tilde, cl_idx, reorder = TRUE))
  gamma_g <- (1 - rho) * z2_g + rho * (zsum_g^2)
  gamma_bar <- mean(gamma_g)
  Gamma <- mean((gamma_g / gamma_bar - 1)^2)
  G / (1 + Gamma)
}

# 2B. Wild Cluster Bootstrap (Rademacher null-imposed WCR via FWL)
# Retorna p-valor bicaudal para H0: beta = 0 na forma reduzida (ou AR beta0=0)
calc_wcb_rf <- function(y_tilde, z_tilde, W_qr, cl_idx, df_adj_cr1, B = 1999L, seed_val = 20261208L) {
  set.seed(seed_val)
  G <- max(cl_idx)
  N <- length(y_tilde)
  zz <- sum(z_tilde^2)

  # Estatistica t observada (CR1 identica ao fixest cluster)
  b_obs <- sum(z_tilde * y_tilde) / zz
  e_obs <- y_tilde - b_obs * z_tilde
  s_g_obs <- as.numeric(rowsum(z_tilde * e_obs, cl_idx, reorder = TRUE))
  se_obs  <- sqrt(df_adj_cr1 * sum(s_g_obs^2)) / zz
  t_obs   <- abs(b_obs / se_obs)

  # Matriz de pesos Rademacher (G x B)
  W_rad <- matrix(sample(c(-1, 1), size = G * B, replace = TRUE), nrow = G, ncol = B)
  # Sob H0: e_tilde = y_tilde; bootstrap Y* = W*gamma0 + w_g * y_tilde
  # FWL garante M_W(Y*) = M_W(w_g * y_tilde) = w_g * y_tilde - W(W'W)^-1 W'(w_g * y_tilde)
  Y_star_raw <- W_rad[cl_idx, , drop = FALSE] * y_tilde
  # Como z_tilde ja e ortogonal a W (z_tilde' W = 0), z_tilde' M_W(Y*) == z_tilde' Y* !
  num_vec <- as.numeric(crossprod(z_tilde, Y_star_raw))
  b_star  <- num_vec / zz

  # Para obter e_star = M_W(Y*) - z_tilde * b_star precisamos projetar apenas a parte (N x B)
  # Usando qr.resid(W_qr, Y_star_raw) (eficiente em BLAS para N~1430, p~22, B=1999)
  Y_star_tilde <- qr.resid(W_qr, Y_star_raw)
  E_star <- Y_star_tilde - outer(z_tilde, b_star)
  ZE_star <- E_star * z_tilde
  S_g_star <- rowsum(ZE_star, cl_idx, reorder = TRUE)
  se_star  <- sqrt(df_adj_cr1 * colSums(S_g_star^2)) / zz
  t_star   <- abs(b_star / se_star)

  mean(c(TRUE, t_star >= t_obs)) # +1 rule conservadora (Davidson & MacKinnon) ou mean(t_star >= t_obs)
}

# 2C. Solucionador exato de inequacao quadratica a*x^2 + b*x + c <= 0
resolver_quadratica_ic <- function(a, b, c) {
  disc <- b^2 - 4 * a * c
  if (abs(a) < 1e-14) {
    if (abs(b) < 1e-14) {
      if (c <= 0) return(list(tipo = "ilimitado", lo = -Inf, hi = Inf))
      return(list(tipo = "vazio", lo = NA_real_, hi = NA_real_))
    }
    x0 <- -c / b
    if (b > 0) return(list(tipo = "semi_inf", lo = -Inf, hi = x0))
    return(list(tipo = "semi_inf", lo = x0, hi = Inf))
  }
  if (a > 0) {
    if (disc < 0) return(list(tipo = "vazio", lo = NA_real_, hi = NA_real_))
    r1 <- (-b - sqrt(disc)) / (2 * a)
    r2 <- (-b + sqrt(disc)) / (2 * a)
    return(list(tipo = "fechado", lo = min(r1, r2), hi = max(r1, r2)))
  } else {
    # a < 0: parabola concava para baixo
    if (disc <= 0) return(list(tipo = "ilimitado", lo = -Inf, hi = Inf))
    r1 <- (-b - sqrt(disc)) / (2 * a)
    r2 <- (-b + sqrt(disc)) / (2 * a)
    return(list(tipo = "disjunto", lo = min(r1, r2), hi = max(r1, r2)))
  }
}

# 2D. Anderson-Rubin Clusterizado (forma fechada exata Fieller/AR)
calc_ar_cluster <- function(y_tilde, d_tilde, z_tilde, cl_idx, df_adj_cr1) {
  G <- max(cl_idx)
  A_g <- as.numeric(rowsum(z_tilde * y_tilde, cl_idx, reorder = TRUE))
  B_g <- as.numeric(rowsum(z_tilde * d_tilde, cl_idx, reorder = TRUE))
  SA  <- sum(A_g)
  SB  <- sum(B_g)

  # Teste em beta0 = 0
  t_ar0 <- abs(SA) / sqrt(df_adj_cr1 * sum(A_g^2))
  p_ar0 <- 2 * pt(-t_ar0, df = G - 1)

  # Conjunto de confianca 95%: (SA - beta*SB)^2 <= crit2 * df_adj * sum((A_g - beta*B_g)^2)
  crit2 <- qt(0.975, df = G - 1)^2
  a_q <- SB^2 - crit2 * df_adj_cr1 * sum(B_g^2)
  b_q <- -2 * SA * SB + 2 * crit2 * df_adj_cr1 * sum(A_g * B_g)
  c_q <- SA^2 - crit2 * df_adj_cr1 * sum(A_g^2)

  sol <- resolver_quadratica_ic(a_q, b_q, c_q)
  list(p0 = p_ar0, tipo = sol$tipo, lo = sol$lo, hi = sol$hi)
}

# 2E. Construtor e calibrador exato SCPC (Muller & Watson 2022, Econometrica; 2023, QE)
construir_scpc_estrutura <- function(lon_vec, lat_vec, rho_bars = c(0.03, 0.05),
                                     q_grid = 4:20, n_sim_cv = 40000L, seed_val = 20261208L) {
  N <- length(lon_vec)
  cat(sprintf("   [SCPC] Calculando matriz geodesica %dx%d e calibrando cv (R=%d)...\n", N, N, n_sim_cv))
  coords <- cbind(lon = lon_vec, lat = lat_vec)
  D_km <- geodist::geodist(coords, measure = "geodesic") / 1000
  diag(D_km) <- 0

  # Funcao media de correlacao fora da diagonal para exp(-c * D)
  mask_off <- row(D_km) != col(D_km)
  avg_corr <- function(c_val) mean(exp(-c_val * D_km[mask_off]))

  set.seed(seed_val)
  q_max <- max(q_grid)
  Z_std <- matrix(rnorm((q_max + 1L) * n_sim_cv), nrow = q_max + 1L, ncol = n_sim_cv)

  out_by_rho <- list()
  for (rb in rho_bars) {
    # 1. Resolver c_{rho_bar}
    c_bar <- uniroot(function(cc) avg_corr(cc) - rb, interval = c(1e-6, 1.0), tol = 1e-8)$root
    Sigma0 <- exp(-c_bar * D_km)
    # Centralizar M * Sigma0 * M onde M = I - 11'/N
    rs <- rowMeans(Sigma0)
    M_Sigma0_M <- Sigma0 - outer(rs, rep(1, N)) - outer(rep(1, N), rs) + mean(Sigma0)
    M_Sigma0_M <- 0.5 * (M_Sigma0_M + t(M_Sigma0_M))

    eig <- eigen(M_Sigma0_M, symmetric = TRUE)
    # Garantir ortogonalidade estrita com vetor de uns
    U_all <- eig$vectors[, 1:q_max, drop = FALSE]
    ones_norm <- rep(1 / sqrt(N), N)
    # Re-ortogonalizar Gram-Schmidt contra ones_norm por seguranca numerica
    for (j in seq_len(q_max)) {
      v <- U_all[, j] - sum(ones_norm * U_all[, j]) * ones_norm
      if (j > 1L) {
        for (k in seq_len(j - 1L)) {
          v <- v - sum(U_all[, k] * v) * U_all[, k]
        }
      }
      U_all[, j] <- v / sqrt(sum(v^2))
    }

    # Grade de c >= c_bar (cobrindo de rho_bar ate ~0 / i.i.d.)
    rho_seq <- c(seq(rb, 0.002, length.out = 15), 0.001, 0.0002)
    c_grid <- sapply(rho_seq, function(r_t) {
      uniroot(function(cc) avg_corr(cc) - r_t, interval = c(1e-6, 5.0), tol = 1e-7)$root
    })
    c_grid <- c(c_grid, Inf) # Inf = i.i.d. (Sigma = I_N)

    # Pre-computar Sigma(c) para cada ponto da grade (18 matrizes NxN? Nao! Para B_q' Sigma B_q com q<=20,
    # calculamos Omega_max(c) = B_qmax' Sigma(c) B_qmax uma unica vez por c!)
    B_max <- cbind(ones_norm, U_all) # N x (q_max + 1)
    Omegas_max <- vector("list", length(c_grid))
    for (ic in seq_along(c_grid)) {
      cc <- c_grid[ic]
      if (is.infinite(cc)) {
        Omegas_max[[ic]] <- diag(q_max + 1L)
      } else {
        Sig_c <- exp(-cc * D_km)
        Om_c <- crossprod(B_max, Sig_c %*% B_max)
        Om_c <- 0.5 * (Om_c + t(Om_c))
        Omegas_max[[ic]] <- Om_c
      }
    }

    # Selecionar q* e calcular cv_{0.05} (e distribuicao simulada de |tau| para p-valor exato)
    cv_by_q   <- numeric(length(q_grid))
    elen_by_q <- numeric(length(q_grid))
    taus_by_q <- vector("list", length(q_grid))

    for (iq in seq_along(q_grid)) {
      qq <- q_grid[iq]
      idx_q <- 1:(qq + 1L)
      Z_q   <- Z_std[idx_q, , drop = FALSE]
      taus_c <- matrix(0, nrow = length(c_grid), ncol = n_sim_cv)

      for (ic in seq_along(c_grid)) {
        Om_q <- Omegas_max[[ic]][idx_q, idx_q, drop = FALSE]
        L_q  <- t(chol(Om_q)) # Om_q = L_q %*% t(L_q)
        X_q  <- L_q %*% Z_q
        denom <- sqrt(colMeans(X_q[-1, , drop = FALSE]^2))
        taus_c[ic, ] <- abs(X_q[1, ]) / denom
      }
      q95_c <- apply(taus_c, 1, quantile, probs = 0.95, names = FALSE)
      cv_q  <- max(q95_c)
      cv_by_q[iq]   <- cv_q
      # Comprimento esperado relativo sob i.i.d. (c = Inf, ultima linha)
      elen_by_q[iq] <- cv_q * sqrt(2 / qq) * exp(lgamma((qq + 1) / 2) - lgamma(qq / 2))
      taus_by_q[[iq]] <- taus_c
    }

    best_idx <- which.min(elen_by_q)
    q_opt    <- q_grid[best_idx]
    cv_opt   <- cv_by_q[best_idx]

    cat(sprintf("   [SCPC rho_bar=%.2f] c_bar=%.6f | q*=%d | cv_95=%.4f (vs t=%.4f)\n",
                rb, c_bar, q_opt, cv_opt, qt(0.975, df = q_opt)))

    out_by_rho[[as.character(rb)]] <- list(
      rho_bar   = rb,
      c_bar     = c_bar,
      q_opt     = q_opt,
      cv_opt    = cv_opt,
      U_q       = U_all[, 1:q_opt, drop = FALSE],
      U_10      = U_all[, 1:10, drop = FALSE],
      taus_mat  = taus_by_q[[best_idx]] # (n_c x n_sim_cv) para p-valor exato de pior caso
    )
  }
  list(D_km = D_km, by_rho = out_by_rho)
}

# Avaliar inferencia SCPC para um vetor de score s_u (media 0) e estimativa pontual theta_hat
avaliar_scpc <- function(theta_hat, s_u, scpc_obj) {
  N <- length(s_u)
  q <- scpc_obj$q_opt
  proj <- as.numeric(crossprod(scpc_obj$U_q, s_u))
  se   <- sqrt(sum(proj^2) / (N * q))
  tau  <- abs(theta_hat / se)
  # P-valor exato de pior caso sobre a grade c >= c_bar
  p_c  <- rowMeans(scpc_obj$taus_mat >= tau)
  pval <- max(p_c)
  ci_lo <- theta_hat - scpc_obj$cv_opt * se
  ci_hi <- theta_hat + scpc_obj$cv_opt * se
  list(se = se, tau = tau, pval = pval, ci_lo = ci_lo, ci_hi = ci_hi,
       q_opt = q, cv = scpc_obj$cv_opt)
}

# Anderson-Rubin SCPC em forma fechada quadratica exata
calc_ar_scpc <- function(y_tilde, d_tilde, z_tilde, scpc_obj) {
  N <- length(y_tilde)
  q <- scpc_obj$q_opt
  cv2 <- scpc_obj$cv_opt^2
  zz <- sum(z_tilde^2)

  # Score AR(beta0): s_i(beta0) = z_tilde_i * (y_tilde_i - beta0 * d_tilde_i) / (zz/N)
  # Como zz/N escala tanto numerador quanto denominador, cancela perfeitamente.
  sy_vec <- z_tilde * y_tilde
  sd_vec <- z_tilde * d_tilde

  SA <- sum(sy_vec)
  SB <- sum(sd_vec)
  u_a <- as.numeric(crossprod(scpc_obj$U_q, sy_vec))
  u_b <- as.numeric(crossprod(scpc_obj$U_q, sd_vec))

  # Inequacao exata: ((SA - beta*SB)/N)^2 <= (cv2 / (N*q)) * sum((u_a - beta*u_b)^2)
  # Multiplicando por N^2 * q: q*(SA - beta*SB)^2 <= N * cv2 * sum((u_a - beta*u_b)^2)
  a_q <- q * (SB^2) - N * cv2 * sum(u_b^2)
  b_q <- -2 * q * SA * SB + 2 * N * cv2 * sum(u_a * u_b)
  c_q <- q * (SA^2) - N * cv2 * sum(u_a^2)

  sol <- resolver_quadratica_ic(a_q, b_q, c_q)

  # p-valor em beta0 = 0
  tau0 <- abs(SA) / sqrt((N / q) * sum(u_a^2))
  p0   <- max(rowMeans(scpc_obj$taus_mat >= tau0))
  list(p0 = p0, tipo = sol$tipo, lo = sol$lo, hi = sol$hi)
}

# 2F. Grandes Clusters BCH (Bester-Conley-Hansen) e IM (Ibragimov-Muller)
calc_im_fwl <- function(y_tilde, z_tilde, macro_cl_vec) {
  ks <- sort(unique(macro_cl_vec))
  ests <- numeric(0)
  for (k in ks) {
    idx <- which(macro_cl_vec == k)
    zk <- z_tilde[idx]
    yk <- y_tilde[idx]
    if (sum(zk^2) > 1e-10) {
      ests <- c(ests, sum(zk * yk) / sum(zk^2))
    }
  }
  K_val <- length(ests)
  if (K_val < 3L) return(list(est_mean = NA_real_, se = NA_real_, pval = NA_real_, K_valid = K_val))
  m_est <- mean(ests)
  se_im <- sd(ests) / sqrt(K_val)
  t_im  <- abs(m_est / se_im)
  p_im  <- 2 * pt(-t_im, df = K_val - 1L)
  list(est_mean = m_est, se = se_im, pval = p_im, K_valid = K_val)
}

# ------------------------------------------------------------------------------
# 3. PREPARACAO DAS ESTRUTURAS ESPACIAIS POR AMOSTRA UNICA (1950 e 1920)
# ------------------------------------------------------------------------------
cat("\n2. Construindo estruturas SCPC e macro-clusters espaciais (1950 e 1920)...\n")

# Checar o conjunto exato de municipios usados em cada corte (comum aos 6 outcomes)
prep_amostra_corte <- function(yr) {
  df_c <- b1 |> filter(.data[[paste0("exclude_nodes_and_seats72_", yr)]] == 0L)
  vars_base <- unique(c(outcomes_m4, paste0("dens_real_10km_", yr), paste0("dens_sint_10km_", yr),
                        paste0("dens_real_5km_", yr), paste0("dens_sint_5km_", yr),
                        paste0("mu_rail_10km_", yr), paste0("mu_rail_5km_", yr),
                        "centrality", "tritimedensity", "code_state", "CODAMC1872_1997",
                        extrair_vars(ctrl_geo_mun)))
  df_sub <- filtrar_comum(df_c, vars_base) |>
    mutate(row_id = row_number())

  set.seed(20261208L)
  km9  <- kmeans(cbind(df_sub$utm_x_km, df_sub$utm_y_km), centers = 9L, nstart = 100L, iter.max = 100L)
  km16 <- kmeans(cbind(df_sub$utm_x_km, df_sub$utm_y_km), centers = 16L, nstart = 100L, iter.max = 100L)
  df_sub$macro_cl_9  <- factor(km9$cluster)
  df_sub$macro_cl_16 <- factor(km16$cluster)

  # B-splines 2D tensor-product (Conley & Kelly 2025)
  bs_lat <- splines::bs(df_sub$lat_z, df = 6)
  bs_lon <- splines::bs(df_sub$lon_z, df = 6)
  B_tens <- matrix(0, nrow = nrow(df_sub), ncol = ncol(bs_lat) * ncol(bs_lon))
  col_idx <- 1L
  for (i in seq_len(ncol(bs_lat))) {
    for (j in seq_len(ncol(bs_lon))) {
      B_tens[, col_idx] <- bs_lat[, i] * bs_lon[, j]
      col_idx <- col_idx + 1L
    }
  }
  pca_sp <- prcomp(B_tens, center = TRUE, scale. = FALSE)
  sp_pcs <- as.data.frame(pca_sp$x[, 1:20, drop = FALSE])
  names(sp_pcs) <- paste0("sp_pc_", 1:20)
  df_sub <- bind_cols(df_sub, sp_pcs)

  scpc_st <- construir_scpc_estrutura(df_sub$longitude, df_sub$latitude, rho_bars = c(0.03, 0.05))
  list(df = df_sub, scpc = scpc_st)
}

cache_1950 <- prep_amostra_corte(1950L)
cache_1920 <- prep_amostra_corte(1920L)
caches <- list("1950" = cache_1950, "1920" = cache_1920)

# ------------------------------------------------------------------------------
# 4. PILARES 1, 2, 3 E 5c: COMPARACAO DE INFERENCIA (30 REGRESSOES FOCAIS)
# ------------------------------------------------------------------------------
cat("\n3. Executando Pilares 1, 2, 3 e 5c nas 30 regressoes focais (RF e 2SLS)...\n")

res_comp <- list()
fwl_store <- list() # guarda residuos FWL para Pilares 4 e 6

for (cfg in configs_m4) {
  yr <- cfg$ano
  rk <- cfg$raio
  sp <- cfg$spec
  rhs <- cfg$rhs(yr, rk)
  rhs_vars <- extrair_vars(rhs)

  df_sub  <- caches[[as.character(yr)]]$df
  scpc_st <- caches[[as.character(yr)]]$scpc

  endo_v <- paste0("dens_real_", rk, "_", yr)
  inst_v <- paste0("dens_sint_", rk, "_", yr)

  # FWL comum a todos os 6 outcomes nesta configuracao
  W <- model.matrix(as.formula(paste("~", rhs, "+ factor(code_state)")), data = df_sub)
  W_qr <- qr(W)
  z_raw <- df_sub[[inst_v]]
  d_raw <- df_sub[[endo_v]]
  z_tilde <- qr.resid(W_qr, z_raw)
  d_tilde <- qr.resid(W_qr, d_raw)

  cl_vec <- as.integer(factor(df_sub$CODAMC1872_1997))
  G <- max(cl_vec)
  N <- nrow(df_sub)
  K_fwl <- W_qr$rank + 1L
  df_adj_cr1 <- (G / (G - 1)) * ((N - 1) / (N - K_fwl))

  g_eff_05 <- calc_g_eff(z_tilde, cl_vec, rho = 0.5)
  g_eff_10 <- calc_g_eff(z_tilde, cl_vec, rho = 1.0)

  zz <- sum(z_tilde^2)
  zd <- sum(z_tilde * d_tilde)

  for (outc in outcomes_m4) {
    y_raw <- df_sub[[outc]]
    y_tilde <- qr.resid(W_qr, y_raw)

    # 1o estagio, Forma Reduzida, 2SLS via fixest
    f_fs <- as.formula(sprintf("%s ~ %s + %s | code_state", endo_v, inst_v, rhs))
    f_rf <- as.formula(sprintf("%s ~ %s + %s | code_state", outc, inst_v, rhs))
    f_iv <- as.formula(sprintf("%s ~ %s | code_state | %s ~ %s", outc, rhs, endo_v, inst_v))

    m_fs <- feols(f_fs, data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
    m_rf <- feols(f_rf, data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
    m_iv <- feols(f_iv, data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)

    c_fs <- extrair_coef(summary(m_fs)$coeftable, inst_v)
    fs_f <- (c_fs$est / c_fs$se)^2

    # RF HC1, Cluster, Conley 100/150/250, BCH K=16 e K=9
    c_rf_hc1 <- extrair_coef(summary(m_rf, vcov = "hetero")$coeftable, inst_v)
    c_rf_cl  <- extrair_coef(summary(m_rf, cluster = ~CODAMC1872_1997)$coeftable, inst_v)
    c_rf_c100 <- extrair_coef(summary(m_rf, vcov = conley(cutoff = 100))$coeftable, inst_v)
    c_rf_c150 <- extrair_coef(summary(m_rf, vcov = conley(cutoff = 150))$coeftable, inst_v)
    c_rf_c250 <- extrair_coef(summary(m_rf, vcov = conley(cutoff = 250))$coeftable, inst_v)
    c_rf_bch16 <- extrair_coef(summary(m_rf, cluster = ~macro_cl_16)$coeftable, inst_v)
    c_rf_bch9  <- extrair_coef(summary(m_rf, cluster = ~macro_cl_9)$coeftable, inst_v)

    rf_bch16_p <- 2 * pt(-abs(c_rf_cl$est / c_rf_bch16$se), df = 15L)
    rf_bch9_p  <- 2 * pt(-abs(c_rf_cl$est / c_rf_bch9$se),  df = 8L)

    # IV HC1, Cluster, Conley 100/150/250, BCH K=16 e K=9
    iv_nm <- c(paste0("fit_", endo_v), endo_v)
    c_iv_hc1  <- extrair_coef(summary(m_iv, vcov = "hetero")$coeftable, iv_nm)
    c_iv_cl   <- extrair_coef(summary(m_iv, cluster = ~CODAMC1872_1997)$coeftable, iv_nm)
    c_iv_c100 <- extrair_coef(summary(m_iv, vcov = conley(cutoff = 100))$coeftable, iv_nm)
    c_iv_c150 <- extrair_coef(summary(m_iv, vcov = conley(cutoff = 150))$coeftable, iv_nm)
    c_iv_c250 <- extrair_coef(summary(m_iv, vcov = conley(cutoff = 250))$coeftable, iv_nm)
    c_iv_bch16 <- extrair_coef(summary(m_iv, cluster = ~macro_cl_16)$coeftable, iv_nm)
    c_iv_bch9  <- extrair_coef(summary(m_iv, cluster = ~macro_cl_9)$coeftable, iv_nm)

    iv_bch16_p <- 2 * pt(-abs(c_iv_cl$est / c_iv_bch16$se), df = 15L)
    iv_bch9_p  <- 2 * pt(-abs(c_iv_cl$est / c_iv_bch9$se),  df = 8L)

    # Wild Cluster Bootstrap (B=1999) + Anderson-Rubin Cluster
    rf_p_wcb <- calc_wcb_rf(y_tilde, z_tilde, W_qr, cl_vec, df_adj_cr1, B = 1999L, seed_val = 20261208L)
    ar_cl    <- calc_ar_cluster(y_tilde, d_tilde, z_tilde, cl_vec, df_adj_cr1)

    # SCPC RF e 2SLS linearizado + AR-SCPC (para rho_bar = 0.03 e 0.05)
    rf_hat <- sum(z_tilde * y_tilde) / zz
    e_rf   <- y_tilde - rf_hat * z_tilde
    s_rf_u <- z_tilde * e_rf / (zz / N)

    iv_hat <- sum(z_tilde * y_tilde) / zd
    e_iv   <- y_tilde - iv_hat * d_tilde
    s_iv_u <- z_tilde * e_iv / (zd / N)

    sc_rf_03 <- avaliar_scpc(rf_hat, s_rf_u, scpc_st$by_rho[["0.03"]])
    sc_rf_05 <- avaliar_scpc(rf_hat, s_rf_u, scpc_st$by_rho[["0.05"]])
    sc_iv_03 <- avaliar_scpc(iv_hat, s_iv_u, scpc_st$by_rho[["0.03"]])
    sc_iv_05 <- avaliar_scpc(iv_hat, s_iv_u, scpc_st$by_rho[["0.05"]])
    ar_sc_03 <- calc_ar_scpc(y_tilde, d_tilde, z_tilde, scpc_st$by_rho[["0.03"]])

    # IM (Ibragimov-Muller) K=16 e K=9 sobre RF FWL
    im16 <- calc_im_fwl(y_tilde, z_tilde, as.integer(df_sub$macro_cl_16))
    im9  <- calc_im_fwl(y_tilde, z_tilde, as.integer(df_sub$macro_cl_9))

    key_fwl <- paste(yr, rk, sp, outc, sep = "_")
    if (yr == 1950L && sp == "BH2") {
      fwl_store[[key_fwl]] <- list(
        ano = yr, raio = rk, spec = sp, outcome = outc,
        y_tilde = y_tilde, d_tilde = d_tilde, z_tilde = z_tilde,
        e_rf = e_rf, e_iv = e_iv, W_qr = W_qr, rhs = rhs,
        df_sub = df_sub, scpc = scpc_st, cl_vec = cl_vec, df_adj_cr1 = df_adj_cr1
      )
    }

    res_comp[[length(res_comp) + 1L]] <- tibble(
      ano_corte = yr, raio = rk, spec = sp, outcome = outc,
      outcome_label = unname(outcome_labels[outc]),
      n_obs = N, n_clusters = G,
      g_eff_rho05 = g_eff_05, g_eff_rho10 = g_eff_10,
      fs_coef = c_fs$est, fs_fstat_kp = fs_f,
      # Forma Reduzida
      rf_coef = c_rf_cl$est,
      rf_se_hc1 = c_rf_hc1$se, rf_p_hc1 = c_rf_hc1$p,
      rf_se_cl  = c_rf_cl$se,  rf_p_cl  = c_rf_cl$p,
      rf_p_wcb  = rf_p_wcb,
      rf_se_con100 = c_rf_c100$se, rf_p_con100 = c_rf_c100$p,
      rf_se_con150 = c_rf_c150$se, rf_p_con150 = c_rf_c150$p,
      rf_se_con250 = c_rf_c250$se, rf_p_con250 = c_rf_c250$p,
      rf_se_bch16 = c_rf_bch16$se, rf_p_bch16 = rf_bch16_p,
      rf_se_bch9  = c_rf_bch9$se,  rf_p_bch9  = rf_bch9_p,
      rf_im16_p = im16$pval, rf_im9_p = im9$pval,
      rf_scpc03_q = sc_rf_03$q_opt, rf_scpc03_cv = sc_rf_03$cv,
      rf_se_scpc03 = sc_rf_03$se, rf_p_scpc03 = sc_rf_03$pval,
      rf_ci_lo_scpc03 = sc_rf_03$ci_lo, rf_ci_hi_scpc03 = sc_rf_03$ci_hi,
      rf_scpc05_q = sc_rf_05$q_opt, rf_scpc05_cv = sc_rf_05$cv,
      rf_se_scpc05 = sc_rf_05$se, rf_p_scpc05 = sc_rf_05$pval,
      # 2SLS
      iv_coef = c_iv_cl$est,
      iv_se_hc1 = c_iv_hc1$se, iv_p_hc1 = c_iv_hc1$p,
      iv_se_cl  = c_iv_cl$se,  iv_p_cl  = c_iv_cl$p,
      iv_se_con100 = c_iv_c100$se, iv_p_con100 = c_iv_c100$p,
      iv_se_con150 = c_iv_c150$se, iv_p_con150 = c_iv_c150$p,
      iv_se_con250 = c_iv_c250$se, iv_p_con250 = c_iv_c250$p,
      iv_se_bch16 = c_iv_bch16$se, iv_p_bch16 = iv_bch16_p,
      iv_se_bch9  = c_iv_bch9$se,  iv_p_bch9  = iv_bch9_p,
      iv_se_scpc03 = sc_iv_03$se, iv_p_scpc03 = sc_iv_03$pval,
      iv_ci_lo_scpc03 = sc_iv_03$ci_lo, iv_ci_hi_scpc03 = sc_iv_03$ci_hi,
      iv_se_scpc05 = sc_iv_05$se, iv_p_scpc05 = sc_iv_05$pval,
      # Anderson-Rubin (Cluster e SCPC 0.03)
      ar_cl_p0 = ar_cl$p0, ar_cl_tipo = ar_cl$tipo,
      ar_cl_lo = ar_cl$lo, ar_cl_hi = ar_cl$hi,
      ar_scpc03_p0 = ar_sc_03$p0, ar_scpc03_tipo = ar_sc_03$tipo,
      ar_scpc03_lo = ar_sc_03$lo, ar_scpc03_hi = ar_sc_03$hi
    )
  }
}

tab_comp <- bind_rows(res_comp)
write_csv(tab_comp, file.path(out_dir, "01_comparacao_inferencia_rf_e_2sls.csv"))
cat("✓ Tabela 01_comparacao_inferencia_rf_e_2sls.csv salva (", nrow(tab_comp), "linhas).\n")

# ------------------------------------------------------------------------------
# 5. PILAR 5a e 5b: CONLEY & KELLY (2025) SPLINES ESPACIAIS (GAM + B-SPLINES BIC)
# ------------------------------------------------------------------------------
cat("\n4. Executando Pilar 5a/5b: GAM Thin-Plate Splines e B-Splines 2D BIC (Conley & Kelly 2025)...\n")

# Pre-computar matriz de design suavizada do GAM (k=30 e k=50) por corte (1950, 1920)
gam_resid_matrix <- function(df_sub, vars_to_resid, k_val = 30L) {
  # Extrair matriz da base thin-plate spline uma unica vez e projetar via GAM penalizado individualmente
  # (GAM com s(latitude, longitude, bs='tp', k=k_val) ajusta suavizacao otima REML por variavel)
  out <- df_sub
  for (v in vars_to_resid) {
    fit_g <- mgcv::gam(as.formula(paste(v, "~ s(latitude, longitude, bs = 'tp', k =", k_val, ")")),
                       data = df_sub, method = "REML")
    out[[v]] <- as.numeric(residuals(fit_g))
  }
  out
}

configs_sp <- list(
  list(ano = 1950L, raio = "10km", spec = "BH2"),
  list(ano = 1950L, raio = "5km",  spec = "BH2"),
  list(ano = 1920L, raio = "10km", spec = "BH2")
)

res_splines <- list()

for (cfg in configs_sp) {
  yr <- cfg$ano
  rk <- cfg$raio
  sp <- cfg$spec
  df_sub  <- caches[[as.character(yr)]]$df
  scpc_st <- caches[[as.character(yr)]]$scpc

  endo_v <- paste0("dens_real_", rk, "_", yr)
  inst_v <- paste0("dens_sint_", rk, "_", yr)
  mu_v   <- paste0("mu_rail_", rk, "_", yr)

  # GAM Thin-Plate k=30 e k=50: residualizar outcomes, tratamento, instrumento, controles nao-geo e dummies UF
  uf_levels <- sort(unique(df_sub$code_state))[-1]
  uf_cols   <- character(length(uf_levels))
  for (iu in seq_along(uf_levels)) {
    nm_u <- paste0("uf_d_", uf_levels[iu])
    df_sub[[nm_u]] <- as.numeric(df_sub$code_state == uf_levels[iu])
    uf_cols[iu] <- nm_u
  }

  vars_gam <- unique(c(outcomes_m4, endo_v, inst_v, mu_v, "centrality", "tritimedensity",
                       extrair_vars(ctrl_nongeo_mun), uf_cols))
  df_gam30 <- gam_resid_matrix(df_sub, vars_gam, k_val = 30L)
  df_gam50 <- gam_resid_matrix(df_sub, vars_gam, k_val = 50L)

  rhs_gam <- paste(c(ctrl_nongeo_mun, mu_v, "centrality", "tritimedensity", uf_cols), collapse = " + ")
  rhs_bh2 <- paste(ctrl_geo_mun, mu_v, "centrality", "tritimedensity", sep = " + ")

  L_grid <- c(0L, 2L, 4L, 6L, 8L, 10L, 12L, 16L, 20L)

  for (outc in outcomes_m4) {
    # --- (A) GAM Thin-Plate k=30 ---
    m30_fs <- feols(as.formula(sprintf("%s ~ %s + %s", endo_v, inst_v, rhs_gam)),
                    data = df_gam30, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
    m30_rf <- feols(as.formula(sprintf("%s ~ %s + %s", outc,   inst_v, rhs_gam)),
                    data = df_gam30, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
    m30_iv <- feols(as.formula(sprintf("%s ~ %s | %s ~ %s", outc, rhs_gam, endo_v, inst_v)),
                    data = df_gam30, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)

    c30_fs <- extrair_coef(summary(m30_fs)$coeftable, inst_v)
    c30_rf_cl  <- extrair_coef(summary(m30_rf, cluster = ~CODAMC1872_1997)$coeftable, inst_v)
    c30_rf_c150 <- extrair_coef(summary(m30_rf, vcov = conley(cutoff = 150))$coeftable, inst_v)
    c30_iv_cl  <- extrair_coef(summary(m30_iv, cluster = ~CODAMC1872_1997)$coeftable, c(paste0("fit_", endo_v), endo_v))
    c30_iv_c150 <- extrair_coef(summary(m30_iv, vcov = conley(cutoff = 150))$coeftable, c(paste0("fit_", endo_v), endo_v))

    # SCPC sobre FWL do GAM k=30
    W_g30 <- model.matrix(as.formula(paste("~", rhs_gam)), data = df_gam30)
    qr_g30 <- qr(W_g30)
    y_g30 <- qr.resid(qr_g30, df_gam30[[outc]])
    z_g30 <- qr.resid(qr_g30, df_gam30[[inst_v]])
    d_g30 <- qr.resid(qr_g30, df_gam30[[endo_v]])
    rf_g30 <- sum(z_g30 * y_g30) / sum(z_g30^2)
    sc_g30 <- avaliar_scpc(rf_g30, z_g30 * (y_g30 - rf_g30 * z_g30) / mean(z_g30^2), scpc_st$by_rho[["0.03"]])

    res_splines[[length(res_splines) + 1L]] <- tibble(
      ano_corte = yr, raio = rk, outcome = outc,
      metodo_spline = "GAM_ThinPlate_k30", L_selecionado = 30L,
      fs_fstat_kp = (c30_fs$est / c30_fs$se)^2,
      rf_coef = c30_rf_cl$est, rf_se_cl = c30_rf_cl$se, rf_p_cl = c30_rf_cl$p,
      rf_se_con150 = c30_rf_c150$se, rf_p_con150 = c30_rf_c150$p,
      rf_se_scpc03 = sc_g30$se, rf_p_scpc03 = sc_g30$pval,
      rf_se_bch16 = NA_real_, rf_p_bch16 = NA_real_,
      iv_coef = c30_iv_cl$est, iv_se_cl = c30_iv_cl$se, iv_p_cl = c30_iv_cl$p,
      iv_se_con150 = c30_iv_c150$se, iv_p_con150 = c30_iv_c150$p
    )

    # --- (B) GAM Thin-Plate k=50 ---
    m50_fs <- feols(as.formula(sprintf("%s ~ %s + %s", endo_v, inst_v, rhs_gam)),
                    data = df_gam50, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
    m50_rf <- feols(as.formula(sprintf("%s ~ %s + %s", outc,   inst_v, rhs_gam)),
                    data = df_gam50, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
    m50_iv <- feols(as.formula(sprintf("%s ~ %s | %s ~ %s", outc, rhs_gam, endo_v, inst_v)),
                    data = df_gam50, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)

    c50_fs <- extrair_coef(summary(m50_fs)$coeftable, inst_v)
    c50_rf_cl  <- extrair_coef(summary(m50_rf, cluster = ~CODAMC1872_1997)$coeftable, inst_v)
    c50_rf_c150 <- extrair_coef(summary(m50_rf, vcov = conley(cutoff = 150))$coeftable, inst_v)
    c50_iv_cl  <- extrair_coef(summary(m50_iv, cluster = ~CODAMC1872_1997)$coeftable, c(paste0("fit_", endo_v), endo_v))
    c50_iv_c150 <- extrair_coef(summary(m50_iv, vcov = conley(cutoff = 150))$coeftable, c(paste0("fit_", endo_v), endo_v))

    W_g50 <- model.matrix(as.formula(paste("~", rhs_gam)), data = df_gam50)
    qr_g50 <- qr(W_g50)
    y_g50 <- qr.resid(qr_g50, df_gam50[[outc]])
    z_g50 <- qr.resid(qr_g50, df_gam50[[inst_v]])
    rf_g50 <- sum(z_g50 * y_g50) / sum(z_g50^2)
    sc_g50 <- avaliar_scpc(rf_g50, z_g50 * (y_g50 - rf_g50 * z_g50) / mean(z_g50^2), scpc_st$by_rho[["0.03"]])

    res_splines[[length(res_splines) + 1L]] <- tibble(
      ano_corte = yr, raio = rk, outcome = outc,
      metodo_spline = "GAM_ThinPlate_k50", L_selecionado = 50L,
      fs_fstat_kp = (c50_fs$est / c50_fs$se)^2,
      rf_coef = c50_rf_cl$est, rf_se_cl = c50_rf_cl$se, rf_p_cl = c50_rf_cl$p,
      rf_se_con150 = c50_rf_c150$se, rf_p_con150 = c50_rf_c150$p,
      rf_se_scpc03 = sc_g50$se, rf_p_scpc03 = sc_g50$pval,
      rf_se_bch16 = NA_real_, rf_p_bch16 = NA_real_,
      iv_coef = c50_iv_cl$est, iv_se_cl = c50_iv_cl$se, iv_p_cl = c50_iv_cl$p,
      iv_se_con150 = c50_iv_c150$se, iv_p_con150 = c50_iv_c150$p
    )

    # --- (C) B-Splines 2D Tensor-Product + PCA selecionado por BIC (Conley & Kelly 2025) ---
    bic_vals <- numeric(length(L_grid))
    for (il in seq_along(L_grid)) {
      L_val <- L_grid[il]
      rhs_l <- if (L_val == 0L) rhs_bh2 else paste(rhs_bh2, paste(paste0("sp_pc_", 1:L_val), collapse = " + "), sep = " + ")
      m_bic <- lm(as.formula(sprintf("%s ~ %s + factor(code_state)", outc, rhs_l)), data = df_sub)
      bic_vals[il] <- BIC(m_bic)
    }
    L_star <- L_grid[which.min(bic_vals)]
    rhs_ck <- if (L_star == 0L) rhs_bh2 else paste(rhs_bh2, paste(paste0("sp_pc_", 1:L_star), collapse = " + "), sep = " + ")

    mck_fs <- feols(as.formula(sprintf("%s ~ %s + %s | code_state", endo_v, inst_v, rhs_ck)),
                    data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
    mck_rf <- feols(as.formula(sprintf("%s ~ %s + %s | code_state", outc, inst_v, rhs_ck)),
                    data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
    mck_iv <- feols(as.formula(sprintf("%s ~ %s | code_state | %s ~ %s", outc, rhs_ck, endo_v, inst_v)),
                    data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)

    cck_fs      <- extrair_coef(summary(mck_fs)$coeftable, inst_v)
    cck_rf_cl   <- extrair_coef(summary(mck_rf, cluster = ~CODAMC1872_1997)$coeftable, inst_v)
    cck_rf_c150 <- extrair_coef(summary(mck_rf, vcov = conley(cutoff = 150))$coeftable, inst_v)
    cck_rf_bch  <- extrair_coef(summary(mck_rf, cluster = ~macro_cl_16)$coeftable, inst_v)
    cck_iv_cl   <- extrair_coef(summary(mck_iv, cluster = ~CODAMC1872_1997)$coeftable, c(paste0("fit_", endo_v), endo_v))
    cck_iv_c150 <- extrair_coef(summary(mck_iv, vcov = conley(cutoff = 150))$coeftable, c(paste0("fit_", endo_v), endo_v))

    W_ck <- model.matrix(as.formula(paste("~", rhs_ck, "+ factor(code_state)")), data = df_sub)
    qr_ck <- qr(W_ck)
    y_ck <- qr.resid(qr_ck, df_sub[[outc]])
    z_ck <- qr.resid(qr_ck, df_sub[[inst_v]])
    rf_ck <- sum(z_ck * y_ck) / sum(z_ck^2)
    sc_ck <- avaliar_scpc(rf_ck, z_ck * (y_ck - rf_ck * z_ck) / mean(z_ck^2), scpc_st$by_rho[["0.03"]])

    res_splines[[length(res_splines) + 1L]] <- tibble(
      ano_corte = yr, raio = rk, outcome = outc,
      metodo_spline = "BSplines2D_PCA_BIC", L_selecionado = L_star,
      fs_fstat_kp = (cck_fs$est / cck_fs$se)^2,
      rf_coef = cck_rf_cl$est, rf_se_cl = cck_rf_cl$se, rf_p_cl = cck_rf_cl$p,
      rf_se_con150 = cck_rf_c150$se, rf_p_con150 = cck_rf_c150$p,
      rf_se_scpc03 = sc_ck$se, rf_p_scpc03 = sc_ck$pval,
      rf_se_bch16 = cck_rf_bch$se,
      rf_p_bch16 = 2 * pt(-abs(cck_rf_cl$est / cck_rf_bch$se), df = 15L),
      iv_coef = cck_iv_cl$est, iv_se_cl = cck_iv_cl$se, iv_p_cl = cck_iv_cl$p,
      iv_se_con150 = cck_iv_c150$se, iv_p_con150 = cck_iv_c150$p
    )
  }
}

tab_splines <- bind_rows(res_splines)
write_csv(tab_splines, file.path(out_dir, "02_splines_conley_kelly_e_gam.csv"))
cat("✓ Tabela 02_splines_conley_kelly_e_gam.csv salva (", nrow(tab_splines), "linhas).\n")

# ------------------------------------------------------------------------------
# 6. PILAR 4: DIAGNOSTICOS DE PERSISTENCIA ESPACIAL E AJUSTE MATERN
# ------------------------------------------------------------------------------
cat("\n5. Executando Pilar 4: Moran's I, fracao baixa frequencia e variograma Matern...\n")

matern15 <- function(d_km, rho_km) {
  u <- sqrt(3) * d_km / rho_km
  (1 + u) * exp(-u)
}

estimar_matern_empirico <- function(v, D_km) {
  v_c <- v - mean(v)
  var_v <- mean(v_c^2)
  # Construir bins de 25 km ate 600 km usando matriz superior
  idx_up <- upper.tri(D_km)
  d_vec  <- D_km[idx_up]
  prod_v <- outer(v_c, v_c)[idx_up] / var_v

  bins <- seq(0, 600, by = 25)
  d_mid <- numeric(0)
  cor_b <- numeric(0)
  n_b   <- numeric(0)
  for (ib in seq_len(length(bins) - 1L)) {
    sel <- d_vec > bins[ib] & d_vec <= bins[ib + 1L]
    if (sum(sel) >= 100L) {
      d_mid <- c(d_mid, mean(d_vec[sel]))
      cor_b <- c(cor_b, mean(prod_v[sel]))
      n_b   <- c(n_b, sum(sel))
    }
  }
  # Grade discreta estavel para (sill, rho_km): corr(d) = sill * matern15(d, rho)
  sill_grid <- seq(0.05, 0.95, by = 0.05)
  rho_grid  <- seq(25, 450, by = 15)
  best_sse  <- Inf
  best_sill <- NA_real_
  best_rho  <- NA_real_
  w_b <- sqrt(n_b)
  for (sg in sill_grid) {
    for (rg in rho_grid) {
      pred <- sg * matern15(d_mid, rg)
      sse  <- sum(w_b * (cor_b - pred)^2)
      if (sse < best_sse) {
        best_sse  <- sse
        best_sill <- sg
        best_rho  <- rg
      }
    }
  }
  list(sill = best_sill, nugget = 1 - best_sill, rho_km = best_rho,
       cor_bin_0_25 = cor_b[1], cor_bin_25_50 = cor_b[2])
}

res_pers <- list()
for (rk in c("10km", "5km")) {
  key_ref <- paste(1950L, rk, "BH2", "ln_pib_2010", sep = "_")
  st_ref  <- fwl_store[[key_ref]]
  df_s    <- st_ref$df_sub
  D_km    <- st_ref$scpc$D_km
  U_10    <- st_ref$scpc$by_rho[["0.03"]]$U_10

  coords_ll <- cbind(df_s$longitude, df_s$latitude)
  knn8 <- spdep::knn2nb(spdep::knearneigh(coords_ll, k = 8L))
  lw8  <- spdep::nb2listw(knn8, style = "W")

  # Testar instrumento, tratamento e os 6 outcomes + residuos RF
  series_list <- list(
    list(nome = paste0("z_tilde_", rk, "_1950"), papel = "Instrumento_FWL", v = st_ref$z_tilde),
    list(nome = paste0("d_tilde_", rk, "_1950"), papel = "Tratamento_FWL",  v = st_ref$d_tilde)
  )
  for (outc in outcomes_m4) {
    st_o <- fwl_store[[paste(1950L, rk, "BH2", outc, sep = "_")]]
    series_list[[length(series_list) + 1L]] <- list(nome = paste0(outc, "_FWL"),    papel = "Outcome_FWL", v = st_o$y_tilde)
    series_list[[length(series_list) + 1L]] <- list(nome = paste0(outc, "_residRF"), papel = "Residuo_RF",  v = st_o$e_rf)
  }

  for (sr in series_list) {
    v <- sr$v
    mt <- spdep::moran.test(v, lw8, randomisation = TRUE)
    vc <- v - mean(v)
    r2_lf10 <- sum(as.numeric(crossprod(U_10, vc))^2) / sum(vc^2)
    mat_fit <- estimar_matern_empirico(v, D_km)

    res_pers[[length(res_pers) + 1L]] <- tibble(
      ano_corte = 1950L, raio = rk, spec = "BH2",
      variavel = sr$nome, papel = sr$papel,
      moran_i = unname(mt$estimate[1]), moran_z = unname(mt$statistic), moran_p = mt$p.value,
      r2_baixa_freq_q10 = r2_lf10,
      matern_sill = mat_fit$sill, matern_nugget = mat_fit$nugget,
      matern_rho_km = mat_fit$rho_km,
      cor_0_25km = mat_fit$cor_bin_0_25, cor_25_50km = mat_fit$cor_bin_25_50
    )
  }
}

tab_pers <- bind_rows(res_pers)
write_csv(tab_pers, file.path(out_dir, "03_diagnostico_persistencia_espacial.csv"))
cat("✓ Tabela 03_diagnostico_persistencia_espacial.csv salva (", nrow(tab_pers), "linhas).\n")

# ------------------------------------------------------------------------------
# 7. PILAR 6: CALIBRACAO DE FALSOS POSITIVOS SOB RUIDO MATERN (CONLEY & KELLY 2025)
# ------------------------------------------------------------------------------
cat("\n6. Executando Pilar 6: Calibracao M=500 sob ruido espacial Matern (1950 10km e 5km)...\n")

# Extrair parametros calibrados empiricamente de ln_pib_2010_residRF (1950 10km BH2)
cal_pib <- tab_pers |> filter(raio == "10km", variavel == "ln_pib_2010_residRF")
rho_emp_cal  <- cal_pib$matern_rho_km[1]
sill_emp_cal <- cal_pib$matern_sill[1]
cat(sprintf("   Regime 1 (Calibrado em ln_pib_2010 resid RF): sill=%.2f, nugget=%.2f, rho=%.0f km\n",
            sill_emp_cal, 1 - sill_emp_cal, rho_emp_cal))
cat("   Regime 2 (Stress Test Conley-Kelly):           sill=0.80, nugget=0.20, rho=250 km\n")

M_sim <- 500L
res_cal <- list()

for (rk in c("10km", "5km")) {
  st <- fwl_store[[paste(1950L, rk, "BH2", "ln_pib_2010", sep = "_")]]
  df_s   <- st$df_sub
  z_t    <- st$z_tilde
  W_qr   <- st$W_qr
  D_km   <- st$scpc$D_km
  cl_amc <- st$cl_vec
  cl_b16 <- as.integer(df_s$macro_cl_16)
  cl_b9  <- as.integer(df_s$macro_cl_9)
  N      <- length(z_t)
  K_fwl  <- W_qr$rank + 1L

  zz <- sum(z_t^2)
  df_hc1   <- N / (N - K_fwl)
  G_amc    <- max(cl_amc)
  df_amc   <- (G_amc / (G_amc - 1)) * ((N - 1) / (N - K_fwl))
  df_b16   <- (16 / 15) * ((N - 1) / (N - K_fwl))
  df_b9    <- (9 / 8) * ((N - 1) / (N - K_fwl))

  # Kernels Bartlett pre-computados (PSD garantido) para Conley 150 km e 250 km
  W_c150 <- 1 - D_km / 150
  W_c150[W_c150 < 0] <- 0
  diag(W_c150) <- 1

  W_c250 <- 1 - D_km / 250
  W_c250[W_c250 < 0] <- 0
  diag(W_c250) <- 1

  # SCPC pre-computados
  sc03 <- st$scpc$by_rho[["0.03"]]
  sc05 <- st$scpc$by_rho[["0.05"]]

  # GAM Thin-Plate k=30 (base fixa extraida via smoothCon para velocidade e exatidao em M=500!)
  sm_gam <- mgcv::smoothCon(mgcv::s(latitude, longitude, bs = "tp", k = 30), data = df_s, knots = NULL)[[1]]$X
  rhs_nongeo <- paste(c(ctrl_nongeo_mun, paste0("mu_rail_", rk, "_1950"), "centrality", "tritimedensity"), collapse = " + ")
  W_gam_full <- cbind(model.matrix(as.formula(paste("~", rhs_nongeo, "+ factor(code_state)")), data = df_s), sm_gam)
  qr_gam_full <- qr(W_gam_full)
  z_gam_t <- qr.resid(qr_gam_full, df_s[[paste0("dens_sint_", rk, "_1950")]])
  zz_gam  <- sum(z_gam_t^2)
  df_amc_gam <- (G_amc / (G_amc - 1)) * ((N - 1) / (N - (qr_gam_full$rank + 1L)))

  regimes <- list(
    list(nome = sprintf("Empirico_Calibrado_rho%.0fkm_sill%.2f", rho_emp_cal, sill_emp_cal),
         sill = sill_emp_cal, rho = rho_emp_cal),
    list(nome = "StressTest_AltaPersistencia_rho250km_sill0.80",
         sill = 0.80, rho = 250)
  )

  for (reg in regimes) {
    Sig_mat <- reg$sill * matern15(D_km, reg$rho) + (1 - reg$sill) * diag(N)
    diag(Sig_mat) <- 1
    L_mat <- t(chol(Sig_mat))

    set.seed(20261208L + ifelse(rk == "10km", 1L, 100L) + ifelse(reg$rho == 250, 10L, 0L))
    Z_norm <- matrix(rnorm(N * M_sim), nrow = N, ncol = M_sim)
    Y_sim  <- L_mat %*% Z_norm # N x M_sim

    # FWL para modelo BH2 (todos os M_sim em bloco BLAS!)
    Y_t <- qr.resid(W_qr, Y_sim)
    b_hat <- as.numeric(crossprod(z_t, Y_t)) / zz
    E_mat <- Y_t - outer(z_t, b_hat)
    ZE    <- E_mat * z_t

    # 1. HC1
    se_hc1 <- sqrt(df_hc1 * colSums(ZE^2)) / zz
    rej_hc1 <- mean(abs(b_hat / se_hc1) > qt(0.975, df = N - K_fwl))

    # 2. Cluster AMC 1872
    S_amc  <- rowsum(ZE, cl_amc, reorder = TRUE)
    se_amc <- sqrt(df_amc * colSums(S_amc^2)) / zz
    rej_amc <- mean(abs(b_hat / se_amc) > qt(0.975, df = G_amc - 1L))

    # 3. Conley 150 km e 250 km (Bartlett PSD vetorizado)
    WZ150 <- W_c150 %*% ZE
    se_c150 <- sqrt(colSums(ZE * WZ150)) / zz
    rej_c150 <- mean(abs(b_hat / se_c150) > qnorm(0.975))

    WZ250 <- W_c250 %*% ZE
    se_c250 <- sqrt(colSums(ZE * WZ250)) / zz
    rej_c250 <- mean(abs(b_hat / se_c250) > qnorm(0.975))

    # 4. BCH K=16 e K=9
    S_b16 <- rowsum(ZE, cl_b16, reorder = TRUE)
    se_b16 <- sqrt(df_b16 * colSums(S_b16^2)) / zz
    rej_b16 <- mean(abs(b_hat / se_b16) > qt(0.975, df = 15L))

    S_b9 <- rowsum(ZE, cl_b9, reorder = TRUE)
    se_b9 <- sqrt(df_b9 * colSums(S_b9^2)) / zz
    rej_b9 <- mean(abs(b_hat / se_b9) > qt(0.975, df = 8L))

    # 5. SCPC rho_bar = 0.03 e 0.05 (vetorizado em matriz!)
    U_ZE_03 <- crossprod(sc03$U_q, ZE / (zz / N))
    se_sc03 <- sqrt(colSums(U_ZE_03^2) / (N * sc03$q_opt))
    rej_sc03 <- mean(abs(b_hat / se_sc03) > sc03$cv_opt)

    U_ZE_05 <- crossprod(sc05$U_q, ZE / (zz / N))
    se_sc05 <- sqrt(colSums(U_ZE_05^2) / (N * sc05$q_opt))
    rej_sc05 <- mean(abs(b_hat / se_sc05) > sc05$cv_opt)

    # 6. GAM Thin-Plate k=30 + Cluster AMC 1872
    Y_gam_t <- qr.resid(qr_gam_full, Y_sim)
    b_gam   <- as.numeric(crossprod(z_gam_t, Y_gam_t)) / zz_gam
    E_gam   <- Y_gam_t - outer(z_gam_t, b_gam)
    S_gam_amc <- rowsum(E_gam * z_gam_t, cl_amc, reorder = TRUE)
    se_gam_amc <- sqrt(df_amc_gam * colSums(S_gam_amc^2)) / zz_gam
    rej_gam_amc <- mean(abs(b_gam / se_gam_amc) > qt(0.975, df = G_amc - 1L))

    metodos <- c(
      "HC1 (Heteroscedastico)",
      "Cluster AMC 1872 (G=185)",
      "Conley Bartlett 150 km",
      "Conley Bartlett 250 km",
      "BCH Grande Cluster (K=16)",
      "BCH Grande Cluster (K=9)",
      "SCPC (rho_bar = 0.03)",
      "SCPC (rho_bar = 0.05)",
      "GAM Thin-Plate (k=30) + AMC 1872"
    )
    taxas <- c(rej_hc1, rej_amc, rej_c150, rej_c250, rej_b16, rej_b9, rej_sc03, rej_sc05, rej_gam_amc)

    res_cal[[length(res_cal) + 1L]] <- tibble(
      ano_corte = 1950L, raio = rk, spec = "BH2",
      regime = reg$nome, sill = reg$sill, rho_km = reg$rho, m_sim = M_sim,
      metodo = metodos, taxa_rejeicao_5pct = taxas
    )
  }
}

tab_cal <- bind_rows(res_cal)
write_csv(tab_cal, file.path(out_dir, "04_calibracao_ruido_matern_kelly.csv"))
cat("✓ Tabela 04_calibracao_ruido_matern_kelly.csv salva (", nrow(tab_cal), "linhas).\n")

# ------------------------------------------------------------------------------
# 8. VALIDACOES CRUZADAS NUMERICAS (MODULO 3 e IDENTIDADES AR/WCB)
# ------------------------------------------------------------------------------
cat("\n7. Validando consistencia numerica com Modulo 3 e identidades teoricas...\n")

m3_path <- "03-resultados/revisao_pareceres/modulo3/02_estimacoes_recentered_iv_mun2010.csv"
if (file.exists(m3_path)) {
  m3_tab <- read_csv(m3_path, show_col_types = FALSE) |>
    filter(spec == "BH2_Ctrl_Ambos") |>
    select(ano_corte, raio, outcome, m3_n = n_obs, m3_rf = rf_coef, m3_iv = iv_coef, m3_f = fs_fstat_kp)
  chk <- tab_comp |>
    filter(spec == "BH2") |>
    inner_join(m3_tab, by = c("ano_corte", "raio", "outcome")) |>
    mutate(diff_n  = abs(n_obs - m3_n),
           diff_rf = abs(rf_coef - m3_rf),
           diff_iv = abs(iv_coef - m3_iv),
           diff_f  = abs(fs_fstat_kp - m3_f))
  chk_same <- chk |> filter(diff_n == 0L)
  cat(sprintf("   Max diff vs Mod 3 (BH2, diff_n==0): RF=%.2e | IV=%.2e | F_KP=%.2e\n",
              max(chk_same$diff_rf), max(chk_same$diff_iv), max(chk_same$diff_f)))
  cat(sprintf("   Max diff vs Mod 3 (BH2, todos com 1 obs PIB): RF=%.2e | IV=%.2e\n",
              max(chk$diff_rf), max(chk$diff_iv)))
  stopifnot(max(chk_same$diff_rf) < 1e-8, max(chk_same$diff_iv) < 1e-8)
}

# Nota: AR usa residuos sob H0: beta=0 (y_tilde), enquanto Wald RF usa residuo irrestrito (e_rf),
# portanto diferem levemente na amostra finita quando o efeito e forte.
diff_ar_cl   <- max(abs(tab_comp$ar_cl_p0 - tab_comp$rf_p_cl))
diff_ar_scpc <- max(abs(tab_comp$ar_scpc03_p0 - tab_comp$rf_p_scpc03))
cat(sprintf("   Max diff Score-AR(0) vs Wald-RF: Cluster=%.4f | SCPC=%.4f\n",
            diff_ar_cl, diff_ar_scpc))
stopifnot(diff_ar_cl < 0.05, diff_ar_scpc < 0.10)

# ------------------------------------------------------------------------------
# 9. FIGURAS DE PUBLICACAO
# ------------------------------------------------------------------------------
cat("\n8. Gerando figuras de comparacao espacial e calibracao Matern...\n")

# Figura 1: Forest Plot comparando ICs 95% para 1950 10km BH2 (RF e 2SLS)
df_fig1 <- tab_comp |>
  filter(ano_corte == 1950L, spec == "BH2", raio %in% c("10km", "5km"))

# Montar dados longos para ICs 95% de Forma Reduzida (10 km e 5 km) e 2SLS (10 km)
ic_rf_rows <- bind_rows(
  df_fig1 |> transmute(raio, outcome_label, Metodo = "Cluster AMC 1872", est = rf_coef,
                       lo = rf_coef - qt(0.975, n_clusters - 1) * rf_se_cl,
                       hi = rf_coef + qt(0.975, n_clusters - 1) * rf_se_cl),
  df_fig1 |> transmute(raio, outcome_label, Metodo = "Conley HAC 150 km", est = rf_coef,
                       lo = rf_coef - qnorm(0.975) * rf_se_con150,
                       hi = rf_coef + qnorm(0.975) * rf_se_con150),
  df_fig1 |> transmute(raio, outcome_label, Metodo = "Conley HAC 250 km", est = rf_coef,
                       lo = rf_coef - qnorm(0.975) * rf_se_con250,
                       hi = rf_coef + qnorm(0.975) * rf_se_con250),
  df_fig1 |> transmute(raio, outcome_label, Metodo = "BCH Macro-Cluster (K=16)", est = rf_coef,
                       lo = rf_coef - qt(0.975, 15) * rf_se_bch16,
                       hi = rf_coef + qt(0.975, 15) * rf_se_bch16),
  df_fig1 |> transmute(raio, outcome_label, Metodo = "SCPC (rho_bar = 0.03)", est = rf_coef,
                       lo = rf_ci_lo_scpc03, hi = rf_ci_hi_scpc03)
) |>
  left_join(
    tab_splines |> filter(ano_corte == 1950L, metodo_spline == "GAM_ThinPlate_k30") |>
      transmute(raio, outcome_label = unname(outcome_labels[outcome]),
                gam_est = rf_coef, gam_se = rf_se_cl),
    by = c("raio", "outcome_label")
  )

# Adicionar GAM k=30 como metodo separado
ic_gam <- tab_splines |>
  filter(ano_corte == 1950L, metodo_spline == "GAM_ThinPlate_k30") |>
  transmute(raio, outcome_label = unname(outcome_labels[outcome]),
            Metodo = "GAM Thin-Plate (k=30) + AMC",
            est = rf_coef,
            lo = rf_coef - qnorm(0.975) * rf_se_cl,
            hi = rf_coef + qnorm(0.975) * rf_se_cl)

ic_all_rf <- bind_rows(ic_rf_rows |> select(raio, outcome_label, Metodo, est, lo, hi), ic_gam) |>
  mutate(
    raio_lbl = ifelse(raio == "10km", "Buffer 10 km (F_KP = 15,38)", "Buffer 5 km (F_KP = 5,36)"),
    Metodo = factor(Metodo, levels = rev(c(
      "Cluster AMC 1872", "Conley HAC 150 km", "Conley HAC 250 km",
      "BCH Macro-Cluster (K=16)", "SCPC (rho_bar = 0.03)", "GAM Thin-Plate (k=30) + AMC"
    ))),
    outcome_label = factor(outcome_label, levels = unname(outcome_labels))
  )

p_rf <- ggplot(ic_all_rf, aes(x = est, y = Metodo, color = Metodo)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey45", linewidth = 0.5) +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.28, linewidth = 0.7, orientation = "y") +
  geom_point(size = 1.9) +
  facet_grid(outcome_label ~ raio_lbl, scales = "free_x") +
  scale_color_brewer(palette = "Dark2") +
  labs(
    title = "Forma Reduzida (ITT) sob Diferentes Metodos de Inferencia Espacial (1950, Spec BH2)",
    subtitle = "Intervalos de confianca de 95% na amostra limpa (sem nos ferroviarios nem sedes de 1872)",
    x = "Coeficiente do Instrumento LCP (IC 95%)", y = NULL
  ) +
  theme_bw(base_size = 10) +
  theme(
    legend.position = "none",
    strip.background = element_rect(fill = "grey94"),
    strip.text = element_text(face = "bold", size = 8.5),
    strip.text.y = element_text(face = "bold", size = 8, angle = 0),
    plot.title = element_text(face = "bold", size = 11.5)
  )

# Painel B: 2SLS 10 km com AR-Cluster vs Cluster vs Conley vs SCPC
df_iv10 <- tab_comp |> filter(ano_corte == 1950L, raio == "10km", spec == "BH2")
ic_iv10 <- bind_rows(
  df_iv10 |> transmute(outcome_label, Metodo = "Cluster AMC 1872 (Wald)", est = iv_coef,
                       lo = iv_coef - qt(0.975, n_clusters - 1) * iv_se_cl,
                       hi = iv_coef + qt(0.975, n_clusters - 1) * iv_se_cl),
  df_iv10 |> transmute(outcome_label, Metodo = "Anderson-Rubin (AMC 1872)", est = iv_coef,
                       lo = ifelse(ar_cl_tipo == "fechado", ar_cl_lo, NA_real_),
                       hi = ifelse(ar_cl_tipo == "fechado", ar_cl_hi, NA_real_)),
  df_iv10 |> transmute(outcome_label, Metodo = "Conley HAC 250 km", est = iv_coef,
                       lo = iv_coef - qnorm(0.975) * iv_se_con250,
                       hi = iv_coef + qnorm(0.975) * iv_se_con250),
  df_iv10 |> transmute(outcome_label, Metodo = "BCH Macro-Cluster (K=16)", est = iv_coef,
                       lo = iv_coef - qt(0.975, 15) * iv_se_bch16,
                       hi = iv_coef + qt(0.975, 15) * iv_se_bch16),
  df_iv10 |> transmute(outcome_label, Metodo = "SCPC 2SLS (rho_bar = 0.03)", est = iv_coef,
                       lo = iv_ci_lo_scpc03, hi = iv_ci_hi_scpc03)
) |>
  mutate(
    Metodo = factor(Metodo, levels = rev(c(
      "Cluster AMC 1872 (Wald)", "Anderson-Rubin (AMC 1872)",
      "Conley HAC 250 km", "BCH Macro-Cluster (K=16)", "SCPC 2SLS (rho_bar = 0.03)"
    ))),
    outcome_label = factor(outcome_label, levels = unname(outcome_labels))
  )

p_iv <- ggplot(ic_iv10, aes(x = est, y = Metodo, color = Metodo)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey45", linewidth = 0.5) +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.28, linewidth = 0.7, orientation = "y", na.rm = TRUE) +
  geom_point(size = 1.9) +
  facet_wrap(~ outcome_label, scales = "free_x", ncol = 2) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title = "2SLS (LATE) em 10 km — 1950 (Spec BH2, F_KP = 15,38)",
    subtitle = "Comparacao entre Wald Cluster, Anderson-Rubin robusto a IV fraco, Conley 250 km, BCH e SCPC",
    x = "Coeficiente 2SLS (IC 95%)", y = NULL
  ) +
  theme_bw(base_size = 10) +
  theme(
    legend.position = "none",
    strip.background = element_rect(fill = "grey94"),
    strip.text = element_text(face = "bold", size = 8.5),
    plot.title = element_text(face = "bold", size = 11.5)
  )

fig1 <- p_rf / p_iv + plot_layout(heights = c(1.35, 1))
ggsave(file.path(out_dir, "fig_mod4_comparacao_ics_espaciais.png"), fig1,
       width = 12, height = 14, dpi = 300)

# Figura 2: Calibracao Matern (taxa de falsos positivos a 5%)
df_fig2 <- tab_cal |>
  mutate(
    raio_lbl = ifelse(raio == "10km", "Instrumento LCP 10 km (1950)", "Instrumento LCP 5 km (1950)"),
    regime_lbl = ifelse(grepl("StressTest", regime),
                        "Stress Test: Alta Persistencia\n(rho = 250 km, sill = 0,80)",
                        sprintf("Empirico Calibrado\n(rho = %.0f km, sill = %.2f)", rho_km, sill)),
    metodo = factor(metodo, levels = rev(unique(tab_cal$metodo))),
    taxa_pct = 100 * taxa_rejeicao_5pct
  )

p_cal <- ggplot(df_fig2, aes(x = taxa_pct, y = metodo, fill = taxa_pct > 10)) +
  geom_col(width = 0.68, alpha = 0.9) +
  geom_vline(xintercept = 5, linetype = "dashed", color = "red3", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%.1f%%", taxa_pct)), hjust = -0.15, size = 3) +
  facet_grid(regime_lbl ~ raio_lbl) +
  scale_fill_manual(values = c("FALSE" = "#2b6cb0", "TRUE" = "#c53030"),
                    labels = c("Calibrado (<=10%)", "Inflacao de Erro Tipo I (>10%)"),
                    name = NULL) +
  scale_x_continuous(limits = c(0, max(df_fig2$taxa_pct) * 1.18)) +
  labs(
    title = "Calibracao de Falsos Positivos sob Ruido Espacial Matern (Conley & Kelly, 2025)",
    subtitle = "Taxa empirica de rejeicao a alpha = 5% (linha tracejada) em M = 500 simulacoes nulas na malha real do Nordeste",
    x = "Taxa de Rejeicao a 5% (%)", y = NULL
  ) +
  theme_bw(base_size = 10.5) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(fill = "grey94"),
    strip.text = element_text(face = "bold", size = 9),
    strip.text.y = element_text(face = "bold", size = 8.5, angle = 0),
    plot.title = element_text(face = "bold", size = 12)
  )

ggsave(file.path(out_dir, "fig_mod4_calibracao_matern.png"), p_cal,
       width = 11.5, height = 7.5, dpi = 300)

elapsed <- (proc.time() - t_start)[["elapsed"]]
cat(sprintf("\n✓ MODULO 4 CONCLUIDO EM %.1f SEGUNDOS.\n", elapsed))
