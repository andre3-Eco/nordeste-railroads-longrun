# ==============================================================================
# MODULO 6b - EXCLUSAO: controles 1872 (AMC72 dominante), aptidao, mudancas desde 1872,
# limites de plausivel exogeneidade (Conley-Hansen-Rossi) e subamostras.
# Sem dados sinteticos. Reusa funcoes do Modulo 5 e bases *_mod6.rds.
# ==============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(purrr); library(fixest); library(ggplot2)
})
setwd("C:/Users/André Elias/Documents/Pesquisa (Ferrovias)")
proc_dir <- "01-dados/processados/revisao_pareceres"
out_dir  <- "03-resultados/revisao_pareceres/modulo6b"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
cat("=== INICIANDO MODULO 6b ===\n")

src5 <- readLines("02-scripts/04-revisao_pareceres/05_mecanismos_dinamica_e_mediacao.R", encoding = "UTF-8")
eval(parse(text = src5[c(18:19, 33:130)]), envir = globalenv())
eval(parse(text = src5[135:258]), envir = globalenv())

a20m <- readRDS(file.path(proc_dir, "base_amc1920_painel_ne_mod6.rds"))
a72m <- readRDS(file.path(proc_dir, "base_amc1872_placebo_ne_mod6.rds"))
stopifnot(nrow(a20m) == 394L, nrow(a72m) == 209L)

# ---- 1. Controles 1872 no nivel AMC72 dominante + aptidao agricola ----
c72v <- c("c72_alfab", "c72_escrav", "c72_estrang", "c72_occ_agro", "ln_popden_censo1872")
d72 <- a72m |> select(CODAMC1872_1997, all_of(c72v)) |>
  rename_with(~ paste0(.x, "_d72"), all_of(c72v))
apt_cols <- c("sugar_avg", "coffee_avg", "wheat_avg")
apt20 <- cw20 |> group_by(code_amc) |>
  summarise(across(all_of(apt_cols), ~ weighted.mean(.x, area_mun_km2, na.rm = TRUE)), .groups = "drop") |>
  rename_with(~ paste0(.x, "_a"), all_of(apt_cols))
apt72 <- b1 |> group_by(CODAMC1872_1997) |>
  summarise(across(all_of(apt_cols), ~ weighted.mean(.x, area_mun_km2, na.rm = TRUE)), .groups = "drop") |>
  rename_with(~ paste0(.x, "_a"), all_of(apt_cols))
a20m <- a20m |> left_join(d72, by = c("amc72_dom" = "CODAMC1872_1997")) |> left_join(apt20, by = "code_amc")
a72m <- a72m |> left_join(apt72, by = "CODAMC1872_1997")
apt_rhs <- "sugar_avg_a + coffee_avg_a + wheat_avg_a"
d72_rhs <- paste0(c72v, "_d72", collapse = " + ")
a20m <- a20m |> mutate(semi0517_share = replace_na(semi0517_share, 0))
a72m <- a72m |> mutate(semi0517_share = replace_na(semi0517_share, 0))

# ---- TABELA 01: cobertura e balanco ----
cob <- tibble(
  item = c("AMC20 total", "AMC20 com controles 1872 (via amc72_dom) completos", "AMC20 com aptidao completa",
           "Antes (Mod. 6, soma na AMC20): AMC20 com ln_popden_c72", "AMC72 com ln_popden_censo1872",
           "cor(c72_escrav_d72, dens_sint_10km_1950)", "cor(c72_estrang_d72, dens_sint_10km_1950)", "cor(c72_occ_agro_d72, dens_sint_10km_1950)"),
  valor = c(nrow(a20m), sum(complete.cases(a20m[paste0(c72v, "_d72")])), sum(complete.cases(a20m[paste0(apt_cols, "_a")])),
            sum(is.finite(a20m$ln_popden_c72)), sum(is.finite(a72m$ln_popden_censo1872)),
            cor(a20m$c72_escrav_d72, a20m$dens_sint_10km_1950, use = "complete.obs"),
            cor(a20m$c72_estrang_d72, a20m$dens_sint_10km_1950, use = "complete.obs"),
            cor(a20m$c72_occ_agro_d72, a20m$dens_sint_10km_1950, use = "complete.obs")))
print(cob)
write_csv(cob, file.path(out_dir, "01_cobertura_e_balanco_6b.csv"))
stopifnot(cob$valor[2] >= 380)

# ---- TABELA 02: placebo 1872 com e sem aptidao ----
cat("\nPlacebo 1872: geografia vs. geografia + aptidao\n")
ctrl72_geo <- "log_rug_median + log_elev_median + log_prec_median + log_temp_median + log_area + log_dist_to_river + log_dist_to_coast + lat_z + lon_z + lat_z2 + lon_z2 + lat_lon_z"
outs72 <- tibble(var = c("ln_popden_censo1872", "c72_alfab", "c72_escrav", "c72_esc6a15", "c72_pretopar", "c72_estrang", "c72_occ_agro", "c72_occ_indcom", "c72_occ_lib"),
                 label = c("ln Densidade 1872", "% alfabetizados", "% escravizados", "% 6-15 escola", "% pretos+pardos", "% estrangeiros", "% ocup. agricola", "% ocup. ind/com", "% ocup. liberais"))
d72c <- a72m |> filter(had_rail_1872 == 0L)
res02 <- list()
for (cfg in list(list(yr = 1920, rk = "10km"), list(yr = 1950, rk = "10km"))) {
  endo <- paste0("dens_real_", cfg$rk, "_", cfg$yr); inst <- paste0("dens_sint_", cfg$rk, "_", cfg$yr)
  muv <- paste0("mu_rail_", cfg$rk, "_", cfg$yr)
  b <- paste(ctrl72_geo, muv, "centrality_w", "tritimedensity_w", sep = " + ")
  sp <- list(geo = b, geo_aptidao = paste(b, apt_rhs, sep = " + "),
             geo_aptidao_semiarido = paste(b, apt_rhs, "semi0517_share", sep = " + "))
  for (sn in names(sp)) for (i in seq_len(nrow(outs72))) {
    r <- rodar_bloco_regressao(d72c, outs72$var[i], endo, inst, sp[[sn]], fe_var = "code_state", cl_var = "CODAMC1872_1997")
    if (!is.null(r)) res02[[length(res02) + 1L]] <- r |> mutate(label = outs72$label[i], ano_corte = cfg$yr, raio = cfg$rk, spec = sn, .before = 1)
  }
}
tab02 <- bind_rows(res02); write_csv(tab02, file.path(out_dir, "02_placebo_1872_com_controles.csv"))

# ---- TABELA 03: efeitos com controles 1872 ----
cat("\nEfeitos com controles de 1872 (S0..S3)\n")
d20_1920 <- a20m |> filter(is_any_rail_node_1920 == 0L)
d20_1950 <- a20m |> filter(is_any_rail_node_1950 == 0L)
outs03 <- c("ln_popden_2010", "tx_urb_2010", "ln_pibi_2010", "ln_pib_pc_2010", "taxa_alfab_15a_1920")
res03 <- list()
for (cfg in list(list(yr = 1920, rk = "10km", df = d20_1920), list(yr = 1950, rk = "10km", df = d20_1950))) {
  endo <- paste0("dens_real_", cfg$rk, "_", cfg$yr); inst <- paste0("dens_sint_", cfg$rk, "_", cfg$yr)
  muv <- paste0("mu_rail_", cfg$rk, "_", cfg$yr)
  b <- paste(ctrl_amc20_base, muv, "centrality", "tritimedensity", sep = " + ")
  sp <- list(S0_base = b, S1_aptidao = paste(b, apt_rhs, sep = " + "), S2_pre1872 = paste(b, d72_rhs, sep = " + "),
             S3_aptidao_pre1872 = paste(b, apt_rhs, d72_rhs, sep = " + "))
  for (sn in names(sp)) for (o in outs03) {
    r <- rodar_bloco_regressao(cfg$df, o, endo, inst, sp[[sn]])
    if (!is.null(r)) res03[[length(res03) + 1L]] <- r |> mutate(ano_corte = cfg$yr, raio = cfg$rk, spec = sn, .before = 1)
  }
}
tab03 <- bind_rows(res03); write_csv(tab03, file.path(out_dir, "03_efeito_com_controles_1872.csv"))
# consistencia com Modulo 6 (S0)
t6 <- read_csv("03-resultados/revisao_pareceres/modulo6/03_obras_secas_acudes_dnocs_sudene.csv", show_col_types = FALSE) |>
  filter(bloco == "robustez", spec == "S0_base_semiarido2022", raio == "10km") |> select(ano_corte, outcome, n6 = n_obs, b6 = iv_std_beta)
chk <- tab03 |> filter(spec == "S0_base") |> select(ano_corte, outcome, n_obs, iv_std_beta) |> inner_join(t6, by = c("ano_corte", "outcome"))
cat(sprintf("   Consistencia S0 vs Modulo 6: %d linhas | max|dN|=%d | max|dBeta|=%.2e\n", nrow(chk), max(abs(chk$n_obs - chk$n6)), max(abs(chk$iv_std_beta - chk$b6))))

# ---- TABELA 04: mudancas desde 1872 (AMC72) ----
cat("\nMudancas desde 1872 (AMC72)\n")
a72m <- a72m |> mutate(d_lnpd_1872_1920 = log_popden20 - ln_popden_censo1872, d_lnpd_1872_2010 = log_popden10 - ln_popden_censo1872)
d72c <- a72m |> filter(had_rail_1872 == 0L)
res04 <- list()
for (cfg in list(list(yr = 1920, rk = "10km"), list(yr = 1950, rk = "10km"))) {
  endo <- paste0("dens_real_", cfg$rk, "_", cfg$yr); inst <- paste0("dens_sint_", cfg$rk, "_", cfg$yr)
  muv <- paste0("mu_rail_", cfg$rk, "_", cfg$yr)
  b <- paste(ctrl72_geo, muv, "centrality_w", "tritimedensity_w", sep = " + ")
  sp <- list(geo = b, geo_aptidao = paste(b, apt_rhs, sep = " + "))
  for (sn in names(sp)) {
    for (o in c("d_lnpd_1872_1920", "d_lnpd_1872_2010")) {
      r <- rodar_bloco_regressao(d72c, o, endo, inst, sp[[sn]], fe_var = "code_state", cl_var = "CODAMC1872_1997")
      if (!is.null(r)) res04[[length(res04) + 1L]] <- r |> mutate(forma = "mudanca", ano_corte = cfg$yr, raio = cfg$rk, spec = sn, .before = 1)
    }
    r <- rodar_bloco_regressao(d72c, "log_popden10", endo, inst, paste(sp[[sn]], "ln_popden_censo1872", sep = " + "), fe_var = "code_state", cl_var = "CODAMC1872_1997")
    if (!is.null(r)) res04[[length(res04) + 1L]] <- r |> mutate(forma = "nivel_com_densidade1872", ano_corte = cfg$yr, raio = cfg$rk, spec = sn, .before = 1)
  }
}
tab04 <- bind_rows(res04); write_csv(tab04, file.path(out_dir, "04_mudancas_desde_1872.csv"))

# ---- TABELA 05: limites de plausivel exogeneidade (gamma em SD de Y por SD de Z) ----
cat("\nLimites de plausivel exogeneidade\n")
gamma_bounds <- function(df_in, outc, endo_v, inst_v, rhs_str, gseq, cl_var = "amc72_dom", fe_var = "code_state") {
  df <- filtrar_comum(df_in, c(outc, endo_v, inst_v, fe_var, cl_var, extrair_vars(rhs_str)))
  N <- nrow(df); G <- n_distinct(df[[cl_var]])
  W <- model.matrix(as.formula(sprintf("~ %s + factor(%s)", rhs_str, fe_var)), data = df); qW <- qr(W)
  y <- qr.resid(qW, df[[outc]]); d <- qr.resid(qW, df[[endo_v]]); z <- qr.resid(qW, df[[inst_v]])
  cl <- as.integer(factor(df[[cl_var]])); dfa <- (G / (G - 1)) * ((N - 1) / (N - qW$rank - 1))
  sdy <- sd(df[[outc]]); sdz <- sd(df[[inst_v]]); sdd <- sd(df[[endo_v]])
  map_dfr(gseq, function(g) {
    gam <- g * sdy / sdz
    b <- (sum(z * y) - gam * sum(z * z)) / sum(z * d)
    e <- y - gam * z - b * d
    se <- sqrt(dfa * sum(as.numeric(rowsum(z * e, cl))^2)) / abs(sum(z * d))
    tc <- qt(0.975, G - 1)
    tibble(outcome = outc, n_obs = N, n_clusters = G, gamma_sd = g, beta_std = b * sdd / sdy,
           lo_std = (b - tc * se) * sdd / sdy, hi_std = (b + tc * se) * sdd / sdy, p = 2 * pt(-abs(b / se), G - 1))
  })
}
gseq <- seq(0, 0.45, by = 0.05)
res05 <- list()
for (cfg in list(list(yr = 1920, rk = "10km", df = d20_1920), list(yr = 1950, rk = "10km", df = d20_1950))) {
  endo <- paste0("dens_real_", cfg$rk, "_", cfg$yr); inst <- paste0("dens_sint_", cfg$rk, "_", cfg$yr)
  muv <- paste0("mu_rail_", cfg$rk, "_", cfg$yr)
  b <- paste(ctrl_amc20_base, muv, "centrality", "tritimedensity", sep = " + ")
  for (o in c("ln_popden_2010", "tx_urb_2010", "ln_pibi_2010")) {
    res05[[length(res05) + 1L]] <- gamma_bounds(cfg$df, o, endo, inst, b, gseq) |> mutate(ano_corte = cfg$yr, raio = cfg$rk, spec = "S0_base", .before = 1)
  }
}
tab05 <- bind_rows(res05)
crit <- tab05 |> group_by(ano_corte, outcome) |> summarise(
  gamma_critico_sd = ifelse(any(lo_std <= 0 & hi_std >= 0), min(gamma_sd[lo_std <= 0 & hi_std >= 0]), NA_real_),
  .groups = "drop")
tab05 <- tab05 |> left_join(crit, by = c("ano_corte", "outcome"))
write_csv(tab05, file.path(out_dir, "05_limites_plausivel_exogeneidade.csv"))
cat("   gamma critico (SD de Y por SD de Z) em que o IC 95% inclui zero:\n"); print(crit)
cat("   Referencia: RF padronizada do placebo 1872 = 0.25 (escravizados), 0.43 (estrangeiros)\n")

# ---- TABELA 06: subamostras ----
cat("\nSubamostras\n")
res06 <- list()
for (cfg in list(list(yr = 1920, rk = "10km", df = d20_1920), list(yr = 1950, rk = "10km", df = d20_1950))) {
  endo <- paste0("dens_real_", cfg$rk, "_", cfg$yr); inst <- paste0("dens_sint_", cfg$rk, "_", cfg$yr)
  muv <- paste0("mu_rail_", cfg$rk, "_", cfg$yr)
  med_e <- median(cfg$df$c72_escrav_d72, na.rm = TRUE)
  subs <- list(todas = cfg$df,
               baixa_escravidao_1872 = cfg$df |> filter(c72_escrav_d72 <= med_e),
               sem_sede_1872 = cfg$df |> filter(has_seat72_any == 0L),
               semiarido_2022 = cfg$df |> filter(semiarido == 1))
  b <- paste(ctrl_amc20_base, muv, "centrality", "tritimedensity", sep = " + ")
  b <- if (TRUE) b
  for (sn in names(subs)) for (o in c("ln_popden_2010", "tx_urb_2010", "ln_pibi_2010")) {
    rhs <- if (sn == "semiarido_2022") sub("semiarido \\+ ", "", b) else b
    if (sn == "sem_sede_1872") rhs <- sub(" \\+ has_seat72_any", "", rhs)
    r <- rodar_bloco_regressao(subs[[sn]], o, endo, inst, rhs)
    if (!is.null(r)) res06[[length(res06) + 1L]] <- r |> mutate(subamostra = sn, ano_corte = cfg$yr, raio = cfg$rk, .before = 1)
  }
}
tab06 <- bind_rows(res06); write_csv(tab06, file.path(out_dir, "06_reponderacao_subamostras.csv"))
cat("   (balanceamento por entropia nao rodado: subamostras ja custam poder, F baixo)\n")

# ---- FIGURAS ----
th <- theme_minimal(base_size = 11) + theme(legend.position = "bottom")
f1 <- bind_rows(tab02 |> mutate(painel = spec)) |> filter(raio == "10km", spec %in% c("geo", "geo_aptidao"), label %in% c("% escravizados", "% estrangeiros", "% ocup. agricola", "ln Densidade 1872")) |>
  mutate(lo = rf_std_beta - 1.96 * rf_std_se, hi = rf_std_beta + 1.96 * rf_std_se) |>
  ggplot(aes(rf_std_beta, label, color = spec)) + geom_vline(xintercept = 0, linetype = 2) +
  geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(0.5)) + facet_wrap(~ano_corte) +
  labs(x = "RF padronizada (IC 95%)", y = NULL, color = NULL, title = "Placebo 1872: antes e depois de aptidao agricola") + th
ggsave(file.path(out_dir, "fig_mod6b_placebo_antes_depois.png"), f1, width = 10, height = 4.5, dpi = 150)
f2 <- tab03 |> filter(outcome %in% c("ln_popden_2010", "tx_urb_2010", "ln_pibi_2010")) |>
  mutate(lo = iv_std_beta - 1.96 * iv_std_se, hi = iv_std_beta + 1.96 * iv_std_se, corte = factor(ano_corte)) |>
  ggplot(aes(iv_std_beta, spec, color = corte)) + geom_vline(xintercept = 0, linetype = 2) +
  geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(0.5)) + facet_wrap(~outcome, scales = "free_x") +
  labs(x = "2SLS padronizado (IC 95%)", y = NULL, color = "Corte", title = "Efeitos com controles de 1872 e aptidao") + th
ggsave(file.path(out_dir, "fig_mod6b_efeitos_com_controles.png"), f2, width = 10, height = 5, dpi = 150)
f3 <- ggplot(tab05, aes(gamma_sd, beta_std)) + geom_hline(yintercept = 0, linetype = 2) +
  geom_ribbon(aes(ymin = lo_std, ymax = hi_std), alpha = 0.25) + geom_line() +
  geom_vline(xintercept = c(0.25, 0.43), linetype = 3, color = "red") +
  facet_grid(ano_corte ~ outcome, scales = "free_y") +
  labs(x = "gamma: efeito direto do LCP em Y (SD de Y por SD de Z)", y = "beta 2SLS padronizado", title = "Plausivel exogeneidade (linhas vermelhas: RF do placebo 1872 = 0,25 e 0,43)") + th
ggsave(file.path(out_dir, "fig_mod6b_limites_exogeneidade.png"), f3, width = 11, height = 5, dpi = 150)
cat("\n=== MODULO 6b CONCLUIDO ===\n")
