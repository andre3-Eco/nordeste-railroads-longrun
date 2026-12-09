# ==============================================================================
# MODULO 6 - SCRIPT 06: SECAS/ACUDES, PLACEBOS CENSO 1872 COMPLETO, FORCA MOTRIZ 1920
# Fontes 100% reais (ver 06a_extrair_e_integrar_fontes_externas.py). Sem dados sinteticos.
# Reaproveita funcoes/bases do Modulo 5 (linhas selecionadas de 05_*.R)
# ==============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(purrr)
  library(fixest); library(ggplot2); library(sf); library(stringr)
})
setwd("C:/Users/André Elias/Documents/Pesquisa (Ferrovias)")
proc_dir <- "01-dados/processados/revisao_pareceres"
ext_dir  <- file.path(proc_dir, "fontes_externas")
out_dir  <- "03-resultados/revisao_pareceres/modulo6"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
cat("=== INICIANDO MODULO 6 (06_controles_secas_placebos1872_e_forca_motriz1920.R) ===\n")

# ---- 0. Reaproveitar bases e funcoes do Modulo 5 (sem reexecutar suas regressoes) ----
src5 <- readLines("02-scripts/04-revisao_pareceres/05_mecanismos_dinamica_e_mediacao.R", encoding = "UTF-8")
eval(parse(text = src5[c(18:19, 33:130)]), envir = globalenv())   # set.seed, setwd, a20, a72, b1, cw20
eval(parse(text = src5[135:258]), envir = globalenv())            # helpers + ctrl_amc20_base
eval(parse(text = src5[485:623]), envir = globalenv())            # ols_fit_safe, seq_g_ponto, rodar_mediacao_bloco
stopifnot(nrow(a20) == 394L, nrow(a72) == 209L, nrow(b1) == 1794L)

norm_r <- function(x) {
  x <- iconv(as.character(x), to = "ASCII//TRANSLIT")
  x <- tolower(gsub("[^A-Za-z0-9 ]", " ", x))
  trimws(gsub("\\s+", " ", x))
}
ihs <- function(x) asinh(x)
cw_mun_amc20 <- cw20 |> select(code_muni, code_amc) |> distinct(code_muni, .keep_all = TRUE)
mun_geom <- readRDS(file.path(proc_dir, "geom_mun2010_ne_utm.rds")) |> st_transform(31984)

# ---- 1. ACUDES / BARRAGENS (ANA SNIRH + SNISB) -> municipio 2010 ----
cat("\n1. Acudes ANA/DNOCS -> municipios 2010\n")
ac <- read_csv(file.path(ext_dir, "acudes_ana_dnocs_ne_georef.csv"), show_col_types = FALSE)
ac_sf <- st_as_sf(ac, coords = c("lon", "lat"), crs = 4326) |> st_transform(31984)
ac_j <- suppressWarnings(st_join(ac_sf, mun_geom["code_muni"], join = st_intersects, left = TRUE))
ac_j <- ac_j |> st_drop_geometry() |> distinct(cod_snisb, nome, ano_construcao, .keep_all = TRUE)
n_ac_total <- nrow(ac); n_ac_in <- sum(!is.na(ac_j$code_muni))
cat(sprintf("   %d acudes lidos | %d dentro de municipios NE-2010 (%.1f%%)\n", n_ac_total, n_ac_in, 100 * n_ac_in / n_ac_total))
ac_mun <- ac_j |> filter(!is.na(code_muni)) |>
  group_by(code_muni) |>
  summarise(
    ac_all     = n(),
    ac_pre1920 = sum(!is.na(ano_construcao) & ano_construcao <= 1920),
    ac_pre1950 = sum(!is.na(ano_construcao) & ano_construcao <= 1950),
    ac_pos1950 = sum(!is.na(ano_construcao) & ano_construcao > 1950),
    ac_dnocs   = sum(is_dnocs == 1, na.rm = TRUE),
    ac_publico = sum(is_publico == 1, na.rm = TRUE),
    ac_cap_hm3 = sum(cap_hm3, na.rm = TRUE), .groups = "drop")

# ---- 2. SEMIARIDO 2005-2017 / SUDENE ----
sec <- read_csv(file.path(ext_dir, "politicas_secas_sudene_mun_ne.csv"), show_col_types = FALSE)

# ---- 3. CENSO 1872 COMPLETO -> municipio 2010 via sede municipal 1872 ----
cat("\n2. Censo 1872 completo -> municipios 2010 (sede IBGE 1872)\n")
c72 <- read_csv(file.path(ext_dir, "censo1872_ne_municipios.csv"), show_col_types = FALSE)
sede <- st_read(file.path(ext_dir, "ibge_1872", "03-sede municipal 1872.shp"), quiet = TRUE)
sede <- sede |> mutate(cod_uf = as.integer(substr(as.character(codigo), 1, 2)), nm = norm_r(nome)) |>
  filter(cod_uf %in% 21:29)
c72 <- c72 |> mutate(nm = norm_r(municipio_1872), cod_uf = as.integer(code_state))
match_idx <- rep(NA_integer_, nrow(c72)); match_tipo <- rep("sem_match", nrow(c72))
for (i in seq_len(nrow(c72))) {
  cand <- which(sede$cod_uf == c72$cod_uf[i])
  ex <- cand[sede$nm[cand] == c72$nm[i]]
  if (length(ex) >= 1) { match_idx[i] <- ex[1]; match_tipo[i] <- "exato"; next }
  if (length(cand) > 0) {
    d <- as.numeric(adist(c72$nm[i], sede$nm[cand]))
    if (min(d) <= 2) { match_idx[i] <- cand[which.min(d)]; match_tipo[i] <- "fuzzy<=2" }
  }
}
c72$sede_idx <- match_idx; c72$match_tipo <- match_tipo
cat("   Match censo 1872 x sede IBGE:\n"); print(table(c72$match_tipo))
pop_match_share <- sum(c72$pop_total_1872[!is.na(c72$sede_idx)]) / sum(c72$pop_total_1872)
cat(sprintf("   Populacao 1872 casada com sede: %.2f%%\n", 100 * pop_match_share))
sede_pts <- st_transform(sede, 31984)
pt_mun <- suppressWarnings(st_join(sede_pts[c(1)], mun_geom["code_muni"], join = st_intersects, left = TRUE))
pt_mun <- pt_mun |> st_drop_geometry() |> mutate(sede_idx = row_number()) |> select(sede_idx, code_muni) |>
  group_by(sede_idx) |> slice(1) |> ungroup()
c72m <- c72 |> filter(!is.na(sede_idx)) |> left_join(pt_mun, by = "sede_idx") |> filter(!is.na(code_muni))
cat(sprintf("   Paroquias com municipio-2010 atribuido: %d de %d\n", nrow(c72m), nrow(c72)))
c72_mun <- c72m |> group_by(code_muni) |>
  summarise(across(c(pop_total_1872, pop_escrav_1872, alfab_total_1872, esc_freq_6a15_1872, pop_6a15_1872,
                     pretos_pardos_1872, estrangeiros_1872, occ_agro_1872, occ_ind_com_1872, occ_lib_1872,
                     occ_ativos_1872), ~ sum(.x, na.rm = TRUE)), .groups = "drop")

derivar_72 <- function(d, area) {
  d |> mutate(
    ln_popden_censo1872 = ifelse(pop_total_1872 > 0, log(pop_total_1872 / area), NA_real_),
    c72_alfab    = 100 * alfab_total_1872 / pop_total_1872,
    c72_escrav   = 100 * pop_escrav_1872 / pop_total_1872,
    c72_esc6a15  = ifelse(pop_6a15_1872 > 0, 100 * esc_freq_6a15_1872 / pop_6a15_1872, NA_real_),
    c72_pretopar = 100 * pretos_pardos_1872 / pop_total_1872,
    c72_estrang  = 100 * estrangeiros_1872 / pop_total_1872,
    c72_occ_agro = ifelse(occ_ativos_1872 > 0, 100 * occ_agro_1872 / occ_ativos_1872, NA_real_),
    c72_occ_indcom = ifelse(occ_ativos_1872 > 0, 100 * occ_ind_com_1872 / occ_ativos_1872, NA_real_),
    c72_occ_lib  = ifelse(occ_ativos_1872 > 0, 100 * occ_lib_1872 / occ_ativos_1872, NA_real_))
}
c72_cols <- setdiff(names(c72_mun), "code_muni")

# ---- 4. FORCA MOTRIZ + ELETRIFICACAO 1920 (PDFs oficiais) -> AMC 1920 ----
cat("\n3. Forca motriz e eletrificacao 1920 -> AMC 1920\n")
fm <- read_csv(file.path(ext_dir, "censo1920_forca_motriz_ne_real.csv"), show_col_types = FALSE)
el <- read_csv(file.path(ext_dir, "censo1920_eletrificacao_ne_real.csv"), show_col_types = FALSE)
fm_amc <- fm |> inner_join(cw_mun_amc20, by = "code_muni") |> group_by(code_amc) |>
  summarise(across(c(estab_rurais_qp2, total_com_maquinas_qp2, fm_animal_1920, fm_hidraulica_1920,
                     fm_vapor_1920, fm_eletrica_1920, fm_outras_1920, fm_indeterminada_1920), ~ sum(.x, na.rm = TRUE)),
            n_mun_fm = n(), .groups = "drop")
el_amc <- el |> inner_join(cw_mun_amc20, by = "code_muni") |> group_by(code_amc) |>
  summarise(n_usinas_1920 = sum(n_usinas_eletricas_1920, na.rm = TRUE),
            hp_eletrica_1920 = sum(hp_eletrica_total_1920, na.rm = TRUE), .groups = "drop")
cat(sprintf("   fm: %d/%d muni com AMC | el: %d/%d\n", sum(fm$code_muni %in% cw_mun_amc20$code_muni), nrow(fm),
            sum(el$code_muni %in% cw_mun_amc20$code_muni), nrow(el)))

# ---- 5. ENRIQUECER BASES ----
agg_mun <- function(key) {
  b1 |> select(code_muni, area_mun_km2, all_of(key)) |>
    left_join(ac_mun, by = "code_muni") |> left_join(c72_mun, by = "code_muni") |>
    left_join(sec |> select(code_muni, semiarido_2005_2017, semiarido_2022_ibge), by = "code_muni") |>
    mutate(across(starts_with("ac_"), ~ replace_na(.x, 0))) |>
    group_by(across(all_of(key))) |>
    summarise(across(starts_with("ac_"), sum),
              semi0517_share = weighted.mean(semiarido_2005_2017, area_mun_km2, na.rm = TRUE),
              across(all_of(c72_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
}
b1k <- b1 |> left_join(cw_mun_amc20, by = "code_muni")
agg20 <- b1k |> select(code_muni, code_amc, area_mun_km2) |>
  left_join(ac_mun, by = "code_muni") |> left_join(c72_mun, by = "code_muni") |>
  left_join(sec |> select(code_muni, semiarido_2005_2017), by = "code_muni") |>
  mutate(across(starts_with("ac_"), ~ replace_na(.x, 0))) |> filter(!is.na(code_amc)) |>
  group_by(code_amc) |>
  summarise(across(starts_with("ac_"), sum),
            semi0517_share = weighted.mean(semiarido_2005_2017, area_mun_km2, na.rm = TRUE),
            across(all_of(c72_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
agg72 <- agg_mun("CODAMC1872_1997")

a20m <- a20 |> left_join(agg20, by = "code_amc") |> left_join(fm_amc, by = "code_amc") |> left_join(el_amc, by = "code_amc") |>
  derivar_72(a20$area_amc20_km2) |>
  mutate(
    n_usinas_1920 = replace_na(n_usinas_1920, 0), hp_eletrica_1920 = replace_na(hp_eletrica_1920, 0),
    ihs_ac_all = ihs(ac_all), ihs_ac_pre1920 = ihs(ac_pre1920), ihs_ac_pre1950 = ihs(ac_pre1950),
    ihs_ac_pos1950 = ihs(ac_pos1950), ihs_ac_dnocs = ihs(ac_dnocs), ihs_ac_publico = ihs(ac_publico),
    ihs_fm_vapor_1920 = ihs(fm_vapor_1920), ihs_fm_animal_1920 = ihs(fm_animal_1920),
    ihs_fm_hidr_1920 = ihs(fm_hidraulica_1920), ihs_fm_eletr_1920 = ihs(fm_eletrica_1920),
    ihs_fm_outras_1920 = ihs(fm_outras_1920), ihs_fm_total_1920 = ihs(total_com_maquinas_qp2),
    any_fm_vapor_1920 = as.numeric(fm_vapor_1920 > 0),
    prop_vapor_estab_1920 = ifelse(estab_rurais_qp2 > 0, 100 * fm_vapor_1920 / estab_rurais_qp2, NA_real_),
    ihs_hp_eletrica_1920 = ihs(hp_eletrica_1920), any_usina_1920 = as.numeric(n_usinas_1920 > 0),
    ln_popden_c72 = ln_popden_censo1872
  )
a72m <- a72 |> left_join(agg72, by = "CODAMC1872_1997") |>
  derivar_72(a72$area_amc72_km2) |>
  mutate(ihs_ac_all = ihs(ac_all))

# validacoes do censo 1872 e das fontes
cor72 <- suppressWarnings(cor(a72m$ln_popden_censo1872, a72m$log_popden72, use = "complete.obs"))
cat(sprintf("\n   cor(ln_popden_censo1872, log_popden72) em AMC72 = %.4f\n", cor72))
pop_ratio <- sum(a72m$pop_total_1872, na.rm = TRUE) / 4638560
cat(sprintf("   pop 1872 agregada em AMC72 / pop total NE censo = %.4f\n", pop_ratio))
saveRDS(a20m, file.path(proc_dir, "base_amc1920_painel_ne_mod6.rds"))
saveRDS(a72m, file.path(proc_dir, "base_amc1872_placebo_ne_mod6.rds"))
saveRDS(b1 |> left_join(ac_mun, by = "code_muni") |> left_join(sec, by = "code_muni") |>
          mutate(across(starts_with("ac_"), ~ replace_na(.x, 0))),
        file.path(proc_dir, "base_mun2010_ne_mod6.rds"))

# ---- TABELA 01: AUDITORIA ----
aud <- tibble(
  fonte = c("Acudes ANA/SNISB", "Acudes ANA/SNISB", "Acudes ANA/SNISB", "Semiarido IBGE 2005-2017", "Censo 1872 x sede IBGE",
            "Censo 1872 x sede IBGE", "Censo 1872 AMC72", "Forca motriz 1920 QP-II", "Forca motriz 1920 QP-II",
            "Forca motriz 1920 QP-II", "Instrumentos 1920 QP-I", "Eletrificacao 1920 liv6484", "Eletrificacao 1920 liv6484"),
  metrica = c("N acudes lidos", "N dentro de municipios NE 2010", "N com ano de construcao valido", "N municipios (semiarido=1)",
              "% paroquias casadas", "% populacao 1872 casada", "cor(ln_popden_censo1872, log_popden72)", "N municipios 1920 extraidos",
              "% com AMC 1920", "cor(estab_rurais, Dados1920.xlsx) / cor(commaquinas)", "cor(cominstruagra, Dados1920.xlsx) [ALERTA: QP-I nao usada nas regressoes]",
              "N municipios", "HP total NE"),
  valor = c(n_ac_total, n_ac_in, sum(!is.na(ac$ano_construcao)), sum(sec$semiarido_2005_2017 == 1, na.rm = TRUE),
            100 * mean(!is.na(c72$sede_idx)), 100 * pop_match_share, cor72, nrow(fm),
            100 * mean(fm$code_muni %in% cw_mun_amc20$code_muni),
            NA_real_, NA_real_, nrow(el), sum(el$hp_eletrica_total_1920, na.rm = TRUE)),
  nota = c("", "", "84% sem ano: contagens pre-1920/1950 sao limites inferiores", "", "", "", "validacao do crosswalk sede->mun2010->AMC72", "", "", "0.9869 / 0.9830 (log do 06a)", "0.8579 (log do 06a)", "", "")
)
write_csv(aud, file.path(out_dir, "01_auditoria_fontes_externas_mod6.csv"))

# ---- TABELA 02: PLACEBO CENSO 1872 ----
cat("\n4. Placebos Censo 1872 completo (AMC72)\n")
ctrl72_geo <- "log_rug_median + log_elev_median + log_prec_median + log_temp_median + log_area + log_dist_to_river + log_dist_to_coast + lat_z + lon_z + lat_z2 + lon_z2 + lat_lon_z"
a72m <- a72m |> mutate(semi0517_share = replace_na(semi0517_share, 0))
outs72 <- tibble(
  var = c("ln_popden_censo1872", "c72_alfab", "c72_escrav", "c72_esc6a15", "c72_pretopar", "c72_estrang",
          "c72_occ_agro", "c72_occ_indcom", "c72_occ_lib"),
  label = c("ln Densidade 1872 (censo)", "% alfabetizados 1872", "% escravizados 1872", "% 6-15 freq. escola 1872",
            "% pretos+pardos 1872", "% estrangeiros 1872", "% ocup. agricola 1872", "% ocup. industria/comercio 1872", "% ocup. liberais 1872"))
res02 <- list()
d72_clean <- a72m |> filter(had_rail_1872 == 0L)
for (cfg in list(list(yr = 1920, rk = "5km"), list(yr = 1950, rk = "5km"), list(yr = 1920, rk = "10km"), list(yr = 1950, rk = "10km"))) {
  endo <- paste0("dens_real_", cfg$rk, "_", cfg$yr); inst <- paste0("dens_sint_", cfg$rk, "_", cfg$yr)
  muv <- paste0("mu_rail_", cfg$rk, "_", cfg$yr)
  specs <- list(base = paste(ctrl72_geo, muv, "centrality_w", "tritimedensity_w", sep = " + "),
                com_semiarido = paste(ctrl72_geo, muv, "centrality_w", "tritimedensity_w", "semi0517_share", sep = " + "))
  for (sn in names(specs)) for (i in seq_len(nrow(outs72))) {
    r <- rodar_bloco_regressao(d72_clean, outs72$var[i], endo, inst, specs[[sn]], fe_var = "code_state", cl_var = "CODAMC1872_1997")
    if (!is.null(r)) res02[[length(res02) + 1L]] <- r |> mutate(label = outs72$label[i], ano_corte = cfg$yr, raio = cfg$rk, spec = sn, .before = 1)
  }
}
tab02 <- bind_rows(res02)
write_csv(tab02, file.path(out_dir, "02_placebo_censo1872_completo.csv"))
cat(sprintf("   tab02: %d linhas\n", nrow(tab02)))

# ---- TABELA 03: SECAS / ACUDES / DNOCS ----
cat("\n5. Controles de politica das secas (semiarido 2005-17, acudes, DNOCS)\n")
a20m <- a20m |> mutate(semi0517_share = replace_na(semi0517_share, 0))
d20_1920 <- a20m |> filter(is_any_rail_node_1920 == 0L)
d20_1950 <- a20m |> filter(is_any_rail_node_1950 == 0L)
outs03 <- c("ihs_commaquinas_1920", "taxa_alfab_15a_1920", "ihs_fabeofi_1920", "ln_pibi_2010", "ln_pib_pc_2010", "ln_popden_2010", "tx_urb_2010")
res03 <- list()
for (cfg in list(list(yr = 1920, rk = "10km", df = d20_1920), list(yr = 1950, rk = "10km", df = d20_1950))) {
  endo <- paste0("dens_real_", cfg$rk, "_", cfg$yr); inst <- paste0("dens_sint_", cfg$rk, "_", cfg$yr)
  muv <- paste0("mu_rail_", cfg$rk, "_", cfg$yr)
  base_rhs <- paste(ctrl_amc20_base, muv, "centrality", "tritimedensity", sep = " + ")
  specs <- list(
    S0_base_semiarido2022 = base_rhs,
    S1_semiarido2005_17   = paste(base_rhs, "semi0517_share", sep = " + "),
    S2_acudes_pre         = paste(base_rhs, "semi0517_share", if (cfg$yr == 1920) "ihs_ac_pre1920" else "ihs_ac_pre1950", sep = " + "),
    S3_acudes_dnocs_todos = paste(base_rhs, "semi0517_share", "ihs_ac_all", "ihs_ac_dnocs", sep = " + ")
  )
  for (sn in names(specs)) for (o in outs03) {
    r <- rodar_bloco_regressao(cfg$df, o, endo, inst, specs[[sn]])
    if (!is.null(r)) res03[[length(res03) + 1L]] <- r |> mutate(ano_corte = cfg$yr, raio = cfg$rk, spec = sn, bloco = "robustez", .before = 1)
  }
  # ferrovia causou acudes? (descritivo: acudes pos-tratamento nao entram como controle)
  for (o in c("ihs_ac_pre1920", "ihs_ac_pre1950", "ihs_ac_pos1950", "ihs_ac_dnocs", "ihs_ac_all")) {
    r <- rodar_bloco_regressao(cfg$df, o, endo, inst, paste(base_rhs, "semi0517_share", sep = " + "))
    if (!is.null(r)) res03[[length(res03) + 1L]] <- r |> mutate(ano_corte = cfg$yr, raio = cfg$rk, spec = "S1_semiarido2005_17", bloco = "ferrovia_causa_acudes", .before = 1)
  }
}
tab03 <- bind_rows(res03)
write_csv(tab03, file.path(out_dir, "03_obras_secas_acudes_dnocs_sudene.csv"))
cat(sprintf("   tab03: %d linhas\n", nrow(tab03)))

# ---- TABELA 04: FORCA MOTRIZ E ELETRIFICACAO 1920 ----
cat("\n6. Forca motriz/eletrificacao 1920\n")
outs04 <- tibble(
  var = c("ihs_fm_vapor_1920", "any_fm_vapor_1920", "prop_vapor_estab_1920", "ihs_fm_animal_1920", "ihs_fm_hidr_1920",
          "ihs_fm_eletr_1920", "ihs_fm_outras_1920", "ihs_fm_total_1920", "ihs_hp_eletrica_1920", "any_usina_1920"),
  label = c("IHS estab. c/ vapor", "Dummy algum vapor", "% estab. rurais c/ vapor", "IHS estab. c/ tracao animal",
            "IHS estab. c/ forca hidraulica", "IHS estab. c/ eletricidade (rural)", "IHS estab. c/ outras forcas",
            "IHS estab. c/ alguma maquina motriz", "IHS HP eletrico instalado (usinas)", "Dummy usina eletrica"))
ctrl72_20 <- "c72_alfab + c72_escrav + ln_popden_c72"
res04 <- list()
for (cfg in list(list(yr = 1920, rk = "10km", df = d20_1920), list(yr = 1920, rk = "5km", df = d20_1920),
                 list(yr = 1950, rk = "10km", df = d20_1950))) {
  endo <- paste0("dens_real_", cfg$rk, "_", cfg$yr); inst <- paste0("dens_sint_", cfg$rk, "_", cfg$yr)
  muv <- paste0("mu_rail_", cfg$rk, "_", cfg$yr)
  base_rhs <- paste(ctrl_amc20_base, muv, "centrality", "tritimedensity", sep = " + ")
  specs <- list(BH2 = base_rhs, BH2_pre1872 = paste(base_rhs, ctrl72_20, sep = " + "))
  for (sn in names(specs)) for (i in seq_len(nrow(outs04))) {
    r <- rodar_bloco_regressao(cfg$df, outs04$var[i], endo, inst, specs[[sn]])
    if (!is.null(r)) res04[[length(res04) + 1L]] <- r |> mutate(label = outs04$label[i], ano_corte = cfg$yr, raio = cfg$rk, spec = sn, .before = 1)
  }
}
tab04 <- bind_rows(res04)
write_csv(tab04, file.path(out_dir, "04_forca_motriz_e_eletrificacao_1920.csv"))
cat(sprintf("   tab04: %d linhas\n", nrow(tab04)))

# ---- TABELA 05: MEDIACAO (Seq-G, B=1000) ----
cat("\n7. Mediacao Seq-G com vapor/eletricidade 1920 e acudes\n")
blocos6 <- list(
  list(nome = "M6_Vapor_Eletricidade_1920", m = c("ihs_fm_vapor_1920", "ihs_hp_eletrica_1920"), zpost = c("ln_popden_1920")),
  list(nome = "M7_Acudes_DNOCS_pre1950", m = c("ihs_ac_pre1950", "ihs_ac_dnocs"), zpost = c("ln_popden_1920")),
  list(nome = "M8_Vapor_Eletr_Acudes", m = c("ihs_fm_vapor_1920", "ihs_hp_eletrica_1920", "ihs_ac_pre1950", "ihs_ac_dnocs"), zpost = c("ln_popden_1920"))
)
outs05 <- c("ln_pibi_2010", "ln_pib_2010", "ln_popden_2010", "log_lights_median_w")
res05 <- list()
for (cfg in list(list(yr = 1950L, rk = "10km", df = d20_1950), list(yr = 1920L, rk = "10km", df = d20_1920))) {
  endo <- paste0("dens_real_", cfg$rk, "_", cfg$yr); inst <- paste0("dens_sint_", cfg$rk, "_", cfg$yr)
  muv <- paste0("mu_rail_", cfg$rk, "_", cfg$yr)
  rhs_b <- paste(ctrl_amc20_base, muv, "centrality", "tritimedensity", "semi0517_share", sep = " + ")
  for (o in outs05) for (bl in blocos6) {
    tb <- rodar_mediacao_bloco(cfg$df, o, endo, inst, rhs_b, fe_var = "code_state", cl_var = "amc72_dom",
                               bloco_nome = bl$nome, m_vars = bl$m, zpost_vars = bl$zpost, B_boot = 1000L, seed_val = 20261208L)
    res05[[length(res05) + 1L]] <- tb |> mutate(ano_corte = cfg$yr, raio = cfg$rk, .before = 1)
  }
}
tab05 <- bind_rows(res05)
chk_alg <- max(abs(tab05$rf_total - tab05$rf_acde - tab05$rf_mediado), abs(tab05$iv_total - tab05$iv_acde - tab05$iv_mediado), na.rm = TRUE)
cat(sprintf("   max |Total - ACDE - Mediado| = %.2e\n", chk_alg))
write_csv(tab05, file.path(out_dir, "05_mediacao_com_vapor1920_e_acudes.csv"))

# ---- FIGURAS ----
theme_m6 <- theme_minimal(base_size = 11) + theme(legend.position = "bottom")
f1 <- tab02 |> filter(raio == "10km", spec == "base") |>
  mutate(lo = rf_std_beta - 1.96 * rf_std_se, hi = rf_std_beta + 1.96 * rf_std_se, corte = paste0("Instrumento ", ano_corte)) |>
  ggplot(aes(x = rf_std_beta, y = reorder(label, rf_std_beta), color = corte)) +
  geom_vline(xintercept = 0, linetype = 2) + geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(0.5)) +
  labs(x = "Forma reduzida padronizada (IC 95%, cluster AMC72)", y = NULL, color = NULL,
       title = "Placebo: instrumento LCP vs. Censo de 1872 (pre-ferrovia)") + theme_m6
ggsave(file.path(out_dir, "fig_mod6_placebos_censo1872.png"), f1, width = 9, height = 5.5, dpi = 150)

f2 <- tab03 |> filter(bloco == "robustez", ano_corte == 1950, outcome %in% c("ln_pibi_2010", "ln_pib_pc_2010", "ln_popden_2010", "tx_urb_2010")) |>
  mutate(lo = iv_std_beta - 1.96 * iv_std_se, hi = iv_std_beta + 1.96 * iv_std_se) |>
  ggplot(aes(x = iv_std_beta, y = spec, color = spec)) + geom_vline(xintercept = 0, linetype = 2) +
  geom_pointrange(aes(xmin = lo, xmax = hi), show.legend = FALSE) + facet_wrap(~outcome, scales = "free_x") +
  labs(x = "2SLS padronizado, corte 1950, 10 km (IC 95%)", y = NULL, title = "Robustez a semiarido 2005-17 e acudes/DNOCS") + theme_m6
ggsave(file.path(out_dir, "fig_mod6_secas_acudes_dnocs.png"), f2, width = 10, height = 6, dpi = 150)

f3 <- tab04 |> filter(raio == "10km", ano_corte == 1920, spec %in% c("BH2", "BH2_pre1872")) |>
  mutate(lo = iv_std_beta - 1.96 * iv_std_se, hi = iv_std_beta + 1.96 * iv_std_se) |>
  ggplot(aes(x = iv_std_beta, y = reorder(label, iv_std_beta), color = spec)) + geom_vline(xintercept = 0, linetype = 2) +
  geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(0.5)) +
  labs(x = "2SLS padronizado (IC 95%, cluster AMC72)", y = NULL, color = NULL,
       title = "Forca motriz e eletrificacao em 1920 (Censo, PDFs oficiais)") + theme_m6
ggsave(file.path(out_dir, "fig_mod6_forca_motriz_1920.png"), f3, width = 9, height = 5.5, dpi = 150)

cat("\n=== MODULO 6 CONCLUIDO ===\n")
