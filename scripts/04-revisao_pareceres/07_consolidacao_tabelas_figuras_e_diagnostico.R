# ==============================================================================
# MODULO 7 - SCRIPT 07: CONSOLIDACAO DE TABELAS (CSV + LATEX), FIGURAS FINAIS,
# AUDITORIA CORRIGIDA DO CENSO 1920 E DIAGNOSTICO "ANTES VS. DEPOIS"
# Fontes 100% reais consolidadas dos Modulos 1 a 6b. Zero dados sinteticos.
# ==============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(purrr)
  library(stringr); library(fixest); library(ggplot2); library(patchwork)
})

setwd("C:/Users/André Elias/Documents/Pesquisa (Ferrovias)")
proc_dir <- "01-dados/processados/revisao_pareceres"
ext_dir  <- file.path(proc_dir, "fontes_externas")
res_root <- "03-resultados/revisao_pareceres"
out_dir  <- file.path(res_root, "modulo7")
csv_dir  <- file.path(out_dir, "tabelas_csv")
tex_dir  <- file.path(out_dir, "tabelas_tex")
fig_dir  <- file.path(out_dir, "figuras")
for (d in c(out_dir, csv_dir, tex_dir, fig_dir)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

cat("=== INICIANDO MODULO 7 (07_consolidacao_tabelas_figuras_e_diagnostico.R) ===\n")

# ---- 0. REAPROVEITAR BASES E FUNCOES ECONOMETRICAS DO MODULO 5 ----
src5 <- readLines("02-scripts/04-revisao_pareceres/05_mecanismos_dinamica_e_mediacao.R", encoding = "UTF-8")
eval(parse(text = src5[c(18:19, 33:130)]), envir = globalenv())   # set.seed, setwd, a20, a72, b1, cw20
eval(parse(text = src5[135:258]), envir = globalenv())            # extrair_vars, rodar_bloco_regressao, ctrl_amc20_base

# ==============================================================================
# PASSO 1A: AUDITORIA CORRIGIDA DO CENSO 1920 (ZEROS ESPURIOS vs Dados1920.xlsx)
# ==============================================================================
cat("\n1. Reestimando adocao tecnologica 1920 com base auditada (Dados1920.xlsx) vs base antiga...\n")

a20m <- readRDS(file.path(proc_dir, "base_amc1920_painel_ne_mod6.rds"))
fm   <- read_csv(file.path(ext_dir, "censo1920_forca_motriz_ne_real.csv"), show_col_types = FALSE)
cw   <- read_csv("01-dados/processados/amc_1920/amc_map_1920.csv", show_col_types = FALSE)

# Parser explicito para tokens nao numericos documentados ('-' = zero)
parse_xl_clean <- function(x) {
  s <- trimws(as.character(x))
  s[s %in% c("-", "—", "", "NA")] <- "0"
  suppressWarnings(as.numeric(s))
}

fm_clean <- fm |>
  mutate(
    xl_estab_n = parse_xl_clean(xl_estab),
    xl_maq_n   = parse_xl_clean(xl_commaquinas),
    xl_inst_n  = parse_xl_clean(xl_cominstruagra)
  )

stopifnot(
  sum(is.na(fm_clean$xl_estab_n) & !is.na(fm_clean$xl_estab)) == 0L,
  sum(is.na(fm_clean$xl_maq_n)   & !is.na(fm_clean$xl_commaquinas)) == 0L,
  sum(is.na(fm_clean$xl_inst_n)  & !is.na(fm_clean$xl_cominstruagra)) == 0L
)

xl_amc <- fm_clean |>
  inner_join(cw |> select(code_muni, code_amc) |> distinct(code_muni, .keep_all = TRUE), by = "code_muni") |>
  group_by(code_amc) |>
  summarise(
    xl_estab_1920        = sum(xl_estab_n, na.rm = TRUE),
    xl_commaquinas_1920  = sum(xl_maq_n, na.rm = TRUE),
    xl_cominstruagra_1920 = sum(xl_inst_n, na.rm = TRUE),
    .groups = "drop"
  )

a20_aud <- a20m |>
  left_join(xl_amc, by = "code_amc") |>
  mutate(
    ihs_xl_commaquinas_1920  = asinh(xl_commaquinas_1920),
    any_xl_maquinas_1920     = ifelse(is.finite(xl_commaquinas_1920), as.numeric(xl_commaquinas_1920 > 0), NA_real_),
    prop_xl_maquinas_1920    = ifelse(xl_estab_1920 > 0, 100 * xl_commaquinas_1920 / xl_estab_1920, NA_real_),
    ihs_xl_cominstruagra_1920 = asinh(xl_cominstruagra_1920),
    any_xl_instru_1920       = ifelse(is.finite(xl_cominstruagra_1920), as.numeric(xl_cominstruagra_1920 > 0), NA_real_),
    prop_xl_instru_1920      = ifelse(xl_estab_1920 > 0, 100 * xl_cominstruagra_1920 / xl_estab_1920, NA_real_),
    ihs_xl_estab_1920        = asinh(xl_estab_1920)
  )

cat(sprintf("   Zeros em AMC20 (N=%d matched): antiga commaquinas=%d vs xl=%d | antiga cominstruagra=%d vs xl=%d\n",
            sum(!is.na(a20_aud$xl_commaquinas_1920)),
            sum(a20_aud$commaquinas == 0, na.rm = TRUE), sum(a20_aud$xl_commaquinas_1920 == 0, na.rm = TRUE),
            sum(a20_aud$cominstruagra == 0, na.rm = TRUE), sum(a20_aud$xl_cominstruagra_1920 == 0, na.rm = TRUE)))

aud_vars <- tibble(
  var = c("ihs_commaquinas_1920", "ihs_xl_commaquinas_1920", "ihs_fm_total_1920",
          "any_maquinas_1920", "any_xl_maquinas_1920",
          "prop_estab_maquinas_1920", "prop_xl_maquinas_1920",
          "ihs_cominstruagra_1920", "ihs_xl_cominstruagra_1920",
          "any_instru_1920", "any_xl_instru_1920",
          "prop_estab_instru_1920", "prop_xl_instru_1920"),
  fonte = c("Base Antiga (outcomes_censo_1920)", "Auditada (Dados1920.xlsx)", "PDF Oficial (liv6459 QP-II)",
            "Base Antiga (outcomes_censo_1920)", "Auditada (Dados1920.xlsx)",
            "Base Antiga (outcomes_censo_1920)", "Auditada (Dados1920.xlsx)",
            "Base Antiga (outcomes_censo_1920)", "Auditada (Dados1920.xlsx)",
            "Base Antiga (outcomes_censo_1920)", "Auditada (Dados1920.xlsx)",
            "Base Antiga (outcomes_censo_1920)", "Auditada (Dados1920.xlsx)"),
  desfecho = c("IHS Estab. c/ Maquinario", "IHS Estab. c/ Maquinario", "IHS Estab. c/ Maquinario",
               "Dummy Algum Maquinario", "Dummy Algum Maquinario",
               "% Estab. c/ Maquinario", "% Estab. c/ Maquinario",
               "IHS Estab. c/ Instrumentos Agrarios", "IHS Estab. c/ Instrumentos Agrarios",
               "Dummy Instrumentos Agrarios", "Dummy Instrumentos Agrarios",
               "% Estab. c/ Instrumentos Agrarios", "% Estab. c/ Instrumentos Agrarios")
)

d20_aud_1920 <- a20_aud |> filter(is_any_rail_node_1920 == 0L)
d20_aud_1950 <- a20_aud |> filter(is_any_rail_node_1950 == 0L)

res_aud <- list()
for (cfg in list(
  list(yr = 1920L, rk = "10km", df = d20_aud_1920),
  list(yr = 1920L, rk = "5km",  df = d20_aud_1920),
  list(yr = 1950L, rk = "10km", df = d20_aud_1950)
)) {
  endo <- paste0("dens_real_", cfg$rk, "_", cfg$yr)
  inst <- paste0("dens_sint_", cfg$rk, "_", cfg$yr)
  muv  <- paste0("mu_rail_", cfg$rk, "_", cfg$yr)
  rhs  <- paste(ctrl_amc20_base, muv, "centrality", "tritimedensity", sep = " + ")
  for (i in seq_len(nrow(aud_vars))) {
    r <- rodar_bloco_regressao(cfg$df, aud_vars$var[i], endo, inst, rhs)
    if (!is.null(r)) {
      res_aud[[length(res_aud) + 1L]] <- r |>
        mutate(ano_corte = cfg$yr, raio = cfg$rk, spec = "BH2_AMC20",
               fonte = aud_vars$fonte[i], desfecho = aud_vars$desfecho[i], .before = 1)
    }
  }
}
tab_aud <- bind_rows(res_aud)
write_csv(tab_aud, file.path(csv_dir, "00_auditoria_zeros_censo1920_corrigida.csv"))
cat(sprintf("   ✓ Salva auditoria 1920: %d linhas em 00_auditoria_zeros_censo1920_corrigida.csv\n", nrow(tab_aud)))

# ==============================================================================
# HELPERS PARA FORMATACAO E ESCRITA DE TABELAS LATEX (booktabs limpo)
# ==============================================================================
fmt_num <- function(x, d = 3) {
  ifelse(is.na(x) | !is.finite(x), "---", sprintf(paste0("%.", d, "f"), x))
}
fmt_p <- function(p) {
  ifelse(is.na(p) | !is.finite(p), "---", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}
fmt_stars <- function(p) {
  ifelse(is.na(p) | !is.finite(p), "",
         ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", ""))))
}
fmt_coef_p <- function(est, p, d = 3) {
  ifelse(is.na(est) | !is.finite(est), "---", paste0(sprintf(paste0("%.", d, "f"), est), fmt_stars(p)))
}
esc_tex <- function(x) {
  x <- as.character(x)
  x <- gsub("\\\\", "\\\\textbackslash{}", x)
  x <- gsub("&", "\\\\&", x, fixed = TRUE)
  x <- gsub("%", "\\\\%", x, fixed = TRUE)
  x <- gsub("_", "\\\\_", x, fixed = TRUE)
  x <- gsub("#", "\\\\#", x, fixed = TRUE)
  x
}

write_tex_table <- function(df_raw, caption, label, notes, path, align = NULL, panel_col = NULL) {
  nc <- ncol(df_raw)
  if (is.null(align)) align <- paste0("l", paste(rep("c", nc - 1L), collapse = ""))
  cols_show <- if (!is.null(panel_col)) setdiff(names(df_raw), panel_col) else names(df_raw)
  if (!is.null(panel_col)) align <- paste0("l", paste(rep("c", length(cols_show) - 1L), collapse = ""))

  hdr <- paste(esc_tex(cols_show), collapse = " & ")
  lines <- c(
    "\\begin{table}[htbp]",
    "\\centering",
    sprintf("\\caption{%s}", caption),
    sprintf("\\label{%s}", label),
    "\\tablefont",
    "\\standardtablespacing",
    sprintf("\\begin{tabular}{%s}", align),
    "\\toprule",
    paste0(hdr, " \\\\"),
    "\\midrule"
  )

  cur_panel <- NULL
  for (i in seq_len(nrow(df_raw))) {
    if (!is.null(panel_col)) {
      pv <- as.character(df_raw[[panel_col]][i])
      if (is.null(cur_panel) || pv != cur_panel) {
        if (!is.null(cur_panel)) lines <- c(lines, "\\midrule")
        lines <- c(lines, sprintf("\\multicolumn{%d}{l}{\\textit{%s}} \\\\", length(cols_show), esc_tex(pv)))
        cur_panel <- pv
      }
    }
    vals <- vapply(cols_show, function(cn) {
      v <- df_raw[[cn]][i]
      if (is.na(v)) return("---")
      esc_tex(as.character(v))
    }, character(1))
    lines <- c(lines, paste0(paste(vals, collapse = " & "), " \\\\"))
  }

  lines <- c(
    lines,
    "\\bottomrule",
    "\\end{tabular}",
    "\\vspace{2pt}",
    sprintf("\\begin{minipage}{0.96\\linewidth}\\tablenotefont\\textit{Notes:} %s\\end{minipage}", notes),
    "\\end{table}"
  )
  writeLines(lines, path, useBytes = FALSE)
}

# ==============================================================================
# PASSO 1B: CARREGAR OUTPUTS DOS MODULOS 2-6b E GERAR TABELAS 01..06
# ==============================================================================
cat("\n2. Consolidando Tabelas 01 a 06 (CSV e LaTeX)...\n")

m2_step <- read_csv(file.path(res_root, "modulo2/01_stepwise_mun2010.csv"), show_col_types = FALSE)
m2_plac <- read_csv(file.path(res_root, "modulo2/03_placebos_espaciais_lcp_sem_trilho.csv"), show_col_types = FALSE)
m2_p72  <- read_csv(file.path(res_root, "modulo2/04_placebo_temporal_1872.csv"), show_col_types = FALSE)

m3_iv   <- read_csv(file.path(res_root, "modulo3/02_estimacoes_recentered_iv_mun2010.csv"), show_col_types = FALSE)
m3_ri   <- read_csv(file.path(res_root, "modulo3/03_randomization_inference_resumo.csv"), show_col_types = FALSE)
m3_p72  <- read_csv(file.path(res_root, "modulo3/04_placebo_1872_com_mu_rail.csv"), show_col_types = FALSE)

m4_inf  <- read_csv(file.path(res_root, "modulo4/01_comparacao_inferencia_rf_e_2sls.csv"), show_col_types = FALSE)
m4_spl  <- read_csv(file.path(res_root, "modulo4/02_splines_conley_kelly_e_gam.csv"), show_col_types = FALSE)
m4_mat  <- read_csv(file.path(res_root, "modulo4/04_calibracao_ruido_matern_kelly.csv"), show_col_types = FALSE)

m5_tec  <- read_csv(file.path(res_root, "modulo5/01_mecanismos_tecnologia_1920.csv"), show_col_types = FALSE)
m5_d72  <- read_csv(file.path(res_root, "modulo5/02_dinamica_amc1872_1872_2010.csv"), show_col_types = FALSE)
m5_d20  <- read_csv(file.path(res_root, "modulo5/03_dinamica_censo_a_censo_amc1920.csv"), show_col_types = FALSE)
m5_m20  <- read_csv(file.path(res_root, "modulo5/05_mediacao_sequential_g_amc1920.csv"), show_col_types = FALSE)
m5_m10  <- read_csv(file.path(res_root, "modulo5/06_mediacao_sequential_g_mun2010.csv"), show_col_types = FALSE)

m6_p72  <- read_csv(file.path(res_root, "modulo6/02_placebo_censo1872_completo.csv"), show_col_types = FALSE)
m6_sec  <- read_csv(file.path(res_root, "modulo6/03_obras_secas_acudes_dnocs_sudene.csv"), show_col_types = FALSE)
m6_fm   <- read_csv(file.path(res_root, "modulo6/04_forca_motriz_e_eletrificacao_1920.csv"), show_col_types = FALSE)
m6_med  <- read_csv(file.path(res_root, "modulo6/05_mediacao_com_vapor1920_e_acudes.csv"), show_col_types = FALSE)

m6b_p72 <- read_csv(file.path(res_root, "modulo6b/02_placebo_1872_com_controles.csv"), show_col_types = FALSE)
m6b_efe <- read_csv(file.path(res_root, "modulo6b/03_efeito_com_controles_1872.csv"), show_col_types = FALSE)
m6b_mud <- read_csv(file.path(res_root, "modulo6b/04_mudancas_desde_1872.csv"), show_col_types = FALSE)
m6b_lim <- read_csv(file.path(res_root, "modulo6b/05_limites_plausivel_exogeneidade.csv"), show_col_types = FALSE)
m6b_sub <- read_csv(file.path(res_root, "modulo6b/06_reponderacao_subamostras.csv"), show_col_types = FALSE)

out6_labels <- c(
  ln_popden_2010    = "Log Pop. Density (2010)",
  ln_pib_2010       = "Log Total GDP (2010)",
  ln_pib_pc_2010    = "Log GDP per Capita (2010)",
  log_lights_median = "Log Nighttime Lights (2010)",
  ln_pibi_2010      = "Log Industrial GVA (2010)",
  ln_pibse_2010     = "Log Services GVA (2010)"
)
outs6 <- names(out6_labels)

# ---- TABELA 01: Antes vs. Depois Principal (Mun 2010) ----
t1_rows <- list()
for (ov in outs6) {
  g2 <- function(sp) m2_step |> filter(ano_corte == 1950, spec == sp, outcome == ov) |> slice(1)
  g3 <- function(yr, rk, sp = "BH2_Ctrl_Ambos") m3_iv |> filter(ano_corte == yr, raio == rk, spec == sp, outcome == ov) |> slice(1)
  gri <- function(yr, rk) m3_ri |> filter(ano_corte == yr, raio == rk, outcome == ov) |> slice(1)
  g4 <- function(rk) m4_inf |> filter(ano_corte == 1950, raio == rk, spec == "BH2", outcome == ov) |> slice(1)
  gspl <- m4_spl |> filter(ano_corte == 1950, raio == "10km", metodo_spline == "GAM_ThinPlate_k30", outcome == ov) |> slice(1)

  s1 <- g2("S1_SemPontas_FE"); s2 <- g2("S2_SemPontas_Geo"); s4 <- g2("S4_Limpa_SemSedes72_Geo"); s6 <- g2("S6_Limpa_Completa_MuleRoads")
  b3_5  <- g3(1950, "5km"); b3_10 <- g3(1950, "10km"); b3_20 <- g3(1920, "10km")
  ri_5  <- gri(1950, "5km"); ri_10 <- gri(1950, "10km"); ri_20 <- gri(1920, "10km")
  r4_10 <- g4("10km")

  t1_rows[[length(t1_rows) + 1L]] <- tibble(
    Outcome = out6_labels[[ov]],
    `S1 FE (5km, 1950)`        = sprintf("%s (%.3f)", fmt_coef_p(s1$iv_coef, s1$iv_pval, 2), s1$iv_se),
    `S2 +Geo (5km, 1950)`      = sprintf("%s (%.3f)", fmt_coef_p(s2$iv_coef, s2$iv_pval, 2), s2$iv_se),
    `S4 Clean Nodes (5km)`     = sprintf("%s (%.3f)", fmt_coef_p(s4$iv_coef, s4$iv_pval, 2), s4$iv_se),
    `S6 +MuleRoads (5km)`      = sprintf("%s (%.3f)", fmt_coef_p(s6$iv_coef, s6$iv_pval, 2), s6$iv_se),
    `BH2 1950 (5km) [RI p]`    = sprintf("%s [%.3f]", fmt_coef_p(b3_5$iv_coef, b3_5$iv_pval, 2), ri_5$p_ri_twosided_tstat),
    `BH2 1950 (10km) [RI p]`   = sprintf("%s [%.3f]", fmt_coef_p(b3_10$iv_coef, b3_10$iv_pval, 2), ri_10$p_ri_twosided_tstat),
    `AR-SCPC p (10km)`         = fmt_p(r4_10$ar_scpc03_p0),
    `GAM k30 RF p (10km)`      = fmt_p(gspl$rf_p_cl),
    `BH2 1920 (10km) [RI p]`   = sprintf("%s [%.3f]", fmt_coef_p(b3_20$iv_coef, b3_20$iv_pval, 2), ri_20$p_ri_twosided_tstat)
  )
}
tab01 <- bind_rows(t1_rows)
write_csv(tab01, file.path(csv_dir, "tab01_antes_vs_depois_principal.csv"))
write_tex_table(
  tab01,
  caption = "Stepwise Sensitivity and Methodological Revision: Long-Run Municipal Outcomes (Northeast Brazil, 1950 and 1920 Cutoffs)",
  label   = "tab:mod7_antes_depois",
  notes   = "2SLS estimates at the 2010 municipality level (N = 1,450 for 1920 cutoff; N = 1,430--1,431 for 1950 cutoff; S1--S2 N = 1,680--1,683). S1 includes state FE only; S2 adds geography and lat/lon polynomial; S4 excludes all rail endpoints, junctions, and 1872 parish seats; S6 adds centrality and 1872 mule-road density. BH2 adds Borusyak-Hull expected rail density (1,000 simulated 1.8\\% slope LCP networks). Standard errors clustered by 1872 AMC in parentheses; two-sided randomization-inference t-stat p-values (1,000 draws) in brackets. AR-SCPC p reports Anderson-Rubin p-values under Muller-Watson (2022/2023) SCPC (q=0.03). GAM k30 RF p includes thin-plate spatial splines (k=30). * p<0.10, ** p<0.05, *** p<0.01.",
  path    = file.path(tex_dir, "tab01_antes_vs_depois_principal.tex")
)

# ---- TABELA 02: Placebos espaciais, Censo 1872, Crescimento e Plausivel Exogeneidade ----
p2a <- m2_plac |>
  filter(outcome == "ln_popden_2010", especificacao %in% c("P1_Apenas_FE_UF", "P3_Completa")) |>
  mutate(
    Panel = "Panel A: Spatial Placebos on 2010 Log Pop. Density (Mun 2010)",
    Test = paste0(placebo_tipo, " (", especificacao, ")"),
    Cutoff = "1950 / Unconnected",
    N = as.character(n_obs),
    F_KP = "---",
    Est_Std = fmt_coef_p(coef, pval, 3),
    SE_Cluster = fmt_num(se, 3),
    p_Cluster = fmt_p(pval),
    p_Conley_or_AR = "---"
  ) |>
  select(Panel, Test, Cutoff, N, F_KP, Est_Std, SE_Cluster, p_Cluster, p_Conley_or_AR)

p2b_sel <- c("ln Densidade 1872", "% escravizados", "% estrangeiros", "% ocup. agricola", "% alfabetizados", "% ocup. ind/com")
p2b <- m6b_p72 |>
  filter(label %in% p2b_sel, spec %in% c("geo", "geo_aptidao_semiarido")) |>
  mutate(
    Panel = "Panel B: Pre-Rail 1872 Census Balance Placebo (Reduced Form, Standardized, AMC 1872)",
    Test = sprintf("%s [%s]", label, ifelse(spec == "geo", "Geo+Mu+Mule", "+Suitab.+Semiarid")),
    Cutoff = paste0(ano_corte, " (10km)"),
    N = as.character(n_obs),
    F_KP = fmt_num(fs_fstat_kp, 2),
    Est_Std = fmt_coef_p(rf_std_beta, rf_p_cl, 3),
    SE_Cluster = fmt_num(rf_std_se, 3),
    p_Cluster = fmt_p(rf_p_cl),
    p_Conley_or_AR = fmt_p(rf_p_con150)
  ) |>
  select(Panel, Test, Cutoff, N, F_KP, Est_Std, SE_Cluster, p_Cluster, p_Conley_or_AR)

p2c_mud <- m6b_mud |>
  filter(spec == "geo_aptidao") |>
  mutate(
    Panel = "Panel C: Density Growth Since 1872 & Plausible Exogeneity Bounds",
    Test = paste0(outcome, " (", forma, ") [2SLS std]"),
    Cutoff = paste0(ano_corte, " (10km)"),
    N = as.character(n_obs),
    F_KP = fmt_num(fs_fstat_kp, 2),
    Est_Std = fmt_coef_p(iv_std_beta, iv_p_cl, 3),
    SE_Cluster = fmt_num(iv_std_se, 3),
    p_Cluster = fmt_p(iv_p_cl),
    p_Conley_or_AR = paste0("AR ", fmt_p(ar_cl_p0))
  ) |>
  select(Panel, Test, Cutoff, N, F_KP, Est_Std, SE_Cluster, p_Cluster, p_Conley_or_AR)

p2c_lim <- m6b_lim |>
  filter(gamma_sd == 0) |>
  mutate(
    Panel = "Panel C: Density Growth Since 1872 & Plausible Exogeneity Bounds",
    Test = sprintf("Plaus. Exog. %s (critical gamma = %.2f SD)", outcome, gamma_critico_sd),
    Cutoff = paste0(ano_corte, " (10km)"),
    N = as.character(n_obs),
    F_KP = "---",
    Est_Std = sprintf("%.3f (at g=0)", beta_std),
    SE_Cluster = sprintf("[%.2f, %.2f]", lo_std, hi_std),
    p_Cluster = fmt_p(p),
    p_Conley_or_AR = sprintf("crit=%.2f", gamma_critico_sd)
  ) |>
  select(Panel, Test, Cutoff, N, F_KP, Est_Std, SE_Cluster, p_Cluster, p_Conley_or_AR)

tab02 <- bind_rows(p2a, p2b, p2c_mud, p2c_lim)
write_csv(tab02, file.path(csv_dir, "tab02_identificacao_placebos_e_exclusao.csv"))
write_tex_table(
  tab02,
  caption = "Identification Tests: Spatial Placebos, Pre-Rail 1872 Census Balance, Growth Since 1872, and Plausible Exogeneity",
  label   = "tab:mod7_placebos_exclusao",
  notes   = "Panel A reports OLS regressions of 2010 log population density on placebo LCP corridors among unconnected municipalities (Mod 2). Panel B reports standardized reduced-form coefficients of the LCP instrument on pre-rail 1872 Census characteristics across 191 AMCs without 1872 rail (Mod 6/6b), reporting 1872 AMC cluster p-values and 150 km Conley p-values. Panel C reports 2SLS standardized density growth 1872--1920 and 1872--2010 (Mod 6b) and Conley-Hansen-Rossi critical gamma (in outcome SD per instrument SD) at which the 95\\% CI includes zero, compared to the 1872 placebo benchmarks (0.25 SD for enslaved share, 0.43 SD for foreign share). * p<0.10, ** p<0.05, *** p<0.01.",
  path    = file.path(tex_dir, "tab02_identificacao_placebos_e_exclusao.tex"),
  panel_col = "Panel"
)

# ---- TABELA 03: Inferencia Espacial de Fronteira (Mod 4) ----
p3a <- m4_inf |>
  filter(ano_corte == 1950, spec == "BH2") |>
  mutate(
    Panel = paste0("Panel A: Spatial Inference Comparison (BH2, 1950 Cutoff, Radius ", raio, ")"),
    Outcome = out6_labels[outcome],
    F_KP = fmt_num(fs_fstat_kp, 2),
    RF_Coef = fmt_coef_p(rf_coef, rf_p_cl, 3),
    `p_HC1` = fmt_p(rf_p_hc1),
    `p_Clus` = fmt_p(rf_p_cl),
    `p_WCB` = fmt_p(rf_p_wcb),
    `p_Con150` = fmt_p(rf_p_con150),
    `p_BCH16` = fmt_p(rf_p_bch16),
    `p_SCPC03_RF` = fmt_p(rf_p_scpc03),
    IV_Coef = fmt_coef_p(iv_coef, iv_p_cl, 3),
    `p_SCPC03_IV` = fmt_p(iv_p_scpc03),
    `AR_Cl` = fmt_p(ar_cl_p0),
    `AR_SCPC` = fmt_p(ar_scpc03_p0)
  ) |>
  select(Panel, Outcome, F_KP, RF_Coef, p_HC1, p_Clus, p_WCB, p_Con150, p_BCH16, p_SCPC03_RF, IV_Coef, p_SCPC03_IV, AR_Cl, AR_SCPC)

p3b <- m4_mat |>
  filter(ano_corte == 1950, raio == "10km", spec == "BH2") |>
  mutate(
    Panel = "Panel B: Monte Carlo Matern Spatial Noise Rejection Rate at 5% (500 Simulations, 1950 10km BH2)",
    Outcome = paste0(ifelse(grepl("Empirico", regime), "Empirical (rho=25km, sill=0.3)", "Stress (rho=250km, sill=0.8)"), " -- ", metodo),
    F_KP = "---",
    RF_Coef = sprintf("%.1f%%", 100 * taxa_rejeicao_5pct),
    p_HC1 = "---", p_Clus = "---", p_WCB = "---", p_Con150 = "---", p_BCH16 = "---",
    p_SCPC03_RF = "---", IV_Coef = "---", p_SCPC03_IV = "---", AR_Cl = "---", AR_SCPC = "---"
  ) |>
  select(Panel, Outcome, F_KP, RF_Coef, p_HC1, p_Clus, p_WCB, p_Con150, p_BCH16, p_SCPC03_RF, IV_Coef, p_SCPC03_IV, AR_Cl, AR_SCPC)

tab03 <- bind_rows(p3a, p3b)
write_csv(tab03, file.path(csv_dir, "tab03_inferencia_espacial_fronteira.csv"))
write_tex_table(
  tab03,
  caption = "Spatial Inference Comparison (BH2, 1950 Cutoff, N = 1,430, G = 185 Clusters) and Matern Noise Calibration",
  label   = "tab:mod7_inferencia",
  notes   = "Panel A compares p-values across heteroskedastic-robust (HC1), 1872-AMC clustered, Wild Cluster Bootstrap (WCB), Conley 150 km HAC, Ibragimov-Muller/BCH 16 large-cluster, and Muller-Watson (2022/2023) SCPC (rho\\_bar = 0.03), along with cluster and SCPC Anderson-Rubin p-values. Panel B reports empirical null rejection rates at the 5\\% nominal level across 500 spatial Gaussian random fields generated with empirical Matern parameters (range 25 km, sill 0.3) and high-persistence stress parameters (range 250 km, sill 0.8).",
  path    = file.path(tex_dir, "tab03_inferencia_espacial_fronteira.tex"),
  panel_col = "Panel"
)

# ---- TABELA 04: Mecanismos 1920 (Auditados vs Antigos + PDF) & Robustez Secas/1872 ----
p4a_aud <- tab_aud |>
  filter(ano_corte == 1920, raio == "10km",
         outcome %in% c("ihs_commaquinas_1920", "ihs_xl_commaquinas_1920", "ihs_fm_total_1920",
                        "ihs_cominstruagra_1920", "ihs_xl_cominstruagra_1920",
                        "prop_estab_maquinas_1920", "prop_xl_maquinas_1920",
                        "prop_estab_instru_1920", "prop_xl_instru_1920")) |>
  mutate(
    Panel = "Panel A: 1920 Technological Mechanisms (Old RDS vs. Audited Dados1920.xlsx & Official PDFs, 1920 10km BH2)",
    Spec = paste0(desfecho, " [", fonte, "]"),
    N = as.character(n_obs),
    F_KP = fmt_num(fs_fstat_kp, 2),
    RF_Std = fmt_coef_p(rf_std_beta, rf_p_cl, 3),
    IV_Std = fmt_coef_p(iv_std_beta, iv_p_cl, 3),
    SE_Cl = fmt_num(iv_std_se, 3),
    p_Cl = fmt_p(iv_p_cl),
    AR_p = fmt_p(ar_cl_p0)
  ) |>
  select(Panel, Spec, N, F_KP, RF_Std, IV_Std, SE_Cl, p_Cl, AR_p)

p4a_fm <- m6_fm |>
  filter(ano_corte == 1920, raio == "10km", spec == "BH2",
         outcome %in% c("ihs_fm_vapor_1920", "any_fm_vapor_1920", "prop_vapor_estab_1920",
                        "ihs_fm_animal_1920", "ihs_fm_hidr_1920", "ihs_fm_eletr_1920", "ihs_hp_eletrica_1920")) |>
  mutate(
    Panel = "Panel A: 1920 Technological Mechanisms (Old RDS vs. Audited Dados1920.xlsx & Official PDFs, 1920 10km BH2)",
    Spec = paste0(label, " [PDF Oficial 1920]"),
    N = as.character(n_obs),
    F_KP = fmt_num(fs_fstat_kp, 2),
    RF_Std = fmt_coef_p(rf_std_beta, rf_p_cl, 3),
    IV_Std = fmt_coef_p(iv_std_beta, iv_p_cl, 3),
    SE_Cl = fmt_num(iv_std_se, 3),
    p_Cl = fmt_p(iv_p_cl),
    AR_p = fmt_p(ar_cl_p0)
  ) |>
  select(Panel, Spec, N, F_KP, RF_Std, IV_Std, SE_Cl, p_Cl, AR_p)

p4a_obg <- m5_tec |>
  filter(ano_corte == 1920, raio == "10km", spec == "BH2_AMC20",
         outcome %in% c("log_industry_density1920", "ihs_fabeofi_1920", "taxa_alfab_15a_1920")) |>
  mutate(
    Panel = "Panel A: 1920 Technological Mechanisms (Old RDS vs. Audited Dados1920.xlsx & Official PDFs, 1920 10km BH2)",
    Spec = paste0(outcome_label, " [OBG/Mod 5]"),
    N = as.character(n_obs),
    F_KP = fmt_num(fs_fstat_kp, 2),
    RF_Std = fmt_coef_p(rf_std_beta, rf_p_cl, 3),
    IV_Std = fmt_coef_p(iv_std_beta, iv_p_cl, 3),
    SE_Cl = fmt_num(iv_std_se, 3),
    p_Cl = fmt_p(iv_p_cl),
    AR_p = fmt_p(ar_cl_p0)
  ) |>
  select(Panel, Spec, N, F_KP, RF_Std, IV_Std, SE_Cl, p_Cl, AR_p)

p4b_sec <- m6_sec |>
  filter(bloco == "robustez", ano_corte == 1950,
         outcome %in% c("ln_popden_2010", "tx_urb_2010", "ln_pibi_2010")) |>
  mutate(
    Panel = "Panel B: Drought/DNOCS Controls & Pre-1872 Controls Sensitivity (AMC 1920, 1950 Cutoff, 10km)",
    Spec = paste0(outcome, " -- ", spec),
    N = as.character(n_obs),
    F_KP = fmt_num(fs_fstat_kp, 2),
    RF_Std = fmt_coef_p(rf_std_beta, rf_p_cl, 3),
    IV_Std = fmt_coef_p(iv_std_beta, iv_p_cl, 3),
    SE_Cl = fmt_num(iv_std_se, 3),
    p_Cl = fmt_p(iv_p_cl),
    AR_p = fmt_p(ar_cl_p0)
  ) |>
  select(Panel, Spec, N, F_KP, RF_Std, IV_Std, SE_Cl, p_Cl, AR_p)

p4b_1872 <- m6b_efe |>
  filter(ano_corte == 1950, spec %in% c("S1_aptidao", "S2_pre1872", "S3_aptidao_pre1872"),
         outcome %in% c("ln_popden_2010", "tx_urb_2010", "ln_pibi_2010")) |>
  mutate(
    Panel = "Panel B: Drought/DNOCS Controls & Pre-1872 Controls Sensitivity (AMC 1920, 1950 Cutoff, 10km)",
    Spec = paste0(outcome, " -- ", spec),
    N = as.character(n_obs),
    F_KP = fmt_num(fs_fstat_kp, 2),
    RF_Std = fmt_coef_p(rf_std_beta, rf_p_cl, 3),
    IV_Std = fmt_coef_p(iv_std_beta, iv_p_cl, 3),
    SE_Cl = fmt_num(iv_std_se, 3),
    p_Cl = fmt_p(iv_p_cl),
    AR_p = fmt_p(ar_cl_p0)
  ) |>
  select(Panel, Spec, N, F_KP, RF_Std, IV_Std, SE_Cl, p_Cl, AR_p)

tab04 <- bind_rows(p4a_aud, p4a_fm, p4a_obg, p4b_sec, p4b_1872)
write_csv(tab04, file.path(csv_dir, "tab04_mecanismos_1920_secas_e_auditoria.csv"))
write_tex_table(
  tab04,
  caption = "1920 Mechanisms (Audited Machinery vs. Official Steam/Electricity PDFs) and Sensitivity to Drought Policy and Pre-1872 Controls",
  label   = "tab:mod7_mecanismos_secas",
  notes   = "All coefficients are standardized (SD of outcome per SD of treatment/instrument) estimated at the 1920 AMC level with state FE, baseline geo/lat-lon controls, centrality, 1872 mule roads, and Borusyak-Hull expected rail density (BH2), clustered by dominant 1872 AMC. Panel A exposes spurious zeroes in the legacy outcomes\\_censo\\_1920 file (151 zeroes in commaquinas vs. 20 in Dados1920.xlsx) alongside direct PDF extractions of steam/motive power (liv6459) and electric plants (liv6484). Panel B tests robustness to Semi-Arid 2005--2017, ANA/DNOCS dams (pre-1950 and full stock), agricultural suitability, and dominant-AMC72 1872 Census controls. * p<0.10, ** p<0.05, *** p<0.01.",
  path    = file.path(tex_dir, "tab04_mecanismos_1920_secas_e_auditoria.tex"),
  panel_col = "Panel"
)

# ---- TABELA 05: Mediacao Causal Sequential g-estimation (Mod 5 + Mod 6) ----
t5_a <- m5_m20 |>
  filter(ano_corte == 1950, outcome %in% c("ln_pibi_2010", "ln_pib_2010", "ln_popden_2010", "log_lights_median_w")) |>
  mutate(Unidade = "AMC 1920 (Mod 5)")

t5_b <- m6_med |>
  filter(ano_corte == 1950, outcome %in% c("ln_pibi_2010", "ln_pib_2010", "ln_popden_2010", "log_lights_median_w"),
         bloco %in% c("M6_Vapor_Eletricidade_1920", "M7_Acudes_DNOCS_pre1950")) |>
  mutate(Unidade = "AMC 1920 (Mod 6)")

t5_c <- m5_m10 |>
  filter(ano_corte == 1950, outcome %in% c("ln_pibi_2010", "ln_pib_2010", "log_lights_median")) |>
  mutate(Unidade = "Mun 2010 (Mod 5)")

tab05_raw <- bind_rows(t5_a, t5_b, t5_c) |>
  transmute(
    Unidade,
    Outcome = outcome,
    Bloco = bloco,
    N = n_obs,
    F_cond = round(fs_f_cond_2sls, 2),
    RF_Total = round(rf_total, 3),
    RF_ACDE  = round(rf_acde, 3),
    RF_Med   = round(rf_mediado, 3),
    Pct_Med_RF = round(rf_pct_mediada, 1),
    p_Boot_RF  = rf_mediado_p_boot,
    Pct_Med_IV = round(iv_pct_mediada, 1),
    p_Boot_IV  = iv_mediado_p_boot
  )
write_csv(tab05_raw, file.path(csv_dir, "tab05_mediacao_causal_sequential_g.csv"))

tab05_tex <- tab05_raw |>
  mutate(
    Panel = paste0(Unidade, " -- ", Outcome),
    F_cond = fmt_num(F_cond, 2),
    RF_Total = fmt_num(RF_Total, 3),
    RF_ACDE  = fmt_num(RF_ACDE, 3),
    RF_Med   = fmt_coef_p(RF_Med, p_Boot_RF, 3),
    `Pct Med (RF)` = sprintf("%.1f%%", Pct_Med_RF),
    `Boot p (RF)` = fmt_p(p_Boot_RF),
    `Pct Med (IV)` = sprintf("%.1f%%", Pct_Med_IV),
    `Boot p (IV)` = fmt_p(p_Boot_IV)
  ) |>
  select(Panel, Bloco, N, F_cond, RF_Total, RF_ACDE, RF_Med, `Pct Med (RF)`, `Boot p (RF)`, `Pct Med (IV)`, `Boot p (IV)`)

write_tex_table(
  tab05_tex,
  caption = "Formal Causal Mediation via Sequential g-Estimation (1950 Cutoff, 10 km, B = 1,000 Cluster Bootstrap)",
  label   = "tab:mod7_mediacao",
  notes   = "Acharya, Blackwell & Sen (2016) sequential g-estimation decomposing Total Reduced Form (RF) and 2SLS effects into the Average Controlled Direct Effect (ACDE) and Mediated Effect, blocking post-treatment intermediate confounders. Cluster bootstrap (1,000 draws over 1872 AMCs). M1: 1920 industry/machinery/literacy; M2: 1950 market access; M3: 1950 urbanization/density/industrial GVA; M4: 1970--2010 highways and market access; M5: full mediator set; M6: 1920 official steam motive power and electric HP; M7: pre-1950 and DNOCS reservoirs. * p<0.10, ** p<0.05, *** p<0.01.",
  path    = file.path(tex_dir, "tab05_mediacao_causal_sequential_g.tex"),
  panel_col = "Panel"
)

# ---- TABELA 06: Matriz Diagnostico "Antes vs. Depois" ----
tab06 <- tibble(
  Dimensao = c(
    "1. Efeitos de Longo Prazo (Mun 2010, corte 1950, 10 km)",
    "2. Corte 1920 vs. Corte 1950 (Mun 2010 & AMC 1920)",
    "3. Restricao de Exclusao: Estradas de Tropa, Centralidade & Borusyak-Hull",
    "4. Placebo Espacial (LCPs sem trilho) vs. Placebo Temporal (Censo 1872)",
    "5. Inferencia Espacial (Cluster, Conley, SCPC, Conley-Kelly)",
    "6. Secas, Semiárido Historico (2005-17) e Acudes ANA/DNOCS",
    "7. Adocao Tecnologica 1920: Maquinas, Motores a Vapor e Eletricidade",
    "8. Mecanismos e Mediacao Causal (Sequential g-estimation)"
  ),
  Antes_Manuscrito_Atual = c(
    "Afirmava efeitos fortes e universais sobre PIB, PIB pc, densidade, urbanizacao e IDHM (buffer 5 km, sem controle de mu_rail nem todos os nos).",
    "Tratava 1920 e 1950 como equivalentes e alinhados com o titulo 'Motores a Vapor no Sertao'.",
    "Nao controlava pela densidade esperada de Borusyak-Hull (mu_rail) nem comparava contra distribuicao de realizacoes (RI).",
    "Placebo limitado a densidade populacional de 1872 com controles minimos.",
    "Inferencia baseada em erros-padrao robustos/cluster/Conley convencionais.",
    "Usava apenas dummy semiarido 2022 sem historico 2005-17 nem dados de acudes DNOCS.",
    "Ligava ferrovias a adocao de maquinas/instrumentos em 1920 e evocava 'motores a vapor' no titulo e na narrativa.",
    "Sem decomposicao formal de mediadores e controle de confounders pos-tratamento."
  ),
  Depois_Revisao_Modulos_1_6b = c(
    "Em Mun 2010 (1950, 10 km, BH2, N=1.430, F_KP=15,39): efeitos sobrevivem para VAB industrial (2,834), PIB (1,265), luzes (1,983) e densidade (0,887), com p_RI_tstat=0,025 em PIB e 0,023 em luzes (5km). PIB pc fica marginal (AR-SCPC p=0,043; IV cl p=0,101).",
    "Corte 1920 é essencialmente nulo em nivel municipal (exceto luzes noturnas: 10km BH2 p_RI_tstat=0,025) e fraco em AMC 1920 (N=327, F_KP=10,64, densidade 2010 p=0,403; PIB ind. p=0,473).",
    "Com S4-S6 + BH2 (mu_rail + centralidade + mule roads 1872), parte do vies cai; Randomization Inference (1.000 redes) coloca PIB (p95,7), VAB Ind (5km p96,5) e luzes (p95,4) na cauda direita.",
    "Placebo espacial sem trilho zera em P3_Completa. POREM placebo no Censo 1872 completo (Mod 6/6b, N=191) REJEITA fortemente em % escravizados (p<=0,006), % estrangeiros (p<=0,048) e % agro (p<=0,036); controles de 1872 + aptidao nao zeram o placebo e derrubam F em 1950 para 3,60 (p>=0,104). Limite de Conley-Hansen-Rossi: basta violacao direta gamma=0,05 SD para zerar densidade/urbanizacao (vs. 0,25-0,43 do placebo).",
    "Sob SCPC (q=0,03) com AR, permanecem significativos a 5% em 1950/10km BH2: VAB industrial (p=0,020), luzes (p=0,037), PIB (p=0,038) e PIB pc (p=0,043); densidade vai a p=0,087. Ruido Matern sob alta persistencia (rho=250km) infla rejeicao HC1 para 25,2%, enquanto SCPC mantem 6,6%-9,4%.",
    "Robustez total: controlar por Semiarido 2005-17, acudes pre-1920/1950 e estoque DNOCS (6.853 acudes georreferenciados) nao muda estimativas (ex. tx_urb_2010 de 1,055 para 0,900, AR p<=0,007). Ferrovias nao causaram localizacao de acudes (p>=0,16).",
    "REFUTADO empiricamente: 1) PDFs oficiais de 1920 mostram efeito nulo em motor a vapor (iv_std=+0,091, p=0,713), hidraulica, eletricidade e usinas (-0,191, p=0,567); 2) Base antiga outcomes_censo_1920.rds tinha 151 zeros espurios em commaquinas (vs. 20 reais em Dados1920.xlsx), criando sinal artificial (+0,486, p=0,049 -> +0,095, p=0,661 apos auditoria). Apenas emprego industrial 1920 (OBG) mostra sinal marginal (+0,300, AR p=0,040).",
    "Canal dominante via Sequential-G (1950, 10km): aglomeracao urbana e base industrial acumulada ate 1950 (M3) medeiam 45,8% do VAB ind. (p=0,04), 78,5% do PIB (p=0,02) e 83,5% da densidade (p=0,02) na RF; rodovias 1970-2010 contribuem 14-24% (p=0,09-0,19); vapor/eletricidade 1920 e acudes nao medeiam."
  ),
  Status_Implicacao_Paper = c(
    "MANTER COM RESSALVA (focar em corte 1950, 10 km, VAB ind./PIB/luzes e explicitar limite de exclusao)",
    "REORIENTAR (abandonar paridade 1920=1950; foco principal em 1950)",
    "INTEGRADO (adotar BH2 + RI como estrategia padrao)",
    "ALERTA CRITICO DE IDENTIFICACAO (limitar afirmacoes causais fortes; incluir limites CHR e discutir rotas planejadas nao construidas)",
    "APROVADO E INTEGRADO (adotar SCPC + AR-SCPC + Conley-Kelly como tabela principal de inferencia)",
    "APROVADO (descarta viés por poligono das secas / obras DNOCS)",
    "REVISAR TITULO E NARRATIVA (corrigir base 1920; trocar foco de 'motores a vapor/maquinario' para aglomeracao urbano-industrial)",
    "APROVADO COM REORIENTACAO (canal é aglomeracao urbana/industrial 1950 + conectividade rodoviaria posterior)"
  )
)
write_csv(tab06, file.path(csv_dir, "tab06_matriz_diagnostico_antes_depois.csv"))
write_tex_table(
  tab06,
  caption = "Before vs. After Methodological Audit Summary (Modules 1--6b)",
  label   = "tab:mod7_antes_depois_matriz",
  notes   = "Synthesis of all empirical findings from Modules 1 through 6b relative to the prior manuscript draft.",
  path    = file.path(tex_dir, "tab06_matriz_diagnostico_antes_depois.tex"),
  align   = "p{3.0cm}p{4.0cm}p{5.5cm}p{2.7cm}"
)

cat("   ✓ Tabelas 01..06 (CSV e LaTeX) salvas em modulo7/.\n")

# ==============================================================================
# PASSO 1C: 4 FIGURAS FINAIS DE PUBLICACAO (PNG 300 dpi + PDF vetorial)
# ==============================================================================
cat("\n3. Gerando 4 figuras finais de publicacao...\n")
th_pub <- theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 11.5),
    plot.subtitle = element_text(size = 9.5, color = "gray30"),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

save_fig <- function(p, name, w = 10.5, h = 6.2) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, paste0(name, ".pdf")), p, width = w, height = h, device = cairo_pdf, bg = "white")
}

# --- FIGURA 1: Evolucao das Estimativas (Antes vs Depois, Mun 2010 & AMC 1920) ---
f1_m2 <- m2_step |>
  filter(ano_corte == 1950, spec %in% c("S1_SemPontas_FE", "S2_SemPontas_Geo", "S4_Limpa_SemSedes72_Geo", "S6_Limpa_Completa_MuleRoads"),
         outcome %in% outs6) |>
  transmute(
    outcome_label = out6_labels[outcome],
    estagio = recode(spec,
                     S1_SemPontas_FE = "1. S1: Baseline FE (5km)",
                     S2_SemPontas_Geo = "2. S2: +Geography (5km)",
                     S4_Limpa_SemSedes72_Geo = "3. S4: Clean Nodes & No 1872 Seats",
                     S6_Limpa_Completa_MuleRoads = "4. S6: +Centrality & 1872 Mule Roads"),
    coef = iv_coef, se = iv_se, p = iv_pval
  )
f1_m3 <- m3_iv |>
  filter(ano_corte == 1950, spec == "BH2_Ctrl_Ambos", outcome %in% outs6) |>
  transmute(
    outcome_label = out6_labels[outcome],
    estagio = ifelse(raio == "5km", "5. BH2: +Expected Rail (5km)", "6. BH2: +Expected Rail (10km)"),
    coef = iv_coef, se = iv_se, p = iv_pval
  )
f1_m4 <- m4_inf |>
  filter(ano_corte == 1950, raio == "10km", spec == "BH2", outcome %in% outs6) |>
  transmute(
    outcome_label = out6_labels[outcome],
    estagio = "7. BH2 10km (SCPC q=0.03 SE)",
    coef = iv_coef, se = iv_se_scpc03, p = iv_p_scpc03
  )
lvls_f1 <- rev(c("1. S1: Baseline FE (5km)", "2. S2: +Geography (5km)",
                 "3. S4: Clean Nodes & No 1872 Seats", "4. S6: +Centrality & 1872 Mule Roads",
                 "5. BH2: +Expected Rail (5km)", "6. BH2: +Expected Rail (10km)",
                 "7. BH2 10km (SCPC q=0.03 SE)"))
f1_df <- bind_rows(f1_m2, f1_m3, f1_m4) |>
  mutate(
    estagio = factor(estagio, levels = lvls_f1),
    lo = coef - 1.96 * se, hi = coef + 1.96 * se,
    grupo = ifelse(grepl("6\\.|7\\.", estagio), "Revisao 10km", "Progressao 5km")
  )
fig1 <- ggplot(f1_df, aes(x = coef, y = estagio, color = grupo)) +
  geom_vline(xintercept = 0, linetype = 2, color = "gray45") +
  geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.55) +
  facet_wrap(~outcome_label, scales = "free_x", ncol = 3) +
  scale_color_manual(values = c("Progressao 5km" = "#2B5B84", "Revisao 10km" = "#C0392B")) +
  labs(title = "Before vs. After: 2SLS Estimates Across Identification and Inference Refinements (1950 Cutoff)",
       subtitle = "2010 Municipalities (N = 1,430--1,683); horizontal bars show 95% CIs (cluster AMC 1872 for steps 1--6, Muller-Watson SCPC for step 7).",
       x = "2SLS Coefficient", y = NULL, color = NULL) +
  th_pub
save_fig(fig1, "fig01_final_antes_vs_depois_identificacao", w = 11.5, h = 6.8)

# --- FIGURA 2: Placebos 1872 e Plausivel Exogeneidade (patchwork) ---
p2_a_df <- m6b_p72 |>
  filter(ano_corte == 1950, raio == "10km", spec %in% c("geo", "geo_aptidao_semiarido")) |>
  mutate(
    spec_lbl = ifelse(spec == "geo", "Geography + BH mu + Mule Roads", "+ Agric. Suitability & Semi-Arid 2005-17"),
    lo = rf_std_beta - 1.96 * rf_std_se, hi = rf_std_beta + 1.96 * rf_std_se
  )
fig2_a <- ggplot(p2_a_df, aes(x = rf_std_beta, y = reorder(label, rf_std_beta), color = spec_lbl)) +
  geom_vline(xintercept = 0, linetype = 2, color = "gray45") +
  geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(0.55), size = 0.5) +
  scale_color_manual(values = c("#1F618D", "#D35400")) +
  labs(title = "A. Pre-Rail 1872 Census Balance Placebo (1950 LCP, 10 km)",
       x = "Standardized Reduced Form (95% Cluster CI)", y = NULL, color = NULL) +
  th_pub

p2_b_df <- m6b_lim |> filter(ano_corte == 1950) |>
  mutate(out_lbl = recode(outcome, ln_popden_2010 = "Log Pop. Density 2010", tx_urb_2010 = "Urbanization Rate 2010", ln_pibi_2010 = "Log Ind. GVA 2010"))
fig2_b <- ggplot(p2_b_df, aes(x = gamma_sd, y = beta_std)) +
  geom_hline(yintercept = 0, linetype = 2, color = "gray45") +
  geom_ribbon(aes(ymin = lo_std, ymax = hi_std), fill = "#2980B9", alpha = 0.22) +
  geom_line(color = "#1B4F72", linewidth = 0.85) +
  geom_vline(xintercept = c(0.25, 0.43), linetype = 3, color = "#C0392B", linewidth = 0.75) +
  facet_wrap(~out_lbl, ncol = 1, scales = "free_y") +
  labs(title = "B. Plausible Exogeneity Bounds (Conley-Hansen-Rossi, 1950)",
       subtitle = "Red dashed lines: 1872 placebo violations\n(0.25 SD slave share; 0.43 SD foreign share).",
       x = "Direct instrument effect gamma (SD of Y per SD of Z)", y = "Standardized 2SLS beta") +
  th_pub

fig2 <- fig2_a + fig2_b + plot_layout(widths = c(1.05, 1.0))
save_fig(fig2, "fig02_final_placebos_e_plausivel_exogeneidade", w = 12, h = 6.5)

# --- FIGURA 3: Mecanismos 1920 (Auditado vs PDF vs Antigo) e Mediacao Seq-G ---
f3_a1 <- tab_aud |>
  filter(ano_corte == 1920, raio == "10km",
         outcome %in% c("ihs_commaquinas_1920", "ihs_xl_commaquinas_1920", "ihs_cominstruagra_1920", "ihs_xl_cominstruagra_1920")) |>
  transmute(
    item = paste0(desfecho, ifelse(grepl("Antiga", fonte), " (Legacy RDS - Zeros!)", " (Dados1920.xlsx Clean)")),
    grupo = ifelse(grepl("Antiga", fonte), "Legacy (Spurious Zeros)", "Audited / Official PDF"),
    beta = iv_std_beta, se = iv_std_se
  )
f3_a2 <- m6_fm |>
  filter(ano_corte == 1920, raio == "10km", spec == "BH2",
         outcome %in% c("ihs_fm_vapor_1920", "ihs_fm_hidr_1920", "ihs_fm_animal_1920", "ihs_fm_eletr_1920", "ihs_hp_eletrica_1920")) |>
  transmute(item = paste0(label, " (PDF 1920)"), grupo = "Audited / Official PDF", beta = iv_std_beta, se = iv_std_se)
f3_a3 <- m5_tec |>
  filter(ano_corte == 1920, raio == "10km", spec == "BH2_AMC20",
         outcome %in% c("log_industry_density1920", "taxa_alfab_15a_1920")) |>
  transmute(item = outcome_label, grupo = "OBG / Census 1920", beta = iv_std_beta, se = iv_std_se)

f3_a_df <- bind_rows(f3_a1, f3_a2, f3_a3) |>
  mutate(lo = beta - 1.96 * se, hi = beta + 1.96 * se)
fig3_a <- ggplot(f3_a_df, aes(x = beta, y = reorder(item, beta), color = grupo)) +
  geom_vline(xintercept = 0, linetype = 2, color = "gray45") +
  geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.5) +
  scale_color_manual(values = c("Legacy (Spurious Zeros)" = "#C0392B", "Audited / Official PDF" = "#1F618D", "OBG / Census 1920" = "#1E8449")) +
  labs(title = "A. 1920 Mechanisms: Legacy vs. Audited Data & Steam PDFs",
       x = "Standardized 2SLS Effect (1920 Cutoff, 10 km)", y = NULL, color = NULL) +
  th_pub

f3_b_df <- bind_rows(
  m5_m20 |> filter(ano_corte == 1950, outcome %in% c("ln_pibi_2010", "ln_pib_2010", "ln_popden_2010")),
  m6_med |> filter(ano_corte == 1950, outcome %in% c("ln_pibi_2010", "ln_pib_2010", "ln_popden_2010"),
                   bloco %in% c("M6_Vapor_Eletricidade_1920", "M7_Acudes_DNOCS_pre1950"))
) |>
  mutate(
    bloco_lbl = recode(bloco,
                       M1_Tec_e_Ind_1920 = "M1: 1920 Tech & Industry",
                       M2_Acesso_Mercado_1950 = "M2: 1950 Market Access",
                       M3_Aglomeracao_Ind_1950 = "M3: 1950 Urban & Ind. Agglom.",
                       M4_Rodovias_1970_2010 = "M4: 1970-2010 Highways",
                       M5_Conjunto_Completo = "M5: All Channels Jointly",
                       M6_Vapor_Eletricidade_1920 = "M6: 1920 Steam & Electric PDF",
                       M7_Acudes_DNOCS_pre1950 = "M7: Pre-1950 & DNOCS Dams"),
    out_lbl = recode(outcome, ln_pibi_2010 = "Industrial GVA", ln_pib_2010 = "Total GDP", ln_popden_2010 = "Pop. Density"),
    pct_lo = 100 * rf_mediado_ci_lo / rf_total,
    pct_hi = 100 * rf_mediado_ci_hi / rf_total
  )
fig3_b <- ggplot(f3_b_df, aes(x = rf_pct_mediada, y = bloco_lbl, color = out_lbl)) +
  geom_vline(xintercept = 0, linetype = 2, color = "gray45") +
  geom_pointrange(aes(xmin = pct_lo, xmax = pct_hi), position = position_dodge(0.6), size = 0.45) +
  coord_cartesian(xlim = c(-120, 150)) +
  labs(title = "B. Sequential-G Mediation (% of Total RF,\n95% Cluster Bootstrap CI)",
       x = "% Mediated of Total Reduced Form (1950 Cutoff, 10 km)", y = NULL, color = NULL) +
  th_pub

fig3 <- fig3_a + fig3_b + plot_layout(widths = c(1.0, 1.08))
save_fig(fig3, "fig03_final_mecanismos_1920_e_mediacao", w = 13.0, h = 6.5)

# --- FIGURA 4: Dinamica de Longo Prazo 1872-2022 (Mod 5) ---
f4_a <- m5_d20 |>
  filter(ano_corte == 1950, dimensao %in% c("PIB Total (ln)", "VAB Industria (IHS)", "Densidade Pop. (ln)", "Taxa de Urbanizacao")) |>
  mutate(lo = rf_std_beta - 1.96 * rf_std_se, hi = rf_std_beta + 1.96 * rf_std_se,
         dim_lbl = recode(dimensao,
                          `PIB Total (ln)` = "Total GDP (ln)",
                          `VAB Industria (IHS)` = "Industrial GVA (IHS)",
                          `Densidade Pop. (ln)` = "Pop. Density (ln)",
                          `Taxa de Urbanizacao` = "Urbanization Rate (%)")) |>
  ggplot(aes(x = ano_outcome, y = rf_std_beta)) +
  geom_hline(yintercept = 0, linetype = 2, color = "gray45") +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#2E86C1", alpha = 0.22) +
  geom_line(color = "#1B4F72", linewidth = 0.85) + geom_point(color = "#1B4F72", size = 1.8) +
  facet_wrap(~dim_lbl, ncol = 2) +
  labs(title = "A. Census-by-Census Reduced Form Path (AMC 1920, 1920--2023)",
       x = "Census / Outcome Year", y = "Standardized Reduced Form (95% Cluster CI)") +
  th_pub

f4_b <- m5_d72 |>
  filter(ano_corte == 1950, raio == "10km") |>
  mutate(lo = rf_std_beta - 1.96 * rf_std_se, hi = rf_std_beta + 1.96 * rf_std_se) |>
  ggplot(aes(x = ano_outcome, y = rf_std_beta, color = spec, fill = spec)) +
  geom_hline(yintercept = 0, linetype = 2, color = "gray45") +
  geom_vline(xintercept = 1872, linetype = 3, color = "#C0392B") +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.16, color = NA) +
  geom_line(linewidth = 0.85) + geom_point(size = 1.8) +
  scale_color_manual(values = c("#1F618D", "#C0392B")) +
  scale_fill_manual(values = c("#1F618D", "#C0392B")) +
  labs(title = "B. Log Pop. Density Path (AMC 1872, 1872--2010)",
       x = "Census Year", y = "Standardized RF (95% CI)", color = NULL, fill = NULL) +
  th_pub

fig4 <- f4_a + f4_b + plot_layout(widths = c(1.3, 1.0))
save_fig(fig4, "fig04_final_dinamica_longo_prazo_1872_2022", w = 13.0, h = 6.2)

cat("   ✓ 4 figuras finais (PNG 300dpi + PDF) salvas em modulo7/figuras/.\n")
cat("\n=== MODULO 7 CONCLUIDO ===\n")
