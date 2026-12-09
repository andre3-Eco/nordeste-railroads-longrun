# ==============================================================================
# ANÁLISE DE ROBUSTEZ: COMPARAÇÃO AMC 1970 (BASELINE) vs AMC 1920 (MAUP)
# Projeto: Ferrovias Nordeste
# Objetivo: Avaliar a estabilidade das estimativas 2SLS frente ao problema da
#           unidade de área modificável (MAUP - Modifiable Areal Unit Problem)
# ==============================================================================

library(tidyverse)
library(fixest)
library(ggplot2)

cat("========================================================================\n")
cat("TESTE DE ROBUSTEZ MAUP: AMC 1970 vs AMC 1920\n")
cat("========================================================================\n\n")

# 1. CARREGAR BASES
cat("1. Carregando dados...\n")

# AMC 1970
base_1970 <- read_csv("01-dados/processados/base_completa_integrada_buffer.csv", show_col_types = FALSE)
pontas_1970 <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)

# Relevo para AMC 1970 se não estiver presente
if (!"altitude_media_m" %in% names(base_1970) && file.exists("01-dados/processados/controles_relevo_amcs_nordeste.rds")) {
  relevo_70 <- readRDS("01-dados/processados/controles_relevo_amcs_nordeste.rds")
  base_1970 <- base_1970 |> left_join(relevo_70, by = "code_amc")
}

# Outcomes interpolados para AMC 1970 se faltar PIB 2010 ou Pop
if (!"pib_2010" %in% names(base_1970) || !"pop_total_2010" %in% names(base_1970)) {
  outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
  cols_to_add <- setdiff(c("pib_2010", "pib_1949", "pop_total_2010", "pop_total_1950"), names(base_1970))
  if (length(cols_to_add) > 0) {
    base_1970 <- base_1970 |>
      left_join(outcomes_interp |> select(code_amc, any_of(cols_to_add)), by = "code_amc")
  }
}

# AMC 1920
base_1920 <- readRDS("01-dados/processados/amc_1920/base_completa_integrada_buffer_1920.rds")
pontas_1920 <- read_csv("01-dados/processados/amc_1920/painel_amcs_pontas_ano_a_ano_1920.csv", show_col_types = FALSE)

# Filtrar Nordeste
ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base_1970 <- base_1970 |> filter(state_abbr %in% ne_states)
base_1920 <- base_1920 |> filter(state_abbr %in% ne_states)

cat(sprintf("   AMCs 1970 na amostra: %d\n", nrow(base_1970)))
cat(sprintf("   AMCs 1920 na amostra: %d\n\n", nrow(base_1920)))

# Criar logs normalizados
base_1970 <- base_1970 |>
  mutate(
    ln_pib_2010       = log(pib_2010),
    ln_pop_total_2010 = log(pop_total_2010),
    ln_pib_1950       = log(pib_1949),
    ln_pop_total_1950 = log(pop_total_1950)
  )

# Controles fixos
controles_base <- "bio_1 + bio_12 + bio_15 + dist_rio_km + densidade_hidro_km_km2 + pct_solo_latossolos + pct_solo_neossolos"
controles_semi <- paste(controles_base, "semiarido", sep = " + ")
controles_relevo <- paste(controles_semi, "altitude_media_m + declividade_media", sep = " + ")

# ==============================================================================
# 2. FUNÇÃO ESTIMADORA 2SLS COM FIRST-STAGE
# ==============================================================================
estimar_iv <- function(data, pontas_df, ano_trat, var_outcome, formula_controles, nome_amc) {
  
  endo_var <- paste0("densidade_buffer_real_", ano_trat)
  inst_var <- paste0("densidade_buffer_sintetica_", ano_trat)
  
  if (!all(c(endo_var, inst_var, var_outcome) %in% names(data))) {
    return(NULL)
  }
  
  # Excluir pontas
  pontas_ano <- pontas_df |>
    filter(ano_corte == ano_trat) |>
    pull(code_amc) |>
    unique()
  
  # Preparar amostra
  df <- data |>
    filter(!(code_amc %in% pontas_ano)) |>
    filter(
      is.finite(.data[[endo_var]]),
      is.finite(.data[[inst_var]]),
      is.finite(.data[[var_outcome]]),
      !is.na(state_abbr)
    )
  
  if (nrow(df) < 20) return(NULL)
  
  # First Stage: OLS da densidade real sobre sintética
  fmla_fs <- as.formula(paste0(endo_var, " ~ ", inst_var, " + ", formula_controles, " | state_abbr"))
  reg_fs <- feols(fmla_fs, data = df, vcov = "hetero")
  
  coef_fs <- coef(reg_fs)[inst_var]
  se_fs   <- se(reg_fs)[inst_var]
  t_fs    <- coef_fs / se_fs
  f_stat  <- t_fs^2
  
  # Second Stage: 2SLS
  fmla_ss <- as.formula(paste0(var_outcome, " ~ ", formula_controles, " | state_abbr | ", endo_var, " ~ ", inst_var))
  reg_ss <- feols(fmla_ss, data = df, vcov = "hetero")
  
  coef_iv <- coef(reg_ss)[paste0("fit_", endo_var)]
  if (is.na(coef_iv)) coef_iv <- coef(reg_ss)[endo_var]
  
  se_iv <- se(reg_ss)[paste0("fit_", endo_var)]
  if (is.na(se_iv)) se_iv <- se(reg_ss)[endo_var]
  
  p_iv <- pvalue(reg_ss)[paste0("fit_", endo_var)]
  if (is.na(p_iv)) p_iv <- pvalue(reg_ss)[endo_var]
  
  ci_low <- coef_iv - 1.96 * se_iv
  ci_high <- coef_iv + 1.96 * se_iv
  
  tibble(
    amc_baseline = nome_amc,
    ano_tratamento = ano_trat,
    outcome = var_outcome,
    n_obs = nobs(reg_ss),
    n_pontas_removidas = length(intersect(data$code_amc, pontas_ano)),
    fs_coef = coef_fs,
    fs_se = se_fs,
    fs_fstat = f_stat,
    iv_coef = coef_iv,
    iv_se = se_iv,
    iv_pval = p_iv,
    ci_95_low = ci_low,
    ci_95_high = ci_high
  )
}

# ==============================================================================
# 3. EXECUTAR GRID DE ESTIMATIVAS CRONOLÓGICAS (1911, 1920, 1936, 1950, 1969, 2003)
# ==============================================================================
cat("2. Executando regressões comparativas cronológicas...\n")

anos_teste <- c(1911, 1920, 1936, 1950, 1969, 2003)
outcomes_teste <- c("ln_pib_2010", "ln_pop_total_2010", "ln_pib_1950", "ln_pop_total_1950")

resultados_list <- list()

for (ano in anos_teste) {
  for (outc in outcomes_teste) {
    
    # AMC 1970
    res_70 <- estimar_iv(base_1970, pontas_1970, ano, outc, controles_base, "AMC 1970 (N=1323)")
    # AMC 1920
    res_20 <- estimar_iv(base_1920, pontas_1920, ano, outc, controles_base, "AMC 1920 (N=394)")
    
    if (!is.null(res_70)) resultados_list[[paste(ano, outc, "1970")]] <- res_70
    if (!is.null(res_20)) resultados_list[[paste(ano, outc, "1920")]] <- res_20
  }
}

tabela_comp <- bind_rows(resultados_list)

# Salvar CSV
dir.create("03-resultados/csv", showWarnings = FALSE, recursive = TRUE)
write_csv(tabela_comp, "03-resultados/csv/tabela_robustez_amc1920_vs_amc1970.csv")
cat("✓ Tabela comparativa salva em 03-resultados/csv/tabela_robustez_amc1920_vs_amc1970.csv\n\n")

print(tabela_comp |>
        select(ano_tratamento, outcome, amc_baseline, n_obs, fs_fstat, iv_coef, iv_se, iv_pval) |>
        arrange(outcome, ano_tratamento, amc_baseline))

# ==============================================================================
# 4. TESTES DE SENSIBILIDADE A CONTROLES (ANO 1950 e 1920)
# ==============================================================================
cat("\n3. Testando sensibilidade a controles adicionais (Tratamento 1950)...\n")

specs <- list(
  "Controles Base" = controles_base,
  "Base + Semiárido" = controles_semi,
  "Base + Semiárido + Relevo" = controles_relevo
)

sens_list <- list()
for (sp_nome in names(specs)) {
  fmla <- specs[[sp_nome]]
  for (outc in c("ln_pib_2010", "ln_pop_total_2010")) {
    r70 <- estimar_iv(base_1970, pontas_1970, 1950, outc, fmla, "AMC 1970")
    if (!is.null(r70)) r70 <- r70 |> mutate(especificacao = sp_nome)
    
    r20 <- estimar_iv(base_1920, pontas_1920, 1950, outc, fmla, "AMC 1920")
    if (!is.null(r20)) r20 <- r20 |> mutate(especificacao = sp_nome)
    
    sens_list[[paste(sp_nome, outc, "70")]] <- r70
    sens_list[[paste(sp_nome, outc, "20")]] <- r20
  }
}
tabela_sens <- bind_rows(sens_list)
write_csv(tabela_sens, "03-resultados/csv/tabela_sensibilidade_controles_amc1920_vs_1970.csv")
cat("✓ Sensibilidade a controles salva em 03-resultados/csv/tabela_sensibilidade_controles_amc1920_vs_1970.csv\n")

# ==============================================================================
# 5. GERAR GRÁFICO COMPARATIVO
# ==============================================================================
cat("\n4. Gerando gráfico comparativo...\n")
dir.create("03-resultados/figuras", showWarnings = FALSE, recursive = TRUE)

df_plot <- tabela_comp |>
  filter(outcome %in% c("ln_pib_2010", "ln_pop_total_2010")) |>
  mutate(
    Outcome_Label = ifelse(outcome == "ln_pib_2010", "Log PIB (2010)", "Log População (2010)"),
    Ano_Fator = factor(ano_tratamento)
  )

p <- ggplot(df_plot, aes(x = Ano_Fator, y = iv_coef, color = amc_baseline, group = amc_baseline)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(position = position_dodge(width = 0.45), size = 3) +
  geom_errorbar(aes(ymin = ci_95_low, ymax = ci_95_high),
                position = position_dodge(width = 0.45), width = 0.25, linewidth = 0.8) +
  facet_wrap(~ Outcome_Label, scales = "free_y") +
  scale_color_manual(values = c("AMC 1970 (N=1323)" = "#1f77b4", "AMC 1920 (N=394)" = "#d62728")) +
  theme_minimal(base_size = 13) +
  labs(
    title = "Robustez MAUP: Efeito 2SLS das Ferrovias (AMC 1970 vs AMC 1920)",
    subtitle = "Estimativas pontuais e Intervalos de Confiança de 95% (Controles Ambientais + Efeitos Fixos de UF)",
    x = "Ano da Malha Ferroviária (Tratamento)",
    y = "Coeficiente 2SLS (Densidade de Buffer)",
    color = "Unidade Geográfica"
  ) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 14),
    strip.text = element_text(face = "bold", size = 12)
  )

ggsave("03-resultados/figuras/grafico_comparativo_amc1920_vs_amc1970.png",
       p, width = 10, height = 5.5, dpi = 300)
cat("✓ Gráfico salvo em 03-resultados/figuras/grafico_comparativo_amc1920_vs_amc1970.png\n")

# ==============================================================================
# 6. GERAR TABELA LATEX FORMATADA
# ==============================================================================
cat("\n5. Gerando tabela LaTeX formatada...\n")
dir.create("03-resultados/tabelas", showWarnings = FALSE, recursive = TRUE)

tab_sub <- tabela_comp |>
  filter(ano_tratamento %in% c(1920, 1950, 2003),
         outcome %in% c("ln_pib_2010", "ln_pop_total_2010")) |>
  arrange(outcome, ano_tratamento, amc_baseline)

format_num <- function(x, dec = 3) sprintf(paste0("%.", dec, "f"), x)
stars <- function(p) {
  sapply(p, function(val) {
    if (is.na(val)) return("")
    if (val < 0.01) return("***")
    if (val < 0.05) return("**")
    if (val < 0.10) return("*")
    return("")
  })
}

linhas_tex <- c(
  "\\begin{table}[htbp]",
  "\\centering",
  "\\small",
  "\\caption{Teste de Robustez MAUP: Comparação entre AMC 1970 e AMC 1920}",
  "\\label{tab:robustez_amc1920}",
  "\\begin{tabular}{lcccccc}",
  "\\toprule",
  "& \\multicolumn{3}{c}{\\textbf{Log PIB (2010)}} & \\multicolumn{3}{c}{\\textbf{Log População (2010)}} \\\\",
  "\\cmidrule(lr){2-4} \\cmidrule(lr){5-7}",
  "\\textbf{Unidade / Ano de Corte} & \\textbf{1920} & \\textbf{1950} & \\textbf{2003} & \\textbf{1920} & \\textbf{1950} & \\textbf{2003} \\\\",
  "\\midrule",
  "\\multicolumn{7}{l}{\\textit{Painel A: AMC 1970 (Baseline)}} \\\\"
)

# Painel A: AMC 1970
sub70_pib <- tab_sub |> filter(amc_baseline == "AMC 1970 (N=1323)", outcome == "ln_pib_2010")
sub70_pop <- tab_sub |> filter(amc_baseline == "AMC 1970 (N=1323)", outcome == "ln_pop_total_2010")

c_pib_70 <- paste0(format_num(sub70_pib$iv_coef), stars(sub70_pib$iv_pval))
se_pib_70 <- paste0("(", format_num(sub70_pib$iv_se), ")")
f_pib_70  <- format_num(sub70_pib$fs_fstat, 1)

c_pop_70 <- paste0(format_num(sub70_pop$iv_coef), stars(sub70_pop$iv_pval))
se_pop_70 <- paste0("(", format_num(sub70_pop$iv_se), ")")

linhas_tex <- c(
  linhas_tex,
  paste("Coeficiente IV &", paste(c_pib_70, collapse = " & "), "&", paste(c_pop_70, collapse = " & "), "\\\\"),
  paste("Erro Padrão &", paste(se_pib_70, collapse = " & "), "&", paste(se_pop_70, collapse = " & "), "\\\\"),
  paste("F-Estatístico (1º Estágio) &", paste(f_pib_70, collapse = " & "), "&", paste(f_pib_70, collapse = " & "), "\\\\"),
  paste("Observações &", paste(sub70_pib$n_obs, collapse = " & "), "&", paste(sub70_pop$n_obs, collapse = " & "), "\\\\"),
  "\\midrule",
  "\\multicolumn{7}{l}{\\textit{Painel B: AMC 1920 (MAUP - Unidades Históricas Conglomeradas)}} \\\\"
)

# Painel B: AMC 1920
sub20_pib <- tab_sub |> filter(amc_baseline == "AMC 1920 (N=394)", outcome == "ln_pib_2010")
sub20_pop <- tab_sub |> filter(amc_baseline == "AMC 1920 (N=394)", outcome == "ln_pop_total_2010")

c_pib_20 <- paste0(format_num(sub20_pib$iv_coef), stars(sub20_pib$iv_pval))
se_pib_20 <- paste0("(", format_num(sub20_pib$iv_se), ")")
f_pib_20  <- format_num(sub20_pib$fs_fstat, 1)

c_pop_20 <- paste0(format_num(sub20_pop$iv_coef), stars(sub20_pop$iv_pval))
se_pop_20 <- paste0("(", format_num(sub20_pop$iv_se), ")")

linhas_tex <- c(
  linhas_tex,
  paste("Coeficiente IV &", paste(c_pib_20, collapse = " & "), "&", paste(c_pop_20, collapse = " & "), "\\\\"),
  paste("Erro Padrão &", paste(se_pib_20, collapse = " & "), "&", paste(se_pop_20, collapse = " & "), "\\\\"),
  paste("F-Estatístico (1º Estágio) &", paste(f_pib_20, collapse = " & "), "&", paste(f_pib_20, collapse = " & "), "\\\\"),
  paste("Observações &", paste(sub20_pib$n_obs, collapse = " & "), "&", paste(sub20_pop$n_obs, collapse = " & "), "\\\\"),
  "\\midrule",
  "Controles Ambientais & Sim & Sim & Sim & Sim & Sim & Sim \\\\",
  "Efeitos Fixos de UF & Sim & Sim & Sim & Sim & Sim & Sim \\\\",
  "Exclusão de Terminais (Pontas) & Sim & Sim & Sim & Sim & Sim & Sim \\\\",
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{tablenotes}[flushleft]",
  "\\footnotesize",
  "\\item \\textit{Notas:} Estimativas por Mínimos Quadrados em 2 Estágios (2SLS). A variável instrumental é a densidade de buffer de 5km da malha sintética (Least Cost Path - LCP) projetada sobre a malha real acumulada até o ano de corte correspondente. Controles predeterminados incluem variáveis bioclimáticas (WorldClim BIO1, BIO12, BIO15), distância ao rio mais próximo, densidade hidrográfica e classes pedológicas (Latossolos e Neossolos). Erros padrão robustos à heterocedasticidade reportados entre parênteses. * p < 0.10, ** p < 0.05, *** p < 0.01.",
  "\\end{tablenotes}",
  "\\end{table}"
)

writeLines(linhas_tex, "03-resultados/tabelas/tabela_robustez_amc1920_vs_amc1970.tex")
cat("✓ Tabela LaTeX salva em 03-resultados/tabelas/tabela_robustez_amc1920_vs_amc1970.tex\n")
cat("\n=== ANÁLISE DE ROBUSTEZ FINALIZADA COM SUCESSO! ===\n")
