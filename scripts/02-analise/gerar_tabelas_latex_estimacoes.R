# ==============================================================================
# SCRIPT: gerar_tabelas_latex_estimacoes.R
# Gera as tabelas em código LaTeX elegantes e prontas para publicação:
# 1. Tabela de Estatísticas Descritivas para Estimações (Inglês e Português)
# 2. Tabela de Balanço de Covariáveis e Comparação Tratado vs Controle (Inglês e Português)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

stats <- read_csv("03-resultados/csv/tabela_estatisticas_estimacoes.csv", show_col_types = FALSE)

dir_tabelas <- "03-resultados/tabelas"

# Função inteligente de formatação numérica de acordo com a variável
fmt_stat <- function(x, var_sigla, is_log = FALSE) {
  if (is.na(x) || !is.finite(x)) return("-")
  ax <- abs(x)
  
  if (is_log) {
    return(formatC(x, digits = 3, format = "f"))
  }
  
  if (var_sigla %in% c("pib_2010", "pibag_2010", "pibi_2010", "pibse_2010")) {
    return(formatC(x, digits = 1, format = "f", big.mark = ","))
  }
  if (var_sigla %in% c("pop_total_2022", "pop_total_2010", "area_km2", "bio_12")) {
    return(formatC(x, digits = 1, format = "f", big.mark = ","))
  }
  if (var_sigla %in% c("densidade_buffer_real_1950", "densidade_buffer_sintetica_1950", 
                       "densidade_buffer_real_1920", "densidade_buffer_sintetica_1920",
                       "tx_urbanizacao_2022", "tx_urbanizacao_2010", "adh_idhm_2010", 
                       "adh_idhm_r_2010", "pct_commaquinas", "pct_cominstruagra", 
                       "pct_alfabetizacao_15a", "densidade_hidro_km_km2")) {
    return(formatC(x, digits = 3, format = "f"))
  }
  if (var_sigla %in% c("bio_1", "bio_15", "dist_rio_km", "distancia_ferrovia_real_1950", 
                       "distancia_ferrovia_sintetica_1950", "pct_solo_latossolos", 
                       "pct_solo_neossolos", "commaquinas", "fabeofi", "casaneg")) {
    return(formatC(x, digits = 2, format = "f"))
  }
  if (ax >= 1000) {
    return(formatC(x, digits = 1, format = "f", big.mark = ","))
  } else if (ax >= 10) {
    return(formatC(x, digits = 2, format = "f"))
  } else {
    return(formatC(x, digits = 3, format = "f"))
  }
}

fmt_diff <- function(diff, pval, var_sigla, is_log = FALSE) {
  num_str <- fmt_stat(diff, var_sigla, is_log)
  if (is.na(pval)) return(num_str)
  stars <- ""
  if (pval < 0.01) stars <- "^{***}"
  else if (pval < 0.05) stars <- "^{**}"
  else if (pval < 0.10) stars <- "^{*}"
  
  if (stars != "") {
    return(paste0(num_str, "$", stars, "$"))
  } else {
    return(num_str)
  }
}

# ==============================================================================
# 1. TABELA DE ESTATÍSTICAS DESCRITIVAS EM INGLÊS (PARA papereng.tex)
# ==============================================================================
paineis <- unique(stats$painel)

paineis_map_en <- c(
  "Painel A: Tratamento e Instrumentos (1950)" = "Panel A: Railway Treatment and Instrumental Variables",
  "Painel B: Controles Pré-Determinados" = "Panel B: Predetermined Geographic and Environmental Controls",
  "Painel C: Variáveis Dependentes Contemporâneas" = "Panel C: Primary Long-Run Economic and Social Outcomes",
  "Painel D: Mecanismos Históricos (Censo 1920)" = "Panel D: Historical Technology Adoption Mechanisms (1920 Census)"
)

tex_desc_en <- c(
  "\\begin{table}[!htbp]",
  "\\centering",
  "\\scriptsize",
  "\\setlength{\\tabcolsep}{4.5pt}",
  "\\renewcommand{\\arraystretch}{0.90}",
  "\\caption{Descriptive Statistics of Variables Used in Econometric Estimations}",
  "\\label{tab:descriptive_statistics_estimations}",
  "\\resizebox{\\textwidth}{!}{%",
  "\\begin{tabular}{llcccccc}",
  "\\toprule",
  "\\textbf{Variable} & \\textbf{Unit} & \\textbf{Obs.} & \\textbf{Mean} & \\textbf{Std. Dev.} & \\textbf{Min} & \\textbf{Median} & \\textbf{Max} \\\\",
  "\\midrule"
)

for (p in paineis) {
  p_en <- paineis_map_en[p]
  sub_df <- stats |> filter(painel == p)
  tex_desc_en <- c(
    tex_desc_en,
    sprintf("\\multicolumn{8}{l}{\\textit{\\textbf{%s}}} \\\\[2pt]", p_en)
  )
  for (j in 1:nrow(sub_df)) {
    r <- sub_df[j, ]
    var_label <- r$nome_en
    if (r$is_log) {
      var_label <- paste0("\\quad ", var_label)
    }
    unit_label <- r$unidade_en
    m_str   <- fmt_stat(r$media, r$sigla, r$is_log)
    sd_str  <- fmt_stat(r$dp, r$sigla, r$is_log)
    min_str <- fmt_stat(r$min, r$sigla, r$is_log)
    med_str <- fmt_stat(r$mediana, r$sigla, r$is_log)
    max_str <- fmt_stat(r$max, r$sigla, r$is_log)
    
    tex_desc_en <- c(
      tex_desc_en,
      sprintf("%s & %s & %d & %s & %s & %s & %s & %s \\\\",
              var_label, unit_label, r$n, m_str, sd_str, min_str, med_str, max_str)
    )
  }
  if (p != tail(paineis, 1)) {
    tex_desc_en <- c(tex_desc_en, "\\midrule")
  }
}

tex_desc_en <- c(
  tex_desc_en,
  "\\bottomrule",
  "\\end{tabular}",
  "}",
  "\\begin{minipage}{0.98\\textwidth}",
  "\\vspace{4pt}",
  "\\scriptsize \\textit{Notes:} Sample consists of Minimum Comparable Areas (MCAs) in Northeast Brazil utilized in the primary 1950 estimation sample ($N = 1,232$), excluding 91 historical railway terminal nodes to preclude terminal-selection bias. Climatic controls (Bio 1, Bio 12, Bio 15) originate from WorldClim v2; hydrographic indicators from ANA/IBGE; soil data from Embrapa/IBGE ($N = 1,230$ due to missing soil coverage in 2 coastal MCAs); municipal GDP and population from IBGE and Ipeadata; urbanization rates and MHDI indicators from IBGE Censuses and Atlas Brasil (UNDP/IPEA); and historical 1920 agricultural and commercial records from the 1920 Demographic and Agricultural Census ($N = 1,107$ for establishment ratios with positive agricultural establishments). Logarithmic transformations represent exact dependent and mechanism variables as entered in the second-stage 2SLS and OLS models.",
  "\\end{minipage}",
  "\\end{table}\n"
)

writeLines(tex_desc_en, file.path(dir_tabelas, "tabela_descritivas_estimacoes_en.tex"))
cat("✓ Salvo: 03-resultados/tabelas/tabela_descritivas_estimacoes_en.tex\n")

# ==============================================================================
# 2. TABELA DE ESTATÍSTICAS DESCRITIVAS EM PORTUGUÊS
# ==============================================================================
paineis_map_pt <- c(
  "Painel A: Tratamento e Instrumentos (1950)" = "Painel A: Tratamento Ferroviário e Variáveis Instrumentais",
  "Painel B: Controles Pré-Determinados" = "Painel B: Controles Físico-Geográficos Pré-Determinados",
  "Painel C: Variáveis Dependentes Contemporâneas" = "Painel C: Principais Variáveis Dependentes de Longo Prazo",
  "Painel D: Mecanismos Históricos (Censo 1920)" = "Painel D: Mecanismos de Adoção Tecnológica (Censo de 1920)"
)

tex_desc_pt <- c(
  "\\begin{table}[!htbp]",
  "\\centering",
  "\\scriptsize",
  "\\setlength{\\tabcolsep}{4.5pt}",
  "\\renewcommand{\\arraystretch}{0.90}",
  "\\caption{Estatísticas Descritivas das Variáveis Empregadas nas Estimações}",
  "\\label{tab:estatisticas_descritivas_estimacoes_pt}",
  "\\resizebox{\\textwidth}{!}{%",
  "\\begin{tabular}{llcccccc}",
  "\\toprule",
  "\\textbf{Variável} & \\textbf{Unidade} & \\textbf{Obs.} & \\textbf{Média} & \\textbf{Desvio-Padrão} & \\textbf{Mínimo} & \\textbf{Mediana} & \\textbf{Máximo} \\\\",
  "\\midrule"
)

for (p in paineis) {
  p_pt <- paineis_map_pt[p]
  sub_df <- stats |> filter(painel == p)
  tex_desc_pt <- c(
    tex_desc_pt,
    sprintf("\\multicolumn{8}{l}{\\textit{\\textbf{%s}}} \\\\[2pt]", p_pt)
  )
  for (j in 1:nrow(sub_df)) {
    r <- sub_df[j, ]
    var_label <- r$nome_pt
    if (r$is_log) {
      var_label <- paste0("\\quad ", var_label)
    }
    unit_label <- r$unidade_pt
    m_str   <- fmt_stat(r$media, r$sigla, r$is_log)
    sd_str  <- fmt_stat(r$dp, r$sigla, r$is_log)
    min_str <- fmt_stat(r$min, r$sigla, r$is_log)
    med_str <- fmt_stat(r$mediana, r$sigla, r$is_log)
    max_str <- fmt_stat(r$max, r$sigla, r$is_log)
    
    tex_desc_pt <- c(
      tex_desc_pt,
      sprintf("%s & %s & %d & %s & %s & %s & %s & %s \\\\",
              var_label, unit_label, r$n, m_str, sd_str, min_str, med_str, max_str)
    )
  }
  if (p != tail(paineis, 1)) {
    tex_desc_pt <- c(tex_desc_pt, "\\midrule")
  }
}

tex_desc_pt <- c(
  tex_desc_pt,
  "\\bottomrule",
  "\\end{tabular}",
  "}",
  "\\begin{minipage}{0.98\\textwidth}",
  "\\vspace{4pt}",
  "\\scriptsize \\textit{Notas:} Amostra composta pelas Áreas Mínimas Comparáveis (AMCs) do Nordeste brasileiro utilizadas na amostra de estimação principal de 1950 ($N = 1.232$), após a exclusão estrita de 91 nós terminais da rede ferroviária para evitar viés de seleção das pontas de linha. Controles climáticos (Bio 1, Bio 12, Bio 15) provêm do WorldClim v2; variáveis hidrográficas da ANA/IBGE; dados pedológicos da Embrapa/IBGE ($N = 1.230$ em virtude de 2 AMCs litorâneas sem classificação de solo); PIB municipal e população do IBGE e Ipeadata; taxas de urbanização e IDHM dos Censos Demográficos e Atlas Brasil (PNUD/IPEA); e indicadores históricos de 1920 do Censo Demográfico e Agrícola de 1920 ($N = 1.107$ nas proporções com estabelecimentos positivos). As variáveis com transformações em logaritmo representam exatamente as formas funcionais estimadas nos modelos de segundo estágio (2SLS) e OLS.",
  "\\end{minipage}",
  "\\end{table}\n"
)

writeLines(tex_desc_pt, file.path(dir_tabelas, "tabela_descritivas_estimacoes_pt.tex"))
cat("✓ Salvo: 03-resultados/tabelas/tabela_descritivas_estimacoes_pt.tex\n")

# ==============================================================================
# 3. TABELA DE BALANÇO E TESTES DE DIFERENÇA DE MÉDIAS (EM INGLÊS)
# ==============================================================================
tex_bal_en <- c(
  "\\begin{table}[!htbp]",
  "\\centering",
  "\\scriptsize",
  "\\setlength{\\tabcolsep}{4.0pt}",
  "\\renewcommand{\\arraystretch}{0.90}",
  "\\caption{Covariate Balance and Difference-in-Means: Treated vs. Control AMCs (1950 Sample)}",
  "\\label{tab:covariate_balance_1950}",
  "\\resizebox{\\textwidth}{!}{%",
  "\\begin{tabular}{lcccccc}",
  "\\toprule",
  "& \\multicolumn{2}{c}{\\textbf{Railway Exposed ($N=347$)}} & \\multicolumn{2}{c}{\\textbf{Unexposed ($N=885$)}} & \\textbf{Difference} & \\textbf{Normalized} \\\\",
  "\\cmidrule(lr){2-3} \\cmidrule(lr){4-5}",
  "\\textbf{Variable} & \\textbf{Mean} & \\textbf{(Std. Dev.)} & \\textbf{Mean} & \\textbf{(Std. Dev.)} & \\textbf{in Means} & \\textbf{Diff. ($\\Delta$)} \\\\",
  "\\midrule"
)

for (p in paineis) {
  p_en <- paineis_map_en[p]
  sub_df <- stats |> filter(painel == p)
  tex_bal_en <- c(
    tex_bal_en,
    sprintf("\\multicolumn{7}{l}{\\textit{\\textbf{%s}}} \\\\[2pt]", p_en)
  )
  for (j in 1:nrow(sub_df)) {
    r <- sub_df[j, ]
    var_label <- r$nome_en
    if (r$is_log) {
      var_label <- paste0("\\quad ", var_label)
    }
    
    mt_str <- fmt_stat(r$media_trat, r$sigla, r$is_log)
    sdt_str <- fmt_stat(r$dp_trat, r$sigla, r$is_log)
    mc_str <- fmt_stat(r$media_ctrl, r$sigla, r$is_log)
    sdc_str <- fmt_stat(r$dp_ctrl, r$sigla, r$is_log)
    diff_str <- fmt_diff(r$diff_medias, r$p_valor_t, r$sigla, r$is_log)
    ndiff_str <- formatC(r$norm_diff, digits = 3, format = "f")
    
    tex_bal_en <- c(
      tex_bal_en,
      sprintf("%s & %s & (%s) & %s & (%s) & %s & %s \\\\",
              var_label, mt_str, sdt_str, mc_str, sdc_str, diff_str, ndiff_str)
    )
  }
  if (p != tail(paineis, 1)) {
    tex_bal_en <- c(tex_bal_en, "\\midrule")
  }
}

tex_bal_en <- c(
  tex_bal_en,
  "\\bottomrule",
  "\\end{tabular}",
  "}",
  "\\begin{minipage}{0.98\\textwidth}",
  "\\vspace{4pt}",
  "\\scriptsize \\textit{Notes:} Sample consists of 1,232 Minimum Comparable Areas (MCAs) in Northeast Brazil in the 1950 estimation sample, excluding 91 railway terminal nodes. AMCs are classified as 'Railway Exposed' if their 5 km real railway buffer density in 1950 is strictly positive ($N = 347$), and 'Unexposed' otherwise ($N = 885$). Normalized Difference is computed following Imbens and Wooldridge (2009): $\\Delta = (\\bar{X}_{T} - \\bar{X}_{C}) / \\sqrt{(s_T^2 + s_C^2)/2}$. As a rule of thumb, $|\\Delta| \\le 0.25$ indicates that distributions are adequately balanced. Asterisks in Difference in Means denote Welch's two-sample $t$-test significance: $^{***}p<0.01$, $^{**}p<0.05$, $^{*}p<0.10$.",
  "\\end{minipage}",
  "\\end{table}\n"
)

writeLines(tex_bal_en, file.path(dir_tabelas, "tabela_balanco_estimacoes_en.tex"))
cat("✓ Salvo: 03-resultados/tabelas/tabela_balanco_estimacoes_en.tex\n")

# ==============================================================================
# 4. TABELA DE BALANÇO E TESTES DE DIFERENÇA DE MÉDIAS (EM PORTUGUÊS)
# ==============================================================================
tex_bal_pt <- c(
  "\\begin{table}[!htbp]",
  "\\centering",
  "\\scriptsize",
  "\\setlength{\\tabcolsep}{4.0pt}",
  "\\renewcommand{\\arraystretch}{0.90}",
  "\\caption{Balanço de Covariáveis e Diferença de Médias: Tratadas vs. Controle (Amostra de 1950)}",
  "\\label{tab:balanco_covariaveis_estimacoes_pt}",
  "\\resizebox{\\textwidth}{!}{%",
  "\\begin{tabular}{lcccccc}",
  "\\toprule",
  "& \\multicolumn{2}{c}{\\textbf{Com Ferrovia ($N=347$)}} & \\multicolumn{2}{c}{\\textbf{Sem Ferrovia ($N=885$)}} & \\textbf{Diferença} & \\textbf{Diferença} \\\\",
  "\\cmidrule(lr){2-3} \\cmidrule(lr){4-5}",
  "\\textbf{Variável} & \\textbf{Média} & \\textbf{(DP)} & \\textbf{Média} & \\textbf{(DP)} & \\textbf{de Médias} & \\textbf{Normalizada ($\\Delta$)} \\\\",
  "\\midrule"
)

for (p in paineis) {
  p_pt <- paineis_map_pt[p]
  sub_df <- stats |> filter(painel == p)
  tex_bal_pt <- c(
    tex_bal_pt,
    sprintf("\\multicolumn{7}{l}{\\textit{\\textbf{%s}}} \\\\[2pt]", p_pt)
  )
  for (j in 1:nrow(sub_df)) {
    r <- sub_df[j, ]
    var_label <- r$nome_pt
    if (r$is_log) {
      var_label <- paste0("\\quad ", var_label)
    }
    
    mt_str <- fmt_stat(r$media_trat, r$sigla, r$is_log)
    sdt_str <- fmt_stat(r$dp_trat, r$sigla, r$is_log)
    mc_str <- fmt_stat(r$media_ctrl, r$sigla, r$is_log)
    sdc_str <- fmt_stat(r$dp_ctrl, r$sigla, r$is_log)
    diff_str <- fmt_diff(r$diff_medias, r$p_valor_t, r$sigla, r$is_log)
    ndiff_str <- formatC(r$norm_diff, digits = 3, format = "f")
    
    tex_bal_pt <- c(
      tex_bal_pt,
      sprintf("%s & %s & (%s) & %s & (%s) & %s & %s \\\\",
              var_label, mt_str, sdt_str, mc_str, sdc_str, diff_str, ndiff_str)
    )
  }
  if (p != tail(paineis, 1)) {
    tex_bal_pt <- c(tex_bal_pt, "\\midrule")
  }
}

tex_bal_pt <- c(
  tex_bal_pt,
  "\\bottomrule",
  "\\end{tabular}",
  "}",
  "\\begin{minipage}{0.98\\textwidth}",
  "\\vspace{4pt}",
  "\\scriptsize \\textit{Notas:} Amostra de 1.232 Áreas Mínimas Comparáveis (AMCs) do Nordeste brasileiro na especificação de 1950, excluindo-se 91 nós terminais históricos. As AMCs são classificadas como 'Com Ferrovia' caso possuam densidade de buffer de 5 km da ferrovia real em 1950 estritamente positiva ($N = 347$), e 'Sem Ferrovia' caso contrário ($N = 885$). A Diferença Normalizada segue a métrica de Imbens e Wooldridge (2009): $\\Delta = (\\bar{X}_{T} - \\bar{X}_{C}) / \\sqrt{(s_T^2 + s_C^2)/2}$, onde $|\\Delta| \\le 0,25$ indica balanceamento satisfatório. Asteriscos na coluna de Diferença de Médias indicam a significância estatística do teste $t$ de Welch: $^{***}p<0,01$, $^{**}p<0,05$, $^{*}p<0,10$.",
  "\\end{minipage}",
  "\\end{table}\n"
)

writeLines(tex_bal_pt, file.path(dir_tabelas, "tabela_balanco_estimacoes_pt.tex"))
cat("✓ Salvo: 03-resultados/tabelas/tabela_balanco_estimacoes_pt.tex\n")
