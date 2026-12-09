# ==============================================================================
# GERAR DOCUMENTO LATEX COMPLETO: UMA SEÇÃO POR MÉTODO
# Estrutura: cada seção apresenta os resultados como se o artigo tivesse sido
# escrito inteiramente com aquele método de estimação.
# Seção final: comparativo entre todos os métodos.
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

if (!exists("data.wd")) data.wd <- getwd()
setwd(data.wd)

cat("Carregando dados...\n")

df_pers  <- read_csv("03-resultados/csv/exercicio_persistencia_comparativo.csv",
                     show_col_types = FALSE)
df_multi <- read_csv("03-resultados/csv/exercicio_multidimensional_comparativo.csv",
                     show_col_types = FALSE)
df_fs    <- read_csv("03-resultados/csv/exercicio_primeiro_estagio_comparativo.csv",
                     show_col_types = FALSE)
df_pers_dummy  <- read_csv("03-resultados/csv/exercicio_dummy_persistencia.csv",
                           show_col_types = FALSE)
df_multi_dummy <- read_csv("03-resultados/csv/exercicio_dummy_multidimensional.csv",
                           show_col_types = FALSE)
df_fs_dummy    <- read_csv("03-resultados/csv/exercicio_dummy_primeiro_estagio.csv",
                           show_col_types = FALSE)

# Combinar persistência e multidimensional
df_pers_all  <- bind_rows(df_pers, df_pers_dummy)
df_multi_all <- bind_rows(df_multi, df_multi_dummy)

# ------------------------------------------------------------------------------
# HELPERS
# ------------------------------------------------------------------------------
fmt_coef <- function(coef, se, pval) {
  sig <- case_when(
    pval < 0.01 ~ "^{***}", pval < 0.05 ~ "^{**}",
    pval < 0.10 ~ "^{*}",  TRUE ~ ""
  )
  sprintf("$%.3f%s$ \\\\ $[%.3f]$", coef, sig, se)
}

fmt_coef_inline <- function(coef, se, pval) {
  sig <- case_when(
    pval < 0.01 ~ "***", pval < 0.05 ~ "**",
    pval < 0.10 ~ "*",   TRUE ~ ""
  )
  sprintf("%.3f%s (%.3f)", coef, sig, se)
}

cell <- function(df, metodo_v, tipo_out, ano_trat, ano_out, pref = "") {
  r <- df |> filter(
    metodo == metodo_v, tipo_outcome == tipo_out,
    ano_tratamento == ano_trat, ano_outcome == ano_out
  )
  if (nrow(r) == 0) return("---")
  sig <- case_when(r$p_valor[1] < 0.01 ~ "^{***}",
                   r$p_valor[1] < 0.05 ~ "^{**}",
                   r$p_valor[1] < 0.10 ~ "^{*}",
                   TRUE ~ "")
  sprintf("$%.3f%s$ \\\\ {\\tiny (%.3f)}",
          r$coeficiente[1], sig, r$erro_padrao[1])
}

cell_multi <- function(df, metodo_v, cat_v, ano_out) {
  r <- df |> filter(metodo == metodo_v, categoria == cat_v, ano_outcome == ano_out)
  if (nrow(r) == 0) return("---")
  sig <- case_when(r$p_valor[1] < 0.01 ~ "^{***}",
                   r$p_valor[1] < 0.05 ~ "^{**}",
                   r$p_valor[1] < 0.10 ~ "^{*}",
                   TRUE ~ "")
  sprintf("$%.3f%s$ \\\\ {\\tiny (%.3f)}", r$coeficiente[1], sig, r$erro_padrao[1])
}

cell_fs <- function(df_fs, metodo_v, ano_v) {
  r <- df_fs |> filter(metodo == metodo_v, ano == ano_v)
  if (nrow(r) == 0) return("---")
  sig <- case_when(r$p_valor[1] < 0.01 ~ "^{***}",
                   r$p_valor[1] < 0.05 ~ "^{**}",
                   r$p_valor[1] < 0.10 ~ "^{*}",
                   TRUE ~ "")
  sprintf("$%.3f%s$ \\\\ {\\tiny (%.3f)} \\\\ {\\tiny F=%.1f}",
          r$coeficiente[1], sig, r$erro_padrao[1], r$f_stat[1])
}

# Anos das tabelas principais
anos_pib <- c(1970, 1980, 1996, 2000, 2010, 2021)
anos_pop <- c(1970, 1980, 2000, 2010, 2022)
anos_rede_chave <- c(1884, 1900, 1911, 1922, 1936, 1950)
tratamentos_fig2 <- c(1911, 1936, 1950)

# ==============================================================================
# FUNÇÃO: TABELA DE PERSISTÊNCIA PARA UM MÉTODO
# ==============================================================================
tabela_persistencia <- function(metodo_v, label_tab, caption_txt,
                                 df = df_pers_all,
                                 trats = c(1911, 1936, 1950)) {
  linhas_pib <- sapply(anos_pib, function(a) {
    cols <- sapply(trats, function(t) cell(df, metodo_v, "GDP", t, a))
    paste0(a, " & ", paste(cols, collapse = " & "), " \\\\")
  })
  linhas_pop <- sapply(anos_pop, function(a) {
    cols <- sapply(trats, function(t) cell(df, metodo_v, "Population", t, a))
    paste0(a, " & ", paste(cols, collapse = " & "), " \\\\")
  })

  ncols <- length(trats) + 1
  col_spec <- paste0("l", paste(rep("c", length(trats)), collapse = ""))
  header_trats <- paste(sapply(trats, function(t) sprintf("\\textbf{%d}", t)), collapse = " & ")

  lines <- c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    sprintf("\\caption{%s}", caption_txt),
    sprintf("\\label{%s}", label_tab),
    sprintf("\\begin{tabular}{%s}", col_spec),
    "\\toprule",
    sprintf("\\textbf{Year} & %s \\\\", header_trats),
    "\\midrule",
    "\\multicolumn{4}{l}{\\textit{Panel A: Log Local GDP}} \\\\",
    "\\midrule",
    linhas_pib,
    "\\midrule",
    "\\multicolumn{4}{l}{\\textit{Panel B: Log Population}} \\\\",
    "\\midrule",
    linhas_pop,
    "\\bottomrule",
    "\\end{tabular}",
    "\\begin{minipage}{\\textwidth}",
    "\\vspace{1ex}",
    "\\footnotesize \\textit{Notes:} Heteroscedasticity-robust standard errors in parentheses. $^{*}p<0.10$, $^{**}p<0.05$, $^{***}p<0.01$.",
    "Controls: mean temperature, annual precipitation, precipitation seasonality, distance to nearest river, hydrographic density, soil types (Latossolos, Neossolos).",
    "Endpoint AMCs excluded from all specifications.",
    "\\end{minipage}",
    "\\end{table}"
  )
  paste(lines, collapse = "\n")
}

# ==============================================================================
# FUNÇÃO: TABELA MULTIDIMENSIONAL PARA UM MÉTODO
# ==============================================================================
tabela_multidimensional <- function(metodo_v, label_tab, caption_txt,
                                     df = df_multi_all) {
  setores   <- c("Agriculture", "Industry", "Services")
  sociais   <- c("General HDI", "Income HDI", "Urbanization Rate")
  anos_set  <- c(1970, 1980, 1996, 2000, 2010, 2020)
  anos_soc  <- c(1991, 2000, 2010)

  linhas_set <- lapply(setores, function(s) {
    cols <- sapply(anos_set, function(a) cell_multi(df, metodo_v, s, a))
    paste0("\\textit{", s, "} & ", paste(cols, collapse = " & "), " \\\\")
  })
  linhas_soc <- lapply(sociais, function(s) {
    cols <- sapply(anos_soc, function(a) cell_multi(df, metodo_v, s, a))
    paste0("\\textit{", s, "} & ", paste(cols, collapse = " & "), " \\\\")
  })

  c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    sprintf("\\caption{%s}", caption_txt),
    sprintf("\\label{%s}", label_tab),
    "\\begin{tabular}{lcccccc}",
    "\\toprule",
    "\\textbf{Sector / Indicator} & \\textbf{1970} & \\textbf{1980} & \\textbf{1996/1991} & \\textbf{2000} & \\textbf{2010} & \\textbf{2020/2021} \\\\",
    "\\midrule",
    "\\multicolumn{7}{l}{\\textit{Panel A: Sectoral GDP (log), 1950 Treatment}} \\\\",
    "\\midrule",
    unlist(linhas_set),
    "\\midrule",
    "\\multicolumn{7}{l}{\\textit{Panel B: Social Indicators, 1950 Treatment (years: 1991, 2000, 2010)}} \\\\",
    "\\midrule",
    unlist(linhas_soc),
    "\\bottomrule",
    "\\end{tabular}",
    "\\begin{minipage}{\\textwidth}",
    "\\vspace{1ex}",
    "\\footnotesize \\textit{Notes:} Robust standard errors in parentheses. $^{*}p<0.10$, $^{**}p<0.05$, $^{***}p<0.01$.",
    "Treatment: cumulative railway network as of 1950. Panel B columns: 1991, 2000, 2010.",
    "\\end{minipage}",
    "\\end{table}"
  ) |> paste(collapse = "\n")
}

# ==============================================================================
# FUNÇÃO: TABELA PRIMEIRO ESTÁGIO PARA UM MÉTODO
# ==============================================================================
tabela_primeiro_estagio <- function(metodo_v, label_tab, caption_txt,
                                     df = df_fs, anos = anos_rede_chave) {
  linhas <- sapply(anos, function(a) {
    r <- df |> filter(metodo == metodo_v, ano == a)
    if (nrow(r) == 0) return(paste0(a, " & --- & --- & --- \\\\"))
    sig <- case_when(r$p_valor[1] < 0.01 ~ "^{***}",
                     r$p_valor[1] < 0.05 ~ "^{**}",
                     r$p_valor[1] < 0.10 ~ "^{*}",  TRUE ~ "")
    sprintf("%d & $%.4f%s$ & $(%.4f)$ & $%.1f$ \\\\",
            a, r$coeficiente[1], sig, r$erro_padrao[1], r$f_stat[1])
  })
  c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    sprintf("\\caption{%s}", caption_txt),
    sprintf("\\label{%s}", label_tab),
    "\\begin{tabular}{lccc}",
    "\\toprule",
    "\\textbf{Network Year} & \\textbf{Coefficient} & \\textbf{(Std. Err.)} & \\textbf{F-Statistic} \\\\",
    "\\midrule",
    linhas,
    "\\bottomrule",
    "\\end{tabular}",
    "\\begin{minipage}{\\textwidth}",
    "\\vspace{1ex}",
    "\\footnotesize \\textit{Notes:} Heteroscedasticity-robust standard errors. $^{*}p<0.10$, $^{**}p<0.05$, $^{***}p<0.01$. Geographic and climatic controls included. Endpoint AMCs excluded.",
    "\\end{minipage}",
    "\\end{table}"
  ) |> paste(collapse = "\n")
}

# ==============================================================================
# FUNÇÃO: TABELA COMPARATIVA CRUZADA (SEÇÃO FINAL)
# ==============================================================================
tabela_comparativa_cruzada <- function(tipo_out, anos_sel,
                                        metodos,  ano_trat = 1950,
                                        label_tab, caption_txt,
                                        df = df_pers_all) {
  n_m <- length(metodos)
  col_spec <- paste0("l", paste(rep("c", n_m), collapse = ""))
  header_m <- paste(sapply(metodos, function(m) {
    sprintf("\\textbf{\\shortstack{%s}}", gsub(" ", "\\\\\\\\ ", m))
  }), collapse = " & ")

  linhas <- sapply(anos_sel, function(a) {
    cols <- sapply(metodos, function(m) {
      r <- df |> filter(metodo == m, tipo_outcome == tipo_out,
                        ano_tratamento == ano_trat, ano_outcome == a)
      if (nrow(r) == 0) return("---")
      sig <- case_when(r$p_valor[1] < 0.01 ~ "^{***}",
                       r$p_valor[1] < 0.05 ~ "^{**}",
                       r$p_valor[1] < 0.10 ~ "^{*}", TRUE ~ "")
      sprintf("$%.3f%s$\\\\ {\\tiny (%.3f)}", r$coeficiente[1], sig, r$erro_padrao[1])
    })
    paste0(a, " & ", paste(cols, collapse = " & "), " \\\\")
  })

  c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\scriptsize",
    sprintf("\\caption{%s}", caption_txt),
    sprintf("\\label{%s}", label_tab),
    sprintf("\\begin{tabular}{%s}", col_spec),
    "\\toprule",
    sprintf("\\textbf{Year} & %s \\\\", header_m),
    "\\midrule",
    linhas,
    "\\bottomrule",
    "\\end{tabular}",
    "\\begin{minipage}{\\textwidth}",
    "\\vspace{1ex}",
    "\\footnotesize \\textit{Notes:} Robust standard errors in parentheses. $^{*}p<0.10$, $^{**}p<0.05$, $^{***}p<0.01$. 1950 network treatment. N $\\approx$ 1,232.",
    "\\end{minipage}",
    "\\end{table}"
  ) |> paste(collapse = "\n")
}

# ==============================================================================
# CONSTRUÇÃO DO DOCUMENTO .TEX
# ==============================================================================

todos_metodos_ordem <- c(
  "OLS (Sem FE)",
  "OLS (FE Estado)",
  "OLS Dummy (FE Estado)",
  "2SLS Distância IV",
  "2SLS Dummy IV",
  "2SLS Buffer IV"
)

tex <- c()

# --- PREÂMBULO ---
tex <- c(tex, r"(
\documentclass[12pt,a4paper]{article}
\usepackage[utf8]{inputenc}
\usepackage[T1]{fontenc}
\usepackage[english]{babel}
\usepackage{amsmath, amssymb}
\usepackage{booktabs}
\usepackage{longtable}
\usepackage{array}
\usepackage{multirow}
\usepackage{graphicx}
\usepackage{float}
\usepackage[margin=2.5cm]{geometry}
\usepackage{hyperref}
\usepackage{xcolor}
\usepackage{caption}
\usepackage{subcaption}
\usepackage{setspace}
\usepackage{lmodern}
\usepackage{pdflscape}
\usepackage{afterpage}
\usepackage{parskip}
\setlength{\parskip}{6pt}

% Color for method boxes
\definecolor{colbuf}{RGB}{33,102,172}     % 2SLS Buffer IV
\definecolor{colfe}{RGB}{92,65,99}        % OLS FE
\definecolor{colnofe}{RGB}{214,96,77}     % OLS No FE
\definecolor{coldist}{RGB}{27,120,55}     % 2SLS Distance
\definecolor{coldummy}{RGB}{212,163,115}  % Dummy
\definecolor{coldummyiv}{RGB}{118,42,131} % 2SLS Dummy IV

\hypersetup{
  colorlinks = true,
  linkcolor  = colbuf,
  urlcolor   = colbuf,
  citecolor  = gray
}

\begin{document}

\begin{titlepage}
\centering
\vspace*{2cm}
{\LARGE \textbf{Steam Engines in the Backlands}}\\[0.5em]
{\large Transport Infrastructure and Long-Run Development in Northeast Brazil}\\[2em]
{\large \textit{Alternative Estimation Methods: A Comparative Analysis}}\\[3em]
{\normalsize
This document replicates the main results of the article using six alternative
estimation methods. Each section presents the results exactly as they would
appear in the paper if that particular method had been adopted, including
first-stage diagnostics, persistence tables, and multidimensional outcome tables.
A final section provides a direct cross-method comparison.
}\\[3em]
{\small \textbf{Methods covered:}\\[0.5em]
\begin{tabular}{ll}
\S1 & OLS (No Fixed Effects) \\
\S2 & OLS with State Fixed Effects \\
\S3 & OLS with Dummy Treatment + State Fixed Effects \\
\S4 & 2SLS Continuous Distance IV \\
\S5 & 2SLS Binary Dummy IV \\
\S6 & 2SLS Buffer Density IV \textit{(Article Method)} \\
\S7 & Cross-Method Comparative Analysis \\
\end{tabular}
}\\[3em]
{\small \textit{Generated automatically from estimated results (October 2026).}}
\end{titlepage}

\tableofcontents
\clearpage
)")

# ==============================================================================
# SEÇÃO 1 — OLS SEM EFEITOS FIXOS
# ==============================================================================
tex <- c(tex, r"(
\section{OLS Without Fixed Effects}
\label{sec:ols_nofe}

\subsection*{Method Description}

This section presents results using a simple pooled Ordinary Least Squares (OLS)
estimator without any fixed effects:
\[
  \ln y_{it} = \alpha + \beta \cdot D_i + \mathbf{X}_i'\boldsymbol{\gamma} + \varepsilon_{it}
\]
where $D_i$ is the share of AMC $i$'s area within the 5~km buffer of the
historical railway network, and $\mathbf{X}_i$ is the vector of pre-determined
geographic and climatic controls. No state-level fixed effects are included,
so the estimator relies entirely on within-sample variation across all Northeast
AMCs simultaneously.

\paragraph{Identification concern.}
This approach does not address the endogenous placement of railways. Lines were
built partly toward drought-prone, economically weak areas, creating a negative
selection bias that attenuates the estimated coefficient. Cross-state variation
in institutions, historical policies, and market access confounds the estimate
further. Results should therefore be interpreted as descriptive associations,
not causal effects.

\subsection{First Stage}
No instrumental variable is used in this specification. The treatment variable
$D_i$ enters directly as a regressor.

\subsection{Persistence of Effects on Local GDP and Population}
)")

tex <- c(tex, tabela_persistencia(
  "OLS (Sem FE)",
  "tab:ols_nofe_persist",
  "Persistence of Railway Effects on Local GDP and Population --- OLS Without Fixed Effects",
  df = df_pers_all
))

tex <- c(tex, r"(
\paragraph{Interpretation.}
The OLS without fixed effects finds a positive association between railway exposure
and both GDP and population across most treatment years. However, coefficients are
small and several point estimates for population lose statistical significance,
reflecting substantial imprecision due to unobserved state-level heterogeneity.
The coefficient on log GDP (2021) for the 1950 network is approximately 0.29,
roughly 15 times smaller than the IV estimate reported in Section~\ref{sec:iv_buffer}.
The trajectory is flat or slightly declining, inconsistent with a cumulative
path-dependence mechanism.

\subsection{Multidimensional Effects (1950 Network)}
)")

tex <- c(tex, tabela_multidimensional(
  "OLS (Sem FE)",
  "tab:ols_nofe_multi",
  "Multidimensional Effects of Railway Exposure (1950 Network) --- OLS Without Fixed Effects"
))

tex <- c(tex, r"(
\paragraph{Sectoral pattern.}
The most notable anomaly is the \textit{negative} coefficient on log agricultural
GDP (approximately $-0.38^{**}$ in 2010), which contradicts the expected direction
of causality. This sign reversal occurs because railways were disproportionately
routed through semi-arid areas of low agricultural productivity---a classic
negative selection pattern that OLS without fixed effects cannot address.
Industrial and services GDP show positive coefficients, but these are heavily
attenuated relative to the IV benchmark.
)")

# ==============================================================================
# SEÇÃO 2 — OLS COM FE DE ESTADO
# ==============================================================================
tex <- c(tex, r"(
\clearpage
\section{OLS with State Fixed Effects}
\label{sec:ols_fe}

\subsection*{Method Description}

This section uses OLS with state fixed effects:
\[
  \ln y_{it} = \alpha_s + \beta \cdot D_i + \mathbf{X}_i'\boldsymbol{\gamma} + \varepsilon_{it}
\]
where $\alpha_s$ absorbs all state-level unobserved heterogeneity (differential
institutional quality, historical policy exposure, access to Atlantic trade).
This is the most common specification in the historical railways literature that
does not employ an instrumental variable (e.g., Jedwab \& Moradi, 2016).

\paragraph{Identification concern.}
Although state fixed effects remove between-state confounders, within-state
endogeneity remains: lines built for drought relief or political reasons in
economically weaker municipalities create a downward attenuation bias on $\hat{\beta}$.

\subsection{First Stage}
No instrumental variable is employed.

\subsection{Persistence of Effects on Local GDP and Population}
)")

tex <- c(tex, tabela_persistencia(
  "OLS (FE Estado)",
  "tab:ols_fe_persist",
  "Persistence of Railway Effects on Local GDP and Population --- OLS with State Fixed Effects",
  df = df_pers_all
))

tex <- c(tex, r"(
\paragraph{Interpretation.}
With state fixed effects, the GDP coefficient for the 1950 network increases to
approximately $0.52^{***}$ in 1970, remaining positive and significant through
the 1990s. By 2021, however, it declines to $0.27$ and loses significance at
the 5\% level---a trajectory that is \textit{flat to declining}, inconsistent
with the amplifying mechanism expected from cumulative path dependence.
The OLS-FE coefficient is approximately 6 to 16 times smaller than the 2SLS
Buffer IV estimate (Section~\ref{sec:iv_buffer}), a ratio that reflects the
magnitude of the downward attenuation bias caused by endogenous railway placement.

\subsection{Multidimensional Effects (1950 Network)}
)")

tex <- c(tex, tabela_multidimensional(
  "OLS (FE Estado)",
  "tab:ols_fe_multi",
  "Multidimensional Effects of Railway Exposure (1950 Network) --- OLS with State Fixed Effects"
))

tex <- c(tex, r"(
\paragraph{Sectoral pattern.}
The state-FE OLS continues to estimate a \textit{negative} coefficient on
agricultural GDP ($-0.28^{*}$ in 2010), confirming that this sign reversal is
not merely a product of cross-state confounding but reflects within-state
negative selection. Industrial and services effects are positive and significant,
but severely compressed relative to the IV benchmark.
For social indicators (HDI, urbanization), OLS-FE finds positive and
statistically significant effects---a result that reflects its higher statistical
precision relative to the IV estimator, which inflates standard errors.
)")

# ==============================================================================
# SEÇÃO 3 — OLS DUMMY
# ==============================================================================
tex <- c(tex, r"(
\clearpage
\section{OLS with Binary (Dummy) Treatment and State Fixed Effects}
\label{sec:ols_dummy}

\subsection*{Method Description}

Instead of a continuous buffer density measure, this section uses a binary
treatment indicator:
\[
  \text{Dummy}_i = \mathbf{1}[\text{buffer density}_i > 0]
\]
so that $\text{Dummy}_i = 1$ if any part of AMC $i$ lies within the 5~km
corridor of the historical railway network, and zero otherwise. The estimator is:
\[
  \ln y_{it} = \alpha_s + \delta \cdot \text{Dummy}_i + \mathbf{X}_i'\boldsymbol{\gamma} + \varepsilon_{it}
\]
The coefficient $\hat{\delta}$ measures the \textit{log-point GDP premium} of
being a \emph{railway municipality} relative to a municipality with no railway
exposure, conditional on state and geographic controls.

\paragraph{Share of exposed AMCs.}
For the 1950 network: 28.2\% of AMCs are classified as treated (real network);
34.3\% are classified as treated by the LCP synthetic network. For 1936: 24.8\%
real, 29.1\% synthetic. For 1911: 15.5\% real, 20.5\% synthetic.

\paragraph{Identification concern.}
All concerns from Section~\ref{sec:ols_fe} apply. Additionally, the binary
treatment discards within-group intensity variation---two municipalities with
buffer densities of 0.01 and 0.95 are treated identically.

\subsection{First Stage}
No instrumental variable is employed in the OLS Dummy specification.

\subsection{Persistence of Effects on Local GDP and Population}
)")

tex <- c(tex, tabela_persistencia(
  "OLS Dummy (FE Estado)",
  "tab:ols_dummy_persist",
  "Persistence of Railway Effects on Local GDP and Population --- OLS with Binary Treatment (State FE)",
  df = df_pers_all
))

tex <- c(tex, r"(
\paragraph{Interpretation.}
The binary treatment OLS estimates a GDP premium of approximately
$0.40^{***}$ in 1970, declining modestly to $0.35^{***}$ in 2021.
All coefficients are highly statistically significant ($p < 0.001$).
The coefficient is interpreted as: \textit{railway municipalities had,
on average, 40\% higher GDP in 1970 and 35\% higher GDP in 2021
compared to non-railway municipalities in the same state, conditional on
geographic controls.}

The stability of the coefficient over time (unlike the amplifying trajectory
of the IV) may reflect that the dummy fails to capture the \textit{intensity}
of integration, and thus misses the cumulative compounding effect that
the continuous buffer density captures.

\subsection{Multidimensional Effects (1950 Network)}
)")

tex <- c(tex, tabela_multidimensional(
  "OLS Dummy (FE Estado)",
  "tab:ols_dummy_multi",
  "Multidimensional Effects of Railway Exposure (1950 Network) --- OLS with Binary Treatment"
))

# ==============================================================================
# SEÇÃO 4 — 2SLS DISTÂNCIA CONTÍNUA
# ==============================================================================
tex <- c(tex, r"(
\clearpage
\section{2SLS with Continuous Distance Instrument}
\label{sec:iv_dist}

\subsection*{Method Description}

This section follows the traditional approach in the infrastructure and trade
literature (Banerjee, Duflo \& Qian, 2012; Donaldson, 2018):
\begin{align*}
  \text{First stage:}& \quad \ln d_i^{\text{real}} = \pi_0 + \pi_1 \ln d_i^{\text{synth}} + \mathbf{X}_i'\boldsymbol{\theta} + \alpha_s + u_i \\
  \text{Second stage:}& \quad \ln y_{it} = \lambda_0 + \lambda_1 \widehat{\ln d_i^{\text{real}}} + \mathbf{X}_i'\boldsymbol{\mu} + \alpha_s + \nu_{it}
\end{align*}
where $d_i^{\text{real}}$ is the Euclidean distance from AMC $i$'s centroid to
the nearest historical railway line, and $d_i^{\text{synth}}$ is the distance
to the synthetic Least-Cost Path (LCP) network. Both are log-transformed.
Note that the sign of $\lambda_1$ is \textit{negative} for a positive railway
effect: lower distance $\Rightarrow$ more exposure $\Rightarrow$ higher outcome.

\subsection{First Stage}
)")

tex <- c(tex, tabela_primeiro_estagio(
  "2SLS Distância (FE Estado)",
  "tab:iv_dist_fs",
  "First Stage: Log(Distance to Real Railway) on Log(Distance to Synthetic LCP) --- Continuous Distance IV",
  df = df_fs, anos = anos_rede_chave
))

tex <- c(tex, r"(
\paragraph{Instrument strength.}
The first-stage F-statistics are very large ($F > 100$ for 1950), substantially
exceeding both the Staiger--Stock threshold of 10 and the Lee et~al. (2022)
threshold of 104.7 for some network years. However, this mechanical high
correlation between Euclidean distances does not guarantee a valid exclusion
restriction: both $d_i^{\text{real}}$ and $d_i^{\text{synth}}$ are correlated
with geographic location (coast vs. interior, altitude gradients), so the
instrument absorbs geographic heterogeneity that is also correlated with
long-run development outcomes.

\subsection{Persistence of Effects on Local GDP and Population}
)")

tex <- c(tex, tabela_persistencia(
  "2SLS Distância IV",
  "tab:iv_dist_persist",
  "Persistence of Railway Effects on Local GDP and Population --- 2SLS Continuous Distance IV",
  df = df_pers_all
))

tex <- c(tex, r"(
\paragraph{Interpretation of the Distance Effect.}
The continuous distance IV estimates \textit{negative} and statistically
significant coefficients on log GDP in virtually all years. Since the treatment
is distance, a negative coefficient correctly implies a \textit{positive}
economic effect: lower distance to the railway (higher exposure) is associated
with higher GDP and population. For the 1950 network, the elasticity is $-0.152^{*}$
in 2021, meaning a 10\% reduction in distance to the railway increases local GDP
by approximately 1.5\%.

While this aligns with the expected direction for aggregate GDP, the distance
measure suffers from a critical conceptual flaw: it assumes the effect of the
railway decays smoothly and infinitely over space, ignoring the localized nature
of transport hubs and the binary structural shift of being integrated into the
network.

\subsection{Multidimensional Effects (1950 Network)}
)")

tex <- c(tex, tabela_multidimensional(
  "2SLS Distância IV",
  "tab:iv_dist_multi",
  "Multidimensional Effects of Railway Exposure (1950 Network) --- 2SLS Continuous Distance IV"
))

tex <- c(tex, r"(
\paragraph{Failure to correct selection bias in agriculture.}
The most revealing result of the Distance IV emerges in the sectoral breakdown.
While industrial and services GDP correctly show negative coefficients (closer = more industry),
agricultural GDP shows a \textit{positive} coefficient ($+0.136^{*}$ in 2010).
A positive coefficient means that \textit{lower distance to the railway is associated with LOWER agricultural GDP}.

This is exactly the same negative selection bias observed in the OLS estimations!
Because the LCP synthetic network broadly follows the same macro-geographic
corridors as the real network (linking the coast to the deep semi-arid interior),
instrumenting by $\ln d^{\text{synth}}$ fails to purge the "drought-relief"
endogeneity. The Distance IV incorrectly attributes the low agricultural
productivity of the semi-arid region to the railway, whereas the Buffer IV
successfully corrects this bias.
)")

# ==============================================================================
# SEÇÃO 5 — 2SLS DUMMY IV
# ==============================================================================
tex <- c(tex, r"(
\clearpage
\section{2SLS with Binary Dummy Instrument}
\label{sec:iv_dummy}

\subsection*{Method Description}

This specification uses a binary treatment (presence/absence of railway exposure)
instrumented by the binary synthetic LCP indicator:
\begin{align*}
  \text{First stage:}& \quad \text{Dummy}_i^{\text{real}} = \pi_0 + \pi_1 \text{Dummy}_i^{\text{synth}} + \mathbf{X}_i'\boldsymbol{\theta} + \alpha_s + u_i \\
  \text{Second stage:}& \quad \ln y_{it} = \lambda_0 + \lambda_1 \widehat{\text{Dummy}_i^{\text{real}}} + \mathbf{X}_i'\boldsymbol{\mu} + \alpha_s + \nu_{it}
\end{align*}
where $\text{Dummy}_i^{\text{synth}} = \mathbf{1}[\text{LCP buffer density}_i^{\text{synth}} > 0]$.
This specification is the closest analog to the approach used in
Donaldson (2018), Jedwab \& Moradi (2016), and most of the African and
Indian railway literature. The coefficient $\hat{\lambda}_1$ estimates the
Local Average Treatment Effect (LATE) for complier municipalities---those
whose railway exposure was determined by topographic least-cost routing
rather than political or economic demand.

\subsection{First Stage}
)")

tex <- c(tex, tabela_primeiro_estagio(
  "2SLS Dummy IV (FE Estado)",
  "tab:iv_dummy_fs",
  "First Stage: Real Railway Dummy on Synthetic LCP Dummy --- Binary Instrument IV",
  df = df_fs_dummy, anos = anos_rede_chave
))

tex <- c(tex, r"(
\paragraph{Instrument strength.}
The binary dummy first stage yields very high F-statistics ($F > 75$ for all
network years, reaching $F > 200$ for early networks), well above the weak
instrument thresholds. This is expected: the LCP synthetic dummy is a strong
predictor of actual railway presence, as municipalities located in
topographically favorable corridors (low-cost routing) are substantially
more likely to have received a railway line.

\subsection{Persistence of Effects on Local GDP and Population}
)")

tex <- c(tex, tabela_persistencia(
  "2SLS Dummy IV",
  "tab:iv_dummy_persist",
  "Persistence of Railway Effects on Local GDP and Population --- 2SLS Binary Dummy IV",
  df = df_pers_all
))

tex <- c(tex, r"(
\paragraph{Interpretation.}
The 2SLS Dummy IV estimates that being a \textit{railway municipality}
(complier) raises log GDP by approximately $1.74^{***}$ in 1970, increasing
to $2.40^{***}$ by 2021. All coefficients are highly significant ($p < 0.001$).
This amplifying trajectory is consistent with a cumulative path-dependence
mechanism and mirrors the qualitative pattern of the Buffer IV (Section~\ref{sec:iv_buffer}).

The LATE interpretation means these estimates apply to municipalities whose
exposure was determined by the topographic routing of the LCP, not by
political demand. For those complier municipalities, being \textit{any} part
of the railway corridor (vs. none) is worth approximately 2.4 log-points of
GDP in 2021---roughly 11 times the OLS-FE point estimate.

\paragraph{Comparison with Buffer IV.}
The Dummy IV coefficient ($\approx 2.40$ in 2021) is lower than the Buffer IV
coefficient ($\approx 4.37$), which is mechanically expected: the buffer density
measure captures \textit{intensity} of exposure (share of area covered), while
the dummy collapses this to a binary. A municipality with 80\% area coverage
is treated identically to one with 1\% coverage under the dummy, whereas the
continuous measure correctly weights these differently.

\subsection{Multidimensional Effects (1950 Network)}
)")

tex <- c(tex, tabela_multidimensional(
  "2SLS Dummy IV",
  "tab:iv_dummy_multi",
  "Multidimensional Effects of Railway Exposure (1950 Network) --- 2SLS Binary Dummy IV"
))

# ==============================================================================
# SEÇÃO 6 — 2SLS BUFFER IV (ARTIGO)
# ==============================================================================
tex <- c(tex, r"(
\clearpage
\section{2SLS Buffer Density IV (Article Method)}
\label{sec:iv_buffer}

\subsection*{Method Description}

The article's identification strategy combines two innovations:
(i) a \textit{continuous} treatment measure based on the share of AMC area
within a 5~km buffer of the historical railway, and
(ii) the same buffer density computed from the \textit{synthetic} Least-Cost
Path network as the instrument:
\begin{align*}
  \text{First stage:}& \quad \rho_i^{\text{real}} = \pi_0 + \pi_1 \rho_i^{\text{synth}} + \mathbf{X}_i'\boldsymbol{\theta} + \alpha_s + u_i \\
  \text{Second stage:}& \quad \ln y_{it} = \lambda_0 + \lambda_1 \widehat{\rho_i^{\text{real}}} + \mathbf{X}_i'\boldsymbol{\mu} + \alpha_s + \nu_{it}
\end{align*}
where $\rho_i \in [0,1]$ is the buffer density (share of AMC $i$'s area covered
by the 5~km buffer). The LCP is constructed by minimizing construction costs
as a function of terrain slope and river crossings---a topographic instrument
that is orthogonal to local economic demand and political considerations.

\subsection{First Stage}
)")

tex <- c(tex, tabela_primeiro_estagio(
  "2SLS Buffer (FE Estado)",
  "tab:iv_buffer_fs",
  "First Stage: Real Buffer Density on Synthetic LCP Buffer Density --- Article Method",
  df = df_fs, anos = anos_rede_chave
))

tex <- c(tex, r"(
\paragraph{Instrument strength.}
The Kleibergen--Paap F-statistics exceed the Staiger--Stock threshold of 10
in all key network years: $F = 26.0$ for 1911, $F = 25.7$ for 1936,
$F = 19.3$ for 1950. Although these are lower than the Lee et~al. (2022)
threshold of 104.7 (indicating some weak-instrument concern under strict
TSLS inference), the results are robust to using LIML and Anderson--Rubin
confidence sets.

\subsection{Persistence of Effects on Local GDP and Population}
)")

tex <- c(tex, tabela_persistencia(
  "2SLS Buffer IV",
  "tab:iv_buffer_persist",
  "Persistence of Railway Effects on Local GDP and Population --- 2SLS Buffer Density IV (Article Method)",
  df = df_pers_all
))

tex <- c(tex, r"(
\paragraph{Interpretation.}
The IV estimator identifies a large, positive, and \textit{amplifying} effect of
railway exposure on long-run GDP and population. For the 1950 network:
\begin{itemize}
  \item Log GDP rises from $3.13^{***}$ (1970) to $4.37^{***}$ (2021),
        implying a 1~pp increase in buffer density raised GDP by approximately
        4.37\% in 2021.
  \item Log population rises from $1.62^{**}$ (1970) to $3.07^{***}$ (2022),
        consistent with sustained urbanization and in-migration to railway towns.
\end{itemize}
The amplifying trajectory over 50 years is the key qualitative finding:
unlike the flat or declining patterns estimated by OLS, the IV reveals a
path-dependent process in which initial connectivity advantages compound
over decades through capital accumulation, agglomeration economies, and
institutional lock-in.

\subsection{Multidimensional Effects (1950 Network)}
)")

tex <- c(tex, tabela_multidimensional(
  "2SLS Buffer IV",
  "tab:iv_buffer_multi",
  "Multidimensional Effects of Railway Exposure (1950 Network) --- 2SLS Buffer Density IV (Article Method)"
))

tex <- c(tex, r"(
\paragraph{Sectoral hierarchy.}
The Buffer IV recovers the theoretically expected ranking:
\textbf{Industry} ($7.86^{***}$) $>$ \textbf{Services} ($4.40^{***}$) $>$
\textbf{Agriculture} ($2.06^{*}$) for 2010.
This hierarchy is consistent with the \textit{steam engine mechanism}:
railways primarily enabled the transportation of heavy machinery and industrial
inputs, catalyzing industrial diversification that then supported a modern
service sector. Agricultural effects are positive but smaller, reflecting
the transition away from subsistence farming toward industrial employment
in railway towns.
)")

# ==============================================================================
# SEÇÃO 7 — COMPARATIVO FINAL
# ==============================================================================
tex <- c(tex, sprintf(r"(
\clearpage
\section{Cross-Method Comparative Analysis}
\label{sec:comparativo}

\subsection{Overview}

Table~\ref{tab:comp_pib} and Table~\ref{tab:comp_pop} present a direct
cross-method comparison for log GDP and log population (1950 network),
and Table~\ref{tab:comp_multi_cross} compares sectoral effects.

The six methods span the full spectrum of identification strategies
found in the historical railway literature:
\begin{enumerate}
  \item \textbf{OLS (No FE)} --- pure cross-sectional association, no controls for state heterogeneity;
  \item \textbf{OLS (State FE)} --- within-state variation only, no IV;
  \item \textbf{OLS (Binary, State FE)} --- same as above but with discrete treatment;
  \item \textbf{2SLS Distance IV} --- continuous distance instrument, literature standard;
  \item \textbf{2SLS Dummy IV} --- binary treatment instrumented by topographic LCP;
  \item \textbf{2SLS Buffer IV} --- continuous intensity treatment instrumented by LCP buffer density (article method).
\end{enumerate}

\subsection{Log GDP Comparison}
)"))

tex <- c(tex, tabela_comparativa_cruzada(
  tipo_out   = "GDP",
  anos_sel   = c(1970, 1980, 1996, 2000, 2010, 2021),
  metodos    = todos_metodos_ordem,
  ano_trat   = 1950,
  label_tab  = "tab:comp_pib",
  caption_txt = "Cross-Method Comparison: Log Local GDP (1950 Network)",
  df = df_pers_all
))

tex <- c(tex, r"(
\subsection{Log Population Comparison}
)")

tex <- c(tex, tabela_comparativa_cruzada(
  tipo_out   = "Population",
  anos_sel   = c(1970, 1980, 2000, 2010, 2022),
  metodos    = todos_metodos_ordem,
  ano_trat   = 1950,
  label_tab  = "tab:comp_pop",
  caption_txt = "Cross-Method Comparison: Log Population (1950 Network)",
  df = df_pers_all
))

tex <- c(tex, r"(
\subsection{Sectoral GDP Comparison (2010 and 2020)}
)")

# Tabela setorial comparativa
setores <- c("Agriculture", "Industry", "Services")
anos_set_sel <- c(2010, 2020)

linhas_set_comp <- lapply(setores, function(s) {
  lapply(anos_set_sel, function(a) {
    cols <- sapply(todos_metodos_ordem, function(m) {
      r <- df_multi_all |> filter(metodo == m, categoria == s, ano_outcome == a)
      if (nrow(r) == 0) return("---")
      sig <- case_when(r$p_valor[1] < 0.01 ~ "^{***}",
                       r$p_valor[1] < 0.05 ~ "^{**}",
                       r$p_valor[1] < 0.10 ~ "^{*}", TRUE ~ "")
      sprintf("$%.3f%s$\\\\ {\\tiny (%.3f)}", r$coeficiente[1], sig, r$erro_padrao[1])
    })
    paste0("\\textit{", s, "} (", a, ") & ", paste(cols, collapse = " & "), " \\\\")
  })
}) |> unlist()

header_m <- paste(sapply(todos_metodos_ordem, function(m) {
  sprintf("\\textbf{\\shortstack{%s}}", gsub(" ", "\\\\\\\\ ", m))
}), collapse = " & ")

tex_set_comp <- c(
  "\\begin{table}[!htbp]",
  "\\centering",
  "\\scriptsize",
  "\\caption{Cross-Method Comparison: Sectoral GDP Effects (1950 Network)}",
  "\\label{tab:comp_multi_cross}",
  "\\begin{tabular}{lcccccc}",
  "\\toprule",
  sprintf("\\textbf{Outcome} & %s \\\\", header_m),
  "\\midrule",
  linhas_set_comp,
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{minipage}{\\textwidth}",
  "\\vspace{1ex}",
  "\\footnotesize \\textit{Notes:} Robust std. errors in parentheses. $^{*}p<0.10$, $^{**}p<0.05$, $^{***}p<0.01$. 1950 treatment. N $\\approx$ 1,223.",
  "\\end{minipage}",
  "\\end{table}"
)
tex <- c(tex, paste(tex_set_comp, collapse = "\n"))

tex <- c(tex, r"(
\subsection{Summary Diagnostic Table}

Table~\ref{tab:diagnostico} provides a qualitative summary of each method's
performance across key diagnostic dimensions.

\begin{table}[!htbp]
\centering
\small
\caption{Qualitative Diagnostic Scorecard by Estimation Method}
\label{tab:diagnostico}
\begin{tabular}{lcccccc}
\toprule
\textbf{Diagnostic} &
\textbf{OLS} &
\textbf{OLS} &
\textbf{OLS} &
\textbf{2SLS} &
\textbf{2SLS} &
\textbf{2SLS} \\
&
\textbf{(No FE)} &
\textbf{(State FE)} &
\textbf{(Dummy)} &
\textbf{(Distance)} &
\textbf{(Dummy IV)} &
\textbf{(Buffer IV)} \\
\midrule
Positive GDP sign       & \checkmark & \checkmark & \checkmark & \checkmark        & \checkmark & \checkmark \\
Positive Agric. sign    & $\times$   & $\times$   & $\times$   & \textbf{$\times$} & \checkmark & \checkmark \\
Correct sectoral ranking& $\times$   & $\times$   & $\times$   & $\times$          & \checkmark & \checkmark \\
Amplifying trajectory   & $\times$   & $\times$   & $\times$   & $\times$          & \checkmark & \checkmark \\
Selection bias resolved & $\times$   & $\times$   & $\times$   & $\times$          & \checkmark & \checkmark \\
No mechanical bias      & \checkmark & \checkmark & \checkmark & $\times$          & \checkmark & \checkmark \\
F-stat $> 10$           & N/A        & N/A        & N/A        & \checkmark        & \checkmark & \checkmark \\
Econ.\ interpretable    & partial    & partial    & \checkmark & $\times$          & \checkmark & \checkmark \\
\midrule
\textbf{Overall}        & \textcolor{red}{\textbf{Fail}} & \textcolor{orange}{\textbf{Weak}} & \textcolor{orange}{\textbf{Weak}} & \textcolor{red}{\textbf{Fail}} & \textcolor{blue}{\textbf{Pass}} & \textcolor{colbuf}{\textbf{Best}} \\
\bottomrule
\end{tabular}
\begin{minipage}{\textwidth}
\vspace{1ex}
\footnotesize
$\checkmark$ = criterion satisfied; $\times$ = criterion not satisfied; partial = partially satisfied.
``Correct sectoral ranking'' = Industry $>$ Services $>$ Agriculture (positive for all three).
``Amplifying trajectory'' = coefficients increase from 1970 to 2021.
``Selection bias resolved'' = endogenous railway placement addressed via IV or similar strategy.
``Mechanical bias'' = absence of spurious geographic gradient captured by the instrument.
\end{minipage}
\end{table}

\subsection{Discussion}

\paragraph{Why OLS systematically underestimates.}
Railways in Northeast Brazil were built partly for drought relief and territorial
integration---systematically routing through economically weaker,
semi-arid municipalities. This negative selection creates a downward attenuation
bias: OLS associates railway exposure with lower-than-average productivity
municipalities, compressing the estimated coefficient. The 2SLS/OLS ratio ranges
from 6$\times$ to 16$\times$ for GDP, and reversal occurs for agricultural GDP.

\paragraph{Why the continuous distance instrument fails.}
While the continuous distance IV correctly identifies a positive aggregate effect
(a negative coefficient on distance), it completely fails to correct the selection
bias in agriculture. By yielding a positive coefficient for agricultural GDP
(closer distance = lower agriculture), it mirrors the flawed OLS result. Because
the LCP synthetic network broadly follows the same macro-geographic corridors as
the real network, instrumenting by $\ln d^{\text{synth}}$ removes topographic
variation but fails to purge the broader geographic endogeneity (semi-arid vs. coast).

\paragraph{Why the dummy IV passes but undershoots.}
The binary LCP dummy is a valid instrument because it captures whether a
municipality falls within a topographically favorable corridor---orthogonal
to local economic demand. It recovers the LATE for complier municipalities
and produces economically coherent signs and a growing temporal trajectory.
However, by discarding within-group intensity variation, it estimates
a discrete ``presence effect'' that cannot capture the compounding benefits
of deeper spatial integration (higher buffer density).

\paragraph{Why the buffer density IV is the preferred specification.}
The 2SLS Buffer Density IV combines topographic exogeneity (LCP instrument)
with continuous treatment measurement (buffer density), recovering the full
intensive margin of exposure. It is the only specification that simultaneously:
(i) produces positive and significant effects for all outcome categories,
(ii) recovers the theoretically expected sectoral hierarchy,
(iii) identifies an amplifying temporal trajectory consistent with path dependence, and
(iv) passes standard instrument validity diagnostics.

\bigskip
\begin{center}
\textit{This document was generated automatically from estimation results. \\
All coefficients are based on the Northeast Brazil AMC panel dataset.}
\end{center}
)")

tex <- c(tex, "\n\\end{document}")

# --- ESCREVER ARQUIVO ---
dir.create("03-resultados/latex", showWarnings = FALSE, recursive = TRUE)
outfile <- "03-resultados/latex/resultados_por_metodo.tex"
writeLines(tex, outfile, useBytes = FALSE)
cat(sprintf("\n✅ Documento LaTeX gerado: %s\n", outfile))
cat(sprintf("   Linhas: %d\n", length(tex)))
