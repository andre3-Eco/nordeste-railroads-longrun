# ==============================================================================
# Etapa 37
# SECOND-STAGE IV (2SLS) COM CONTROLES TOPOGRÁFICOS
# ==============================================================================

library(tidyverse)
library(fixest)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base <- base |> filter(state_abbr %in% ne_states)

painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)
pontas_por_ano <- painel_pontas |> select(code_amc, ano_corte) |> distinct()

outcomes_interp <- readRDS("01-dados/processados/outcomes/outcomes_amc_wide.rds")
outcomes_selecionados <- outcomes_interp |>
  select(code_amc, adh_p_transf_1991, adh_p_transf_2000, adh_p_transf_2010, adh_p_agro_1991, adh_p_agro_2000, adh_p_agro_2010)

colunas_sobrepostas <- setdiff(intersect(names(base), names(outcomes_selecionados)), "code_amc")
base <- base |> select(-all_of(colunas_sobrepostas)) |> left_join(outcomes_selecionados, by = "code_amc")

# --- CARREGAR CONTROLES DE RELEVO ---
controles_relevo <- readRDS("01-dados/processados/controles_relevo_amcs_nordeste.rds")
base <- base |> left_join(controles_relevo, by = "code_amc")

cols <- colnames(base)
dens_real_cols <- grep("^densidade_buffer_real_[0-9]+$", cols, value = TRUE)
years <- sort(as.integer(sub("densidade_buffer_real_", "", dens_real_cols)))

# --- ADICIONANDO RELEVO AOS CONTROLES FIXOS ---
fixed_controls <- paste(
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  "altitude_media_m", "declividade_media", "rugosidade_media",
  sep = " + "
)

outcomes_persistencia <- c("adh_p_transf_2010", "adh_p_agro_2010")

contemporaneo_map <- tribble(
  ~ano_min, ~ano_max, ~outcome_transf,       ~outcome_agro,
  1858,     1995,     "adh_p_transf_1991",   "adh_p_agro_1991",
  1996,     2002,     "adh_p_transf_2000",   "adh_p_agro_2000",
  2003,     2020,     "adh_p_transf_2010",   "adh_p_agro_2010"
)

get_contemporaneo <- function(ano) {
  row <- contemporaneo_map |> filter(ano >= ano_min, ano <= ano_max)
  if (nrow(row) == 0) return(NULL)
  list(transf = row$outcome_transf[1], agro = row$outcome_agro[1])
}

rodar_2sls <- function(df, endo_var, inst_var, outcome_var, ano, tipo_outcome) {
  if (!(outcome_var %in% names(df))) return(NULL)
  
  vals <- df[[outcome_var]]
  if (sum(!is.na(vals)) < 10) return(NULL)
  
  form_str <- sprintf("%s ~ %s | state_abbr | %s ~ %s", outcome_var, fixed_controls, endo_var, inst_var)
  
  tryCatch({
    mod <- feols(as.formula(form_str), data = df, se = "hetero")
    ct <- summary(mod)$coeftable
    
    nome_coef <- paste0("fit_", endo_var)
    if (!(nome_coef %in% rownames(ct))) {
      if (endo_var %in% rownames(ct)) {
        nome_coef <- endo_var
      } else return(NULL)
    }
    f_stat <- tryCatch({ fitstat(mod, "ivf")[[1]]$stat }, error = function(e) NA_real_)
    tibble(
      ano = ano, tipo_outcome = tipo_outcome, outcome_var = outcome_var,
      variavel_endogena = endo_var, variavel_instrumento = inst_var,
      coeficiente = ct[nome_coef, 1], erro_padrao = ct[nome_coef, 2],
      t_estatistica = ct[nome_coef, 3], p_valor = ct[nome_coef, 4],
      F_stat_1estagio = f_stat, n_observacoes = nobs(mod)
    )
  }, error = function(e) NULL)
}

resultados <- list()
contador   <- 0

for (ano in years) {
  endo_var <- paste0("densidade_buffer_real_", ano)
  inst_var <- paste0("densidade_buffer_sintetica_", ano)
  if (!all(c(endo_var, inst_var) %in% cols)) next
  if (sum(base[[inst_var]], na.rm = TRUE) == 0) next
  
  codes_pontas_ano <- pontas_por_ano |> filter(ano_corte == ano) |> pull(code_amc) |> unique()
  df <- base |> filter(!(code_amc %in% codes_pontas_ano)) |> filter(is.finite(.data[[endo_var]]), is.finite(.data[[inst_var]]), !is.na(state_abbr))
  if (nrow(df) < 10) next
  
  for (oc_var in outcomes_persistencia) {
    res <- rodar_2sls(df, endo_var, inst_var, oc_var, ano, "persistencia")
    if (!is.null(res)) { contador <- contador + 1; resultados[[paste0("p_", ano, "_", oc_var)]] <- res }
  }
  
  ct <- get_contemporaneo(ano)
  if (!is.null(ct)) {
    for (oc_var in unique(c(ct$transf, ct$agro))) {
      res <- rodar_2sls(df, endo_var, inst_var, oc_var, ano, "contemporaneo")
      if (!is.null(res)) { contador <- contador + 1; resultados[[paste0("c_", ano, "_", oc_var)]] <- res }
    }
  }
}

if (length(resultados) > 0) {
  resultados_df <- bind_rows(resultados) |>
    mutate(
      significancia = case_when(p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**", p_valor < 0.10 ~ "*", TRUE ~ ""),
      coeficiente_sig = sprintf("%+.4f%s", coeficiente, significancia)
    )
  dir.create("03-resultados/csv", showWarnings = FALSE, recursive = TRUE)
  write_csv(resultados_df, "03-resultados/csv/second_stage_industria_vs_agro_com_relevo.csv")
  cat("✅ Regressões concluídas e salvas!\n")
}
