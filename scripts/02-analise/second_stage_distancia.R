# ==============================================================================
# SECOND-STAGE IV (2SLS): ROBUSTEZ - DISTÂNCIA CONTÍNUA
# Instrumento: distancia_ferrovia_sintetica_YYYY -> distancia_ferrovia_real_YYYY
# Outcomes: PIB e população (persistência + contemporâneos)
# ==============================================================================

library(tidyverse)
library(fixest)

if (!exists("data.wd")) data.wd <- getwd()
setwd(data.wd)

# 1. CARREGAR BASES
base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
base_dist <- readRDS("01-dados/processados/base_distancia_continua.rds")

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base <- base |> filter(state_abbr %in% ne_states) |> left_join(base_dist, by = "code_amc")

painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)
pontas_por_ano <- painel_pontas |> select(code_amc, ano_corte) |> distinct()

# OUTCOMES INTERPOLADOS
outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
outcomes_selecionados <- outcomes_interp |>
  select(code_amc, pib_1920, pib_1939, pib_1949, pib_1959, pib_1970, pib_1975, pib_1980, pib_1985, pib_1996, pib_1999, pib_2000, pib_2003, pib_2010, pop_total_1940, pop_total_1950, pop_total_1960, pop_total_1970, pop_total_1980, pop_total_1991, pop_total_1996, pop_total_2000, pop_total_2010)

colunas_sobrepostas <- setdiff(intersect(names(base), names(outcomes_selecionados)), "code_amc")
base <- base |> select(-all_of(colunas_sobrepostas)) |> left_join(outcomes_selecionados, by = "code_amc")

cols <- colnames(base)
dist_real_cols <- grep("^distancia_ferrovia_real_[0-9]+$", cols, value = TRUE)
years <- sort(as.integer(sub("distancia_ferrovia_real_", "", dist_real_cols)))

fixed_controls <- paste("bio_1", "bio_12", "bio_15", "dist_rio_km", "densidade_hidro_km_km2", "pct_solo_latossolos", "pct_solo_neossolos", sep = " + ")
outcomes_persistencia <- c("log(pib_2010)", "log(pib_2003)", "log(pop_total_2010)", "log(pop_total_2000)")

contemporaneo_map <- tribble(
  ~ano_min, ~ano_max, ~outcome_pib,         ~outcome_pop,
  1858,     1929,     "log(pib_1920)",       "log(pop_total_1940)",
  1930,     1938,     "log(pib_1939)",       "log(pop_total_1940)",
  1939,     1948,     "log(pib_1939)",       "log(pop_total_1940)",
  1949,     1958,     "log(pib_1949)",       "log(pop_total_1950)",
  1959,     1969,     "log(pib_1959)",       "log(pop_total_1960)",
  1970,     1974,     "log(pib_1970)",       "log(pop_total_1970)",
  1975,     1979,     "log(pib_1975)",       "log(pop_total_1970)",
  1980,     1984,     "log(pib_1980)",       "log(pop_total_1980)",
  1985,     1995,     "log(pib_1985)",       "log(pop_total_1991)",
  1996,     1998,     "log(pib_1996)",       "log(pop_total_1996)",
  1999,     1999,     "log(pib_1999)",       "log(pop_total_2000)",
  2000,     2002,     "log(pib_2000)",       "log(pop_total_2000)",
  2003,     2003,     "log(pib_2003)",       "log(pop_total_2000)"
)
get_contemporaneo <- function(ano) {
  row <- contemporaneo_map |> filter(ano >= ano_min, ano <= ano_max)
  if (nrow(row) == 0) return(NULL)
  list(pib = row$outcome_pib[1], pop = row$outcome_pop[1])
}

rodar_2sls <- function(df, endo_var, inst_var, outcome_var, ano, tipo_outcome) {
  outcome_col <- gsub("log\\(|\\)", "", outcome_var)
  if (!(outcome_col %in% names(df))) return(NULL)
  vals <- df[[outcome_col]]
  if (sum(!is.na(vals) & vals > 0, na.rm = TRUE) < 10) return(NULL)
  
  # Adicionando log na distância (pois a relação deve ser log-log para elasticidade)
  # Evita log(0) adicionando 1 metro equivalente (0.001 km) se necessário, mas as distâncias costumam ser > 0.
  df$endo_log <- log(df[[endo_var]] + 0.01)
  df$inst_log <- log(df[[inst_var]] + 0.01)
  
  form_str <- sprintf("%s ~ %s | state_abbr | endo_log ~ inst_log", outcome_var, fixed_controls)
  
  tryCatch({
    mod <- feols(as.formula(form_str), data = df, se = "hetero")
    ct <- summary(mod)$coeftable
    nome_coef <- "fit_endo_log"
    if (!(nome_coef %in% rownames(ct))) nome_coef <- "endo_log"
    if (!(nome_coef %in% rownames(ct))) return(NULL)
    f_stat <- tryCatch({ fitstat(mod, "ivf")[[1]]$stat }, error = function(e) NA_real_)
    tibble(
      ano = ano, tipo_outcome = tipo_outcome, outcome_var = outcome_var,
      variavel_endogena = "log(dist_real)", variavel_instrumento = "log(dist_sint)",
      coeficiente = ct[nome_coef, 1], erro_padrao = ct[nome_coef, 2], t_estatistica = ct[nome_coef, 3], p_valor = ct[nome_coef, 4],
      F_stat_1estagio = f_stat, n_observacoes = nobs(mod)
    )
  }, error = function(e) { NULL })
}

resultados <- list()
for (ano in years) {
  endo_var <- paste0("distancia_ferrovia_real_", ano)
  inst_var <- paste0("distancia_ferrovia_sintetica_", ano)
  if (!all(c(endo_var, inst_var) %in% cols)) next
  codes_pontas_ano <- pontas_por_ano |> filter(ano_corte == ano) |> pull(code_amc) |> unique()
  df <- base |> filter(!(code_amc %in% codes_pontas_ano), is.finite(.data[[endo_var]]), is.finite(.data[[inst_var]]), !is.na(state_abbr))
  if (nrow(df) < 10) next
  for (oc_var in outcomes_persistencia) {
    res <- rodar_2sls(df, endo_var, inst_var, oc_var, ano, "persistencia")
    if (!is.null(res)) resultados[[paste0("p_", ano, "_", oc_var)]] <- res
  }
  ct <- get_contemporaneo(ano)
  if (!is.null(ct)) {
    for (oc_var in unique(c(ct$pib, ct$pop))) {
      res <- rodar_2sls(df, endo_var, inst_var, oc_var, ano, "contemporaneo")
      if (!is.null(res)) resultados[[paste0("c_", ano, "_", oc_var)]] <- res
    }
  }
}

resultados_df <- bind_rows(resultados)
dir.create("03-resultados/csv", showWarnings = FALSE, recursive = TRUE)
write_csv(resultados_df, "03-resultados/csv/second_stage_distancia_continua.csv")
cat(sprintf("✓ Regressões com Tratamento Contínuo (Distância) salvas.\n"))
