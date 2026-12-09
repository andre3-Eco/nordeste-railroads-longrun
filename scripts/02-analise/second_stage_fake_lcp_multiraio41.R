# ==============================================================================
# Etapa 41
# SECOND-STAGE IV (2SLS) MULTIRAIO – PLACEBO IN-SPACE LCP (PATH 2)
# Expande a análise principal (PIB, População, etc.) com a rede Placebo Topológica.
# ==============================================================================

library(tidyverse)
library(fixest)
library(stringr)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

base_main <- read_csv("01-dados/processados/base_completa_integrada.csv", show_col_types = FALSE)
base_densidade_real <- read_csv("01-dados/processados/base_densidade_buffer_multiraio.csv", show_col_types = FALSE) %>% 
  select(code_amc, starts_with("densidade_buffer_real_"))

# Instrumento LCP Topológico
base_densidade_placebo <- read_csv("01-dados/processados/painel_densidade_placebo_lcp_long.csv", show_col_types = FALSE)

painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)
outcomes_interp <- readRDS("01-dados/processados/outcomes/outcomes_amc_wide.rds")

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")

base <- base_main %>%
  filter(state_abbr %in% ne_states) %>%
  select(-starts_with("densidade_")) %>% 
  left_join(base_densidade_real, by = "code_amc") %>%
  left_join(outcomes_interp, by = "code_amc")

ctrl_clima  <- readRDS("01-dados/processados/controles_clima_amcs_nordeste.rds")
ctrl_rios   <- readRDS("01-dados/processados/controles_rios_amcs_nordeste.rds")
ctrl_solo   <- readRDS("01-dados/processados/controles_solo_amcs_nordeste.rds")

base <- base %>%
  left_join(ctrl_clima  %>% select(code_amc, bio_1, bio_12, bio_15), by = "code_amc") %>%
  left_join(ctrl_rios   %>% select(code_amc, dist_rio_km, densidade_hidro_km_km2), by = "code_amc") %>%
  left_join(ctrl_solo   %>% select(code_amc, pct_solo_latossolos, pct_solo_neossolos), by = "code_amc")

cols <- colnames(base)

extract_years_from_prefix <- function(prefix) {
  pattern <- paste0("^", prefix, "_([0-9]+)$")
  years_found <- sub(pattern, "\\1", grep(pattern, cols, value = TRUE))
  if (length(years_found) == 0) return(NULL)
  sort(as.integer(years_found))
}

prefixos <- c(
  "pib", "pibag", "pibi", "pibse",
  "tx_urbanizacao", "pop_urbana",
  "adh_idhm", "adh_idhm_e", "adh_idhm_l", "adh_idhm_r"
)

outcomes_map <- tibble(
  prefixo = prefixos,
  anos_disponiveis = map(prefixos, extract_years_from_prefix),
  escopo = c(
    "PIB_Total", "PIB_Agropecuário", "PIB_Indústria", "PIB_Serviços",
    "Urbanização", "Urbanização",
    "IDH_Geral", "IDH_Educação", "IDH_Longevidade", "IDH_Renda"
  ),
  needs_log = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
)

anos_trat <- sort(unique(na.omit(base_densidade_placebo$ano)))

fixed_controls <- paste(
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  sep = " + "
)

rodar_2sls <- function(df, endo_var, inst_var, outcome_col, outcome_nome, outcome_escopo, needs_log, ano_trat) {
  if (!(outcome_col %in% names(df))) return(NULL)
  vals <- df[[outcome_col]]
  n_valid <- sum(!is.na(vals) & vals > 0, na.rm = TRUE)
  if (n_valid < 15) return(NULL)
  
  if (needs_log) {
    formula_str <- sprintf("log(%s) ~ %s | state_abbr | %s ~ %s", outcome_col, fixed_controls, endo_var, inst_var)
  } else {
    formula_str <- sprintf("%s ~ %s | state_abbr | %s ~ %s", outcome_col, fixed_controls, endo_var, inst_var)
  }
  
  mod <- tryCatch({ feols(as.formula(formula_str), data = df, se = "hetero", warn = FALSE) }, error = function(e) return(NULL))
  if (is.null(mod)) return(NULL)
  
  ct <- tryCatch({ as.data.frame(summary(mod)$coeftable) }, error = function(e) return(NULL))
  if (is.null(ct) || nrow(ct) == 0) return(NULL)
  
  nome_coef <- grep(endo_var, rownames(ct), value = TRUE)
  if (length(nome_coef) == 0) return(NULL) 
  nome_coef <- nome_coef[1] 
  
  f_stat <- NA_real_
  try({
    fs_obj <- fitstat(mod, "ivf")
    if (!is.null(fs_obj) && length(fs_obj) > 0) f_stat <- as.numeric(fs_obj[[1]]$stat)
  }, silent = TRUE)
  
  tibble(
    ano_tratamento = ano_trat, ano_outcome = as.integer(str_extract(outcome_col, "[0-9]+$")),
    escopo = outcome_escopo, outcome_var = outcome_nome, outcome_coluna = outcome_col,
    variavel_endogena = endo_var, variavel_instrumento = inst_var,
    coeficiente = ct[nome_coef, 1], erro_padrao = ct[nome_coef, 2],
    t_estatistica = ct[nome_coef, 3], p_valor = ct[nome_coef, 4],
    F_stat_1estagio = f_stat, n_observacoes = mod$nobs,
    significancia = case_when(ct[nome_coef, 4] < 0.01 ~ "***", ct[nome_coef, 4] < 0.05 ~ "**", ct[nome_coef, 4] < 0.10 ~ "*", TRUE ~ "")
  )
}

resultados_lista <- list()
contador_total <- 0
raios_km <- c(5, 10, 20, 50)

for (ano_trat in anos_trat) {
  
  placebo_slice <- base_densidade_placebo %>% filter(ano == ano_trat) %>% select(code_amc, starts_with("dens_placebo_"))
  base_ano <- base %>% left_join(placebo_slice, by = "code_amc")
  codes_pontas <- painel_pontas %>% filter(ano_corte == ano_trat) %>% pull(code_amc) %>% unique()
  
  for (r in raios_km) {
    endo_var <- paste0("densidade_buffer_real_", r, "km_", ano_trat)
    inst_var <- paste0("dens_placebo_", r, "km") 
    
    if (!all(c(endo_var, inst_var) %in% colnames(base_ano))) next
    if (sum(base_ano[[inst_var]], na.rm = TRUE) == 0) next
    
    df_work <- base_ano %>% filter(!(code_amc %in% codes_pontas), is.finite(.data[[endo_var]]), is.finite(.data[[inst_var]]), !is.na(state_abbr))
    if (nrow(df_work) < 20) next
    
    for (i in seq_len(nrow(outcomes_map))) {
      row <- outcomes_map[i, ]
      anos_outcome <- row$anos_disponiveis[[1]]
      if (is.null(anos_outcome) || length(anos_outcome) == 0) next
      
      for (ano_out in anos_outcome) {
        if (ano_trat > ano_out) next 
        
        outcome_col <- paste0(row$prefixo, "_", ano_out)
        res <- rodar_2sls(df = df_work, endo_var = endo_var, inst_var = inst_var, 
                          outcome_col = outcome_col, outcome_nome = paste0(row$prefixo, " (", ano_out, ")"), 
                          outcome_escopo = row$escopo, needs_log = row$needs_log, ano_trat = ano_trat)
        if (!is.null(res)) { contador_total <- contador_total + 1; resultados_lista[[contador_total]] <- res }
      }
    }
  }
}

if (length(resultados_lista) > 0) {
  resultados_df <- bind_rows(resultados_lista) %>% arrange(escopo, ano_tratamento, ano_outcome)
  output_dir <- "03-resultados/csv"
  output_file <- paste0(output_dir, "/second_stage_fake_lcp_multiraio.csv")
  write_csv(resultados_df, output_file)
  cat(sprintf("\n✅ %d regressões validadas (Caminho 2 - Placebo LCP Geral) salvas em: %s\n", nrow(resultados_df), output_file))
}
