# ==============================================================================
# SECOND-STAGE IV (2SLS): EFEITOS DE SPILLOVER (VIZINHOS) — GERAL
# Tratamento: 1936 | Subamostra: Geral (todo o Nordeste)
# Outcomes: PIB Total e População Total
# ==============================================================================

library(tidyverse)
library(fixest)
library(stringr)

if (!exists("data.wd")) {
  data.wd <- if (dir.exists("01-dados")) getwd() else normalizePath(file.path(getwd(), "..", ".."))
}
setwd(data.wd)

# ------------------------------------------------------------------------------
# 1. CARREGAMENTO DA BASE INTEGRADA E VIZINHOS
# ------------------------------------------------------------------------------
arquivo_principal <- "01-dados/processados/base_completa_integrada_buffer_com_pib_recente.csv"
base_principal    <- read_csv(arquivo_principal, show_col_types = FALSE)
base_principal    <- as_tibble(base_principal)  # garante tibble simples sem sf

base_vizinhos <- readRDS("01-dados/processados/base_densidade_buffer_vizinhos.rds")

# Forçar ambas as bases como data.frame simples (sem geometria sf)
if (inherits(base_principal, "sf")) base_principal <- sf::st_drop_geometry(base_principal)
if (inherits(base_vizinhos,  "sf")) base_vizinhos  <- sf::st_drop_geometry(base_vizinhos)
base_principal <- as.data.frame(base_principal)
base_vizinhos  <- as.data.frame(base_vizinhos)

# Remover qualquer coluna sfc residual
drop_sfc <- function(df) df[, !sapply(df, function(x) inherits(x, c("sfc", "sfg"))), drop = FALSE]
base_principal <- drop_sfc(base_principal)
base_vizinhos  <- drop_sfc(base_vizinhos)

colunas_sobrepostas_vizinhos <- setdiff(intersect(names(base_principal), names(base_vizinhos)), "code_amc")
base <- base_principal |>
  select(-all_of(colunas_sobrepostas_vizinhos)) |>
  left_join(base_vizinhos, by = "code_amc")

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base <- base |> filter(state_abbr %in% ne_states)

painel_pontas <- read_csv(
  "01-dados/processados/painel_amcs_pontas_ano_a_ano.csv",
  show_col_types = FALSE
)
pontas_por_ano <- painel_pontas |> select(code_amc, ano_corte) |> distinct()

cat(sprintf("   AMCs Nordeste prontas: %d\n\n", nrow(base)))

# ------------------------------------------------------------------------------
# 3. MAPEAMENTO DE OUTCOMES (apenas PIB Total e Pop Total — igual ao gráfico)
# ------------------------------------------------------------------------------
cols <- colnames(base)

extract_years_from_prefix <- function(prefix) {
  pattern    <- paste0("^", prefix, "_([0-9]+)$")
  years_found <- sub(pattern, "\\1", grep(pattern, cols, value = TRUE))
  if (length(years_found) == 0) return(NULL)
  sort(as.integer(years_found))
}

prefixos <- c("pib", "pop_total")

outcomes_map <- tibble(
  prefixo          = prefixos,
  anos_disponíveis = map(prefixos, extract_years_from_prefix),
  escopo           = c("PIB_Total", "População_Total"),
  needs_log        = c(TRUE, TRUE)
)

# ------------------------------------------------------------------------------
# 4. TRATAMENTO E CONTROLES
# ------------------------------------------------------------------------------
treatment_year <- 1936
cat(sprintf("   ✓ Tratamento de Spillover: %d\n\n", treatment_year))

fixed_controls <- paste(
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  sep = " + "
)

# ------------------------------------------------------------------------------
# 5. FUNÇÃO DE ESTIMAÇÃO (2SLS)
# ------------------------------------------------------------------------------
rodar_2sls <- function(df, endo_var, inst_var, outcome_col, outcome_nome,
                       outcome_escopo, needs_log, ano_trat, subamostra) {

  if (!(outcome_col %in% names(df))) return(NULL)

  vals <- df[[outcome_col]]
  if (sum(!is.na(vals) & vals > 0, na.rm = TRUE) < 15) return(NULL)

  formula_str <- if (needs_log) {
    sprintf("log(%s) ~ %s | state_abbr | %s ~ %s", outcome_col, fixed_controls, endo_var, inst_var)
  } else {
    sprintf("%s ~ %s | state_abbr | %s ~ %s", outcome_col, fixed_controls, endo_var, inst_var)
  }

  tryCatch({
    mod <- feols(as.formula(formula_str), data = df, se = "hetero")
    ct  <- summary(mod)$coeftable

    nome_coef <- paste0("fit_", endo_var)
    if (!(nome_coef %in% rownames(ct))) {
      if (endo_var %in% rownames(ct)) nome_coef <- endo_var else return(NULL)
    }

    f_stat <- tryCatch({ fitstat(mod, "ivf")[[1]]$stat }, error = function(e) NA_real_)
    r2     <- tryCatch({ summary(mod)$r.squared },         error = function(e) NA_real_)

    tibble(
      subamostra           = subamostra,
      ano_tratamento       = ano_trat,
      ano_outcome          = as.integer(str_extract(outcome_col, "[0-9]+$")),
      escopo               = outcome_escopo,
      outcome_var          = outcome_nome,
      outcome_coluna       = outcome_col,
      variavel_endogena    = endo_var,
      variavel_instrumento = inst_var,
      coeficiente          = ct[nome_coef, 1],
      erro_padrao          = ct[nome_coef, 2],
      t_estatistica        = ct[nome_coef, 3],
      p_valor              = ct[nome_coef, 4],
      F_stat_1estagio      = f_stat,
      R2_2estagio          = r2,
      n_observacoes        = nobs(mod),
      significancia        = case_when(
        ct[nome_coef, 4] < 0.01 ~ "***",
        ct[nome_coef, 4] < 0.05 ~ "**",
        ct[nome_coef, 4] < 0.10 ~ "*",
        TRUE ~ ""
      )
    )
  }, error = function(e) {
    cat(sprintf("  ⚠ Falha [Sub: %s | Var: %s] -> %s\n", subamostra, outcome_col, e$message))
    NULL
  })
}

# ------------------------------------------------------------------------------
# 6. LOOP PRINCIPAL — apenas Geral
# ------------------------------------------------------------------------------
resultados_lista <- list()
contador_total   <- 0

endo_var  <- paste0("vizinhos_dens_real_",  treatment_year)
inst_var  <- paste0("vizinhos_dens_sint_",  treatment_year)
dummy_var <- paste0("dummy_real_",          treatment_year)

if (!all(c(endo_var, inst_var, dummy_var) %in% names(base))) {
  stop(paste("Variáveis de spillover para", treatment_year, "não encontradas na base."))
}

codes_pontas <- pontas_por_ano |> filter(ano_corte == treatment_year) |> pull(code_amc) |> unique()

df_ano <- base |>
  filter(!(code_amc %in% codes_pontas)) |>
  filter(is.finite(.data[[endo_var]]),
         is.finite(.data[[inst_var]]),
         !is.na(state_abbr))

# Apenas "Geral" — sem separação por dummy de atendimento
df_geral <- df_ano

cat(sprintf("   N Geral: %d\n", nrow(df_geral)))

for (i in seq_len(nrow(outcomes_map))) {
  row          <- outcomes_map[i, ]
  prefixo      <- row$prefixo
  escopo       <- row$escopo
  needs_log_val <- row$needs_log

  anos_outcome <- row$anos_disponíveis[[1]]
  if (is.null(anos_outcome) || length(anos_outcome) == 0) next
  # Incluir anos a partir de 1936 (pré-tratamento pode ser útil como placebo)
  # Mas para consistência com o gráfico de 1950 usamos anos a partir de 1936
  anos_outcome <- anos_outcome[anos_outcome >= 1936]
  if (length(anos_outcome) == 0) next

  for (ano_out in anos_outcome) {
    outcome_col  <- paste0(prefixo, "_", ano_out)
    outcome_nome <- paste0(prefixo, " (", ano_out, ")")

    res <- rodar_2sls(
      df             = df_geral,
      endo_var       = endo_var,
      inst_var       = inst_var,
      outcome_col    = outcome_col,
      outcome_nome   = outcome_nome,
      outcome_escopo = escopo,
      needs_log      = needs_log_val,
      ano_trat       = treatment_year,
      subamostra     = "Geral"
    )

    if (!is.null(res)) {
      contador_total <- contador_total + 1
      resultados_lista[[contador_total]] <- res
    }
  }
}

cat(sprintf("   → Geral (%d) | N: %d | Regressões: %d\n",
            treatment_year, nrow(df_geral), contador_total))

# ------------------------------------------------------------------------------
# 7. COMPILAR E SALVAR
# ------------------------------------------------------------------------------
if (length(resultados_lista) == 0) stop("❌ Nenhuma regressão bem-sucedida.")

resultados_df <- bind_rows(resultados_lista) |>
  arrange(escopo, ano_outcome)

dir.create("03-resultados/csv", showWarnings = FALSE, recursive = TRUE)
output_file <- "03-resultados/csv/second_stage_spillover_1936_geral.csv"
write_csv(resultados_df, output_file)

cat("✅ CONCLUÍDO. Resultados salvos em:", output_file, "\n")
