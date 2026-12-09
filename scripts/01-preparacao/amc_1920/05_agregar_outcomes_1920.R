# ==============================================================================
# ETAPA 05 - AMC 1920: AGREGAÇÃO DE OUTCOMES MUNICIPAIS PARA AMC 1920
# Projeto: Ferrovias Nordeste - Robustez MAUP (AMC 1920-2010)
# Saídas: outcomes_amc_1920_wide.rds/.csv, outcomes_censo_1920.rds/.csv
# ==============================================================================

library(dplyr)
library(tidyr)
library(readr)
library(stringr)

cat("=== ETAPA 5: Agregando Outcomes Municipais para as AMCs de 1920 ===\n")

dir_dados <- "01-dados/processados/amc_1920"

# 1. Carregar mapeamento Município -> AMC 1920
amc_map <- read_csv(file.path(dir_dados, "amc_map_1920.csv"), show_col_types = FALSE)
ne_amcs <- sort(unique(amc_map$code_amc))

cat(sprintf("Base de mapeamento: %d municípios vinculados a %d AMCs 1920\n",
            nrow(amc_map), length(ne_amcs)))

# ==============================================================================
# 2. POPULAÇÃO MUNICIPAL (Censos Decenais)
# ==============================================================================
cat("\n--- 1. Agregando População ---\n")
raw_pop <- read_csv("01-dados/brutos/outcomes/populacao_municipal_ne.csv", show_col_types = FALSE)

pop_amc <- raw_pop |>
  inner_join(amc_map, by = "code_muni") |>
  group_by(code_amc, ano, serie) |>
  summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = serie, values_from = value) |>
  mutate(
    pop_urbana = coalesce(POPUR, 0),
    pop_rural  = coalesce(POPRU, 0),
    pop_total  = pop_urbana + pop_rural
  )

# Formato wide para anos selecionados
anos_pop <- c(1940, 1950, 1960, 1970, 1980, 1991, 1996, 2000, 2010, 2022)
pop_wide <- pop_amc |>
  filter(ano %in% anos_pop) |>
  select(code_amc, ano, pop_total, pop_urbana, pop_rural) |>
  pivot_wider(
    names_from = ano,
    values_from = c(pop_total, pop_urbana, pop_rural),
    names_glue = "{.value}_{ano}"
  ) |>
  mutate(
    tx_urbanizacao_2010 = ifelse(pop_total_2010 > 0, 100 * pop_urbana_2010 / pop_total_2010, 0),
    tx_urbanizacao_1950 = ifelse(pop_total_1950 > 0, 100 * pop_urbana_1950 / pop_total_1950, 0)
  )

cat(sprintf("✓ População agregada: %d AMCs\n", nrow(pop_wide)))

# ==============================================================================
# 3. PIB E VAB SETORIAL (Preços constantes 2010)
# ==============================================================================
cat("\n--- 2. Agregando PIB e VAB Setorial ---\n")
raw_pib <- read_csv("01-dados/brutos/outcomes/pib_vab_municipal_ne.csv", show_col_types = FALSE)

# PIB Total por AMC
anos_pib <- c(1920, 1939, 1949, 1959, 1970, 1975, 1980, 1985, 1996, 1999, 2000, 2003, 2010, 2021)

pib_total_amc <- raw_pib |>
  filter(serie == "PIB", ano %in% anos_pib) |>
  inner_join(amc_map, by = "code_muni") |>
  group_by(code_amc, ano) |>
  summarise(pib = sum(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(
    names_from = ano,
    values_from = pib,
    names_prefix = "pib_"
  )

# VAB Setorial 2010 e 1950 (1949)
vab_amc <- raw_pib |>
  filter(serie %in% c("PIBAG", "PIBI", "PIBSE"), ano %in% c(1949, 1959, 1970, 2010)) |>
  inner_join(amc_map, by = "code_muni") |>
  group_by(code_amc, ano, serie) |>
  summarise(vab = sum(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(
    names_from = c(serie, ano),
    values_from = vab,
    names_glue = "{tolower(serie)}_{ano}"
  )

pib_consolidado <- pib_total_amc |>
  left_join(vab_amc, by = "code_amc")

cat(sprintf("✓ PIB agregado: %d AMCs\n", nrow(pib_consolidado)))

# ==============================================================================
# 4. CENSO AGROPECUÁRIO E DEMOGRÁFICO DE 1920
# ==============================================================================
cat("\n--- 3. Agregando Censo de 1920 ---\n")
df_1920_raw <- read_csv("01-dados/dados_1920_final_completo.csv", show_col_types = FALSE) |>
  rename(
    sabem_7a14   = `sabem(7a14)`,
    nsabem_7a14  = `nsabem(7a14)`,
    sabem_15a    = `sabem(15a)`,
    nsabem_15a   = `nsabem(15a)`
  )

censo_1920_amc <- df_1920_raw |>
  inner_join(amc_map, by = "code_muni") |>
  group_by(code_amc) |>
  summarise(
    sabem_7a14            = sum(sabem_7a14, na.rm = TRUE),
    nsabem_7a14           = sum(nsabem_7a14, na.rm = TRUE),
    sabem_15a             = sum(sabem_15a, na.rm = TRUE),
    nsabem_15a            = sum(nsabem_15a, na.rm = TRUE),
    numeroestabelecimento = sum(numeroestabelecimento, na.rm = TRUE),
    commaquinas           = sum(commaquinas, na.rm = TRUE),
    cominstruagra         = sum(cominstruagra, na.rm = TRUE),
    fabeofi               = sum(fabeofi, na.rm = TRUE),
    casaneg               = sum(casaneg, na.rm = TRUE),
    popu_1920             = sum(popu, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    # Relações e Taxas
    pop_total_censo_1920 = sabem_15a + nsabem_15a,
    taxa_alfab_15a_1920  = ifelse(pop_total_censo_1920 > 0, 100 * sabem_15a / pop_total_censo_1920, NA_real_),
    taxa_alfab_7a14_1920 = ifelse((sabem_7a14 + nsabem_7a14) > 0, 100 * sabem_7a14 / (sabem_7a14 + nsabem_7a14), NA_real_),
    prop_estab_maquinas_1920 = ifelse(numeroestabelecimento > 0, 100 * commaquinas / numeroestabelecimento, NA_real_),
    prop_estab_instru_1920   = ifelse(numeroestabelecimento > 0, 100 * cominstruagra / numeroestabelecimento, NA_real_),
    estabelecimentos_pc_1920 = ifelse(popu_1920 > 0, 1000 * numeroestabelecimento / popu_1920, NA_real_),
    fabricas_oficinas_pc_1920 = ifelse(popu_1920 > 0, 1000 * fabeofi / popu_1920, NA_real_),
    casas_negocio_pc_1920    = ifelse(popu_1920 > 0, 1000 * casaneg / popu_1920, NA_real_)
  )

saveRDS(censo_1920_amc, file.path(dir_dados, "outcomes_censo_1920.rds"))
write_csv(censo_1920_amc, file.path(dir_dados, "outcomes_censo_1920.csv"))
cat(sprintf("✓ Censo 1920 agregado: %d AMCs vinculadas\n", nrow(censo_1920_amc)))

# ==============================================================================
# 5. INDICADORES SOCIAIS (Atlas do DH - IDHM, GINI, Pobreza)
# ==============================================================================
cat("\n--- 4. Agregando Indicadores Sociais (IDHM, GINI) ---\n")
if (file.exists("01-dados/brutos/outcomes/social_idhm_gini_pobreza_municipal_ne.csv")) {
  raw_soc <- read_csv("01-dados/brutos/outcomes/social_idhm_gini_pobreza_municipal_ne.csv", show_col_types = FALSE)
  
  # Usar pesos de população de 2010 para médias ponderadas
  pesos_pop_2010 <- raw_pop |>
    filter(ano == 2010) |>
    pivot_wider(names_from = serie, values_from = value) |>
    mutate(pop_total_muni = coalesce(POPUR, 0) + coalesce(POPRU, 0)) |>
    select(code_muni, pop_total_muni)
  
  soc_amc <- raw_soc |>
    filter(ano == 2010) |>
    inner_join(amc_map, by = "code_muni") |>
    left_join(pesos_pop_2010, by = "code_muni") |>
    group_by(code_amc, serie) |>
    summarise(
      val_pond = weighted.mean(value, w = replace_na(pop_total_muni, 1), na.rm = TRUE),
      .groups = "drop"
    ) |>
    pivot_wider(
      names_from = serie,
      values_from = val_pond,
      names_glue = "{tolower(serie)}_2010"
    )
  cat(sprintf("✓ Social 2010 agregado: %d AMCs\n", nrow(soc_amc)))
} else {
  soc_amc <- tibble(code_amc = ne_amcs)
}

# ==============================================================================
# 6. CONSOLIDAR TODOS OS OUTCOMES
# ==============================================================================
cat("\n--- 5. Consolidando Matriz de Outcomes ---\n")
outcomes_amc_wide <- tibble(code_amc = ne_amcs) |>
  left_join(pib_consolidado, by = "code_amc") |>
  left_join(pop_wide, by = "code_amc") |>
  left_join(censo_1920_amc, by = "code_amc") |>
  left_join(soc_amc, by = "code_amc") |>
  mutate(
    # PIB per capita
    pib_per_capita_2010 = ifelse(!is.na(pib_2010) & pop_total_2010 > 0, 1000 * pib_2010 / pop_total_2010, NA_real_),
    pib_per_capita_1950 = ifelse(!is.na(pib_1949) & pop_total_1950 > 0, 1000 * pib_1949 / pop_total_1950, NA_real_),
    pib_per_capita_1970 = ifelse(!is.na(pib_1970) & pop_total_1970 > 0, 1000 * pib_1970 / pop_total_1970, NA_real_),
    pib_per_capita_1920 = ifelse(!is.na(pib_1920) & !is.na(popu_1920) & popu_1920 > 0, 1000 * pib_1920 / popu_1920, NA_real_)
  )

saveRDS(outcomes_amc_wide, file.path(dir_dados, "outcomes_amc_1920_wide.rds"))
write_csv(outcomes_amc_wide, file.path(dir_dados, "outcomes_amc_1920_wide.csv"))

cat(sprintf("✓ Matriz de outcomes concluída: %d AMCs × %d variáveis!\n",
            nrow(outcomes_amc_wide), ncol(outcomes_amc_wide)))
