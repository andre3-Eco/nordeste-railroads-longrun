# ==============================================================================
# Script: calculo_vpl_efeito_marginal.R
# Objetivo: Traduzir os coeficientes (efeito marginal de densidade)
#           estimados no modelo espacial em um valor monetário (R$ / km)
# ==============================================================================

library(tidyverse)

# 1. Definir caminhos relativos ao projeto
data.wd <- if (dir.exists("01-dados")) getwd() else normalizePath(file.path(getwd(), "..", ".."))
setwd(data.wd)

# 2. Carregar Resultados do Modelo e Base de Dados
cat("Carregando resultados e base de dados...\n")
resultados <- read_csv("03-resultados/csv/second_stage_buffer_density_sem_pontas_baseline.csv", show_col_types = FALSE)
base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")

# 3. Parâmetros da Análise
ano_tratamento <- 1916       # Ano base escolhido por alta significância no modelo
anos_projecao <- 30          # Tempo de vida útil considerado para VPL
taxa_desconto <- 0.08        # Taxa social de desconto (8% a.a.)

# Função Auxiliar: Descobrir Área Média do AMC (em km2)
calcular_area_media <- function(df) {
  # Procura por colunas de área conhecidas
  cols <- names(df)
  col_area <- cols[grepl("(?i)area", cols)]
  
  if(length(col_area) > 0) {
    area_media <- mean(df[[col_area[1]]], na.rm = TRUE)
  } else {
    # Fallback: O Nordeste tem ~1.554.000 km2 e aprox 1300 AMCs. Média ~ 1195 km2
    area_media <- 1195.0 
    cat("Aviso: Coluna de Área não encontrada. Usando média estimada do NE (1195 km2).\n")
  }
  return(area_media)
}

area_media_amc <- calcular_area_media(base)

# 4. Extração dos Coeficientes (Betas)
# 4.1 Cenário Contemporâneo (Curto Prazo - Ex: log(pib_1920))
resultado_curto_prazo <- resultados |> 
  filter(ano == ano_tratamento, tipo_outcome == "contemporaneo", grepl("pib", outcome_var)) |> 
  head(1)

# 4.2 Cenário de Persistência (Longo Prazo - Ex: log(pib_2010))
resultado_longo_prazo <- resultados |> 
  filter(ano == ano_tratamento, tipo_outcome == "persistencia", grepl("pib_2010", outcome_var)) |> 
  head(1)

if(nrow(resultado_curto_prazo) == 0 || nrow(resultado_longo_prazo) == 0) {
  stop("Resultados não encontrados para o ano selecionado.")
}

beta_cp <- resultado_curto_prazo$coeficiente
beta_lp <- resultado_longo_prazo$coeficiente

# 5. Descobrir PIB Médio Base
col_pib_cp <- gsub("log\\(|\\)", "", resultado_curto_prazo$outcome_var)
col_pib_lp <- gsub("log\\(|\\)", "", resultado_longo_prazo$outcome_var)

pib_medio_cp <- mean(base[[col_pib_cp]], na.rm = TRUE)
pib_medio_lp <- mean(base[[col_pib_lp]], na.rm = TRUE)

# 6. A Matemática: Efeito de 1 km
# Um incremento de 1 km aumenta a densidade em (1 / area_media)
# O efeito percentual no PIB é Beta * (1 / area_media)

percentual_km_cp <- beta_cp / area_media_amc
percentual_km_lp <- beta_lp / area_media_amc

ganho_anual_cp <- percentual_km_cp * pib_medio_cp
ganho_anual_lp <- percentual_km_lp * pib_medio_lp

# 7. Cálculo do VPL (Valor Presente Líquido em 30 anos)
vpl_curto_prazo <- sum(ganho_anual_cp / (1 + taxa_desconto)^(1:anos_projecao))
vpl_longo_prazo <- sum(ganho_anual_lp / (1 + taxa_desconto)^(1:anos_projecao))

# 8. Relatório Executivo
cat("\n============================================================\n")
cat(sprintf("RELATÓRIO: ANÁLISE DE IMPACTO FINANCEIRO (Ano Base: %d)\n", ano_tratamento))
cat("============================================================\n")
cat(sprintf("- Área Média dos Municípios (AMCs): %.2f km²\n", area_media_amc))
cat(sprintf("- Taxa de Desconto Utilizada: %.1f%%\n", taxa_desconto * 100))
cat(sprintf("- Período de Projeção do VPL: %d anos\n\n", anos_projecao))

cat("--- A. IMPACTO CONTEMPORÂNEO (Curto Prazo) ---\n")
cat(sprintf("Outcome utilizado: %s\n", resultado_curto_prazo$outcome_var))
cat(sprintf("Efeito Marginal (Beta): %.4f\n", beta_cp))
cat(sprintf("Impacto %% de +1 km de ferrovia: %.4f%%\n", percentual_km_cp * 100))
cat(sprintf("PIB Médio na Época: %.2f\n", pib_medio_cp))
cat(sprintf("Ganho Anual Estimado por 1 km: %.2f\n", ganho_anual_cp))
cat(sprintf(">> VPL (30 anos) gerado por 1 km: %.2f\n\n", vpl_curto_prazo))

cat("--- B. IMPACTO DE PERSISTÊNCIA (Longo Prazo / Histórico) ---\n")
cat(sprintf("Outcome utilizado: %s\n", resultado_longo_prazo$outcome_var))
cat(sprintf("Efeito Marginal (Beta): %.4f\n", beta_lp))
cat(sprintf("Impacto %% de +1 km de ferrovia: %.4f%%\n", percentual_km_lp * 100))
cat(sprintf("PIB Médio Histórico (2010): %.2f\n", pib_medio_lp))
cat(sprintf("Ganho Anual Sustentado Estimado por 1 km: %.2f\n", ganho_anual_lp))
cat(sprintf(">> VPL (30 anos) gerado por 1 km: %.2f\n", vpl_longo_prazo))
cat("============================================================\n")
