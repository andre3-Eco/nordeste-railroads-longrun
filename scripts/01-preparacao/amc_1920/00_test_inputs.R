# Verificar arquivos de entrada para AMC 1920
library(readr)
library(dplyr)

cat("1. Testando PIB:\n")
if (file.exists("01-dados/brutos/outcomes/pib_vab_municipal_ne.csv")) {
  pib <- read_csv("01-dados/brutos/outcomes/pib_vab_municipal_ne.csv", n_max = 5, show_col_types = FALSE)
  print(pib)
  pib_all <- read_csv("01-dados/brutos/outcomes/pib_vab_municipal_ne.csv", show_col_types = FALSE)
  cat("Anos de PIB disponíveis:", sort(unique(pib_all$ano)), "\n")
  cat("Séries de PIB disponíveis:", unique(pib_all$serie), "\n")
} else {
  cat("Arquivo PIB não encontrado.\n")
}

cat("\n2. Testando População:\n")
if (file.exists("01-dados/brutos/outcomes/populacao_municipal_ne.csv")) {
  pop <- read_csv("01-dados/brutos/outcomes/populacao_municipal_ne.csv", n_max = 5, show_col_types = FALSE)
  print(pop)
  pop_all <- read_csv("01-dados/brutos/outcomes/populacao_municipal_ne.csv", show_col_types = FALSE)
  cat("Anos de População disponíveis:", sort(unique(pop_all$ano)), "\n")
  cat("Séries de População disponíveis:", unique(pop_all$serie), "\n")
} else {
  cat("Arquivo População não encontrado.\n")
}

cat("\n3. Testando Censo 1920:\n")
if (file.exists("01-dados/dados_1920_final_completo.csv")) {
  c1920 <- read_csv("01-dados/dados_1920_final_completo.csv", n_max = 5, show_col_types = FALSE)
  print(c1920)
} else {
  cat("Arquivo Censo 1920 não encontrado.\n")
}

cat("\n4. Testando Ferrovias:\n")
cat("Ferrovias reais existem:", file.exists("05-geometrias/ferrovias_cronologicas.gpkg"), "\n")
cat("Rotas LCP existem:", file.exists("05-geometrias/Rotas_LCP_OD_Real.gpkg"), "\n")

cat("\n5. Testando Controles Espaciais:\n")
cat("WorldClim bio:", dir.exists("02_dados_espaciais/raster_clima/bio_10m_esri/bio"), "\n")
cat("Solos SHP:", file.exists("02_dados_espaciais/VETORES_AMBIENTAIS/brasil_solos_5m_20201104/brasil_solos_5m_20201104.shp"), "\n")
cat("Rios SHP:", file.exists("02_dados_espaciais/VETORES_AMBIENTAIS/GEOFT_BHO_REF_RIO/GEOFT_BHO_REF_RIO.shp"), "\n")
cat("Semiárido XLSX:", file.exists("01-dados/brutos/lista_municipios_Semiarido_2022.xlsx"), "\n")
