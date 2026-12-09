# Script para adaptar os graficos para incluir 1996 e re-executar

if (!exists("data.wd")) {
  data.wd <- if (dir.exists("01-dados")) getwd() else normalizePath(file.path(getwd(), "..", ".."))
}
setwd(data.wd)

# 1. Adaptar visualizacao_multi.R
file_multi <- "02-scripts/02-analise/visualizacao_multi.R"
lines_multi <- readLines(file_multi, encoding = "UTF-8")
lines_multi <- gsub("c\\(1970, 1980, 1990, 2000, 2010, 2020\\)", "c(1970, 1980, 1990, 1996, 2000, 2010, 2020)", lines_multi)
lines_multi <- gsub("c\\(1991, 2000, 2010\\)", "c(1991, 1996, 2000, 2010)", lines_multi)
writeLines(lines_multi, file_multi, useBytes = TRUE)
cat("Atualizado visualizacao_multi.R\n")

# 2. Adaptar visualizacao_vizi.R
file_vizi <- "02-scripts/02-analise/visualizacao_vizi.R"
lines_vizi <- readLines(file_vizi, encoding = "UTF-8")
lines_vizi <- gsub("c\\(1970, 1980, 1991, 2000, 2010, 2021, 2022\\)", "c(1970, 1980, 1991, 1996, 2000, 2010, 2021, 2022)", lines_vizi)
writeLines(lines_vizi, file_vizi, useBytes = TRUE)
cat("Atualizado visualizacao_vizi.R\n")

# 3. Rodar os scripts para gerar os novos gráficos
cat("Executando visualizacao_multi.R...\n")
source(file_multi, encoding = "UTF-8")

cat("Executando visualizacao_vizi.R...\n")
source(file_vizi, encoding = "UTF-8")

cat("Executando visualizacao.R...\n")
source("02-scripts/02-analise/visualizacao.R", encoding = "UTF-8")

cat("Executando visualizacao_semi.R...\n")
source("02-scripts/02-analise/visualizacao_semi.R", encoding = "UTF-8")

cat("Todos os gráficos foram atualizados.\n")

