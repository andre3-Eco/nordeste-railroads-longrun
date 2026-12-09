# ==============================================================================
# MODULO 1 - SCRIPT 00: SETUP DE PACOTES E EXTRACAO SELETIVA DE INSUMOS
# Revisao Metodologica (Pareceres) - Ferrovias Nordeste
# ==============================================================================

suppressPackageStartupMessages({
  library(terra)
})

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

cat("=== INICIANDO MODULO 1 (00_setup_pacotes_e_insumos.R) ===\n")

# 1. Criar estrutura isolada de diretorios
dirs_criar <- c(
  "02-scripts/04-revisao_pareceres",
  "01-dados/processados/revisao_pareceres/old_but_gold",
  "03-resultados/revisao_pareceres/modulo1"
)
for (d in dirs_criar) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

# 2. Verificacao e instalacao de pacotes R (com tryCatch individual)
pacotes_base <- c(
  "sf", "terra", "tidyverse", "data.table", "fixest", "mgcv",
  "sandwich", "lmtest", "modelsummary", "readxl", "foreign",
  "remotes", "leastcostpath", "geobr"
)

pacotes_novos_cran <- c("fwildclusterboot")
pacotes_github <- list(
  scpcR     = "spatial-spur/scpcR",
  spuR      = "spatial-spur/spuR",
  spatInfer = "morganwkelly/spatInfer"
)

resultados_pkg <- list()

for (pkg in pacotes_base) {
  ok <- requireNamespace(pkg, quietly = TRUE)
  msg <- if (ok) "Ja instalado" else "Nao instalado (base)"
  if (!ok) {
    tryCatch({
      install.packages(pkg, repos = "https://cloud.r-project.org", quiet = TRUE)
      ok <- requireNamespace(pkg, quietly = TRUE)
      msg <- if (ok) "Instalado via CRAN" else "Falha pos-instalacao"
    }, error = function(e) {
      msg <<- paste("Erro:", conditionMessage(e))
    })
  }
  resultados_pkg[[pkg]] <- data.frame(
    pacote = pkg, origem = "CRAN_base", instalado = ok, mensagem = msg,
    stringsAsFactors = FALSE
  )
}

for (pkg in pacotes_novos_cran) {
  ok <- requireNamespace(pkg, quietly = TRUE)
  msg <- if (ok) "Ja instalado" else ""
  if (!ok) {
    tryCatch({
      install.packages(pkg, repos = "https://cloud.r-project.org", quiet = TRUE)
      ok <- requireNamespace(pkg, quietly = TRUE)
      msg <- if (ok) "Instalado via CRAN" else "Falha pos-instalacao"
    }, error = function(e) {
      msg <<- paste("Erro CRAN:", conditionMessage(e))
    })
  }
  resultados_pkg[[pkg]] <- data.frame(
    pacote = pkg, origem = "CRAN_novo", instalado = ok, mensagem = msg,
    stringsAsFactors = FALSE
  )
}

for (pkg in names(pacotes_github)) {
  repo <- pacotes_github[[pkg]]
  ok <- requireNamespace(pkg, quietly = TRUE)
  msg <- if (ok) "Ja instalado" else ""
  if (!ok) {
    tryCatch({
      remotes::install_github(repo, upgrade = "never", quiet = TRUE)
      ok <- requireNamespace(pkg, quietly = TRUE)
      msg <- if (ok) paste("Instalado via GitHub:", repo) else "Falha pos-instalacao GitHub"
    }, error = function(e) {
      msg <<- paste("Erro GitHub:", conditionMessage(e))
    })
  }
  resultados_pkg[[pkg]] <- data.frame(
    pacote = pkg, origem = paste0("GitHub:", repo), instalado = ok, mensagem = msg,
    stringsAsFactors = FALSE
  )
}

status_pacotes <- do.call(rbind, resultados_pkg)
rownames(status_pacotes) <- NULL
write.csv(
  status_pacotes,
  "03-resultados/revisao_pareceres/modulo1/status_pacotes.csv",
  row.names = FALSE
)

cat("\n--- Status dos pacotes ---\n")
print(status_pacotes)

# 3. Extracao seletiva do replication-package.zip (Old But Gold)
zip_path <- "C:/Users/André Elias/Downloads/replication-package.zip"
if (!file.exists(zip_path)) {
  stop("Arquivo nao encontrado: ", zip_path)
}

obg_dir <- "01-dados/processados/revisao_pareceres/old_but_gold"
all_entries <- unzip(zip_path, list = TRUE)$Name

arquivos_exatos <- c(
  "replication-package/data/mun10data.csv",
  "replication-package/data/mca20data.csv",
  "replication-package/data/mca72data.csv",
  "replication-package/data/rails.csv",
  "replication-package/data/roads.csv",
  "replication-package/data/pib.csv",
  "replication-package/data/pop.csv"
)

prefixos_shapes <- c(
  "replication-package/data/shapes/mun2010/",
  "replication-package/data/shapes/TRI_shape/",
  "replication-package/data/shapes/mca1920-2000/"
)

shape_entries <- all_entries[
  Reduce(`|`, lapply(prefixos_shapes, function(p) startsWith(all_entries, p))) &
    !endsWith(all_entries, "/")
]

alvos_zip <- unique(c(arquivos_exatos, shape_entries))
alvos_faltantes <- alvos_zip[!file.exists(file.path(obg_dir, alvos_zip))]

if (length(alvos_faltantes) > 0) {
  cat(sprintf("\nExtraindo %d arquivos selecionados de replication-package.zip...\n", length(alvos_faltantes)))
  unzip(zip_path, files = alvos_faltantes, exdir = obg_dir)
} else {
  cat("\nArquivos do Old But Gold ja extraidos em:", obg_dir, "\n")
}

# Confirmar existencia pos-extracao e ausencia dos CSVs pesados de salarios
stopifnot(all(file.exists(file.path(obg_dir, arquivos_exatos))))
stopifnot(!file.exists(file.path(obg_dir, "replication-package/data/wage1980.csv")))

# 4. Validacao do raster de custo ferroviario (1,8%)
cost_raster_path <- "C:/Users/André Elias/Downloads/cost_raster_ferrovias_ne_1880_1920_90m.tif"
if (!file.exists(cost_raster_path)) {
  stop("Raster de custo nao encontrado: ", cost_raster_path)
}

r_cost <- terra::rast(cost_raster_path)
r_minmax <- terra::minmax(r_cost, compute = TRUE)
cat("\n--- Validacao do Raster de Custo ---\n")
cat(sprintf(
  "Dimensoes: %d x %d x %d | CRS: %s | Min: %.2f | Max: %.2f\n",
  nrow(r_cost), ncol(r_cost), nlyr(r_cost),
  terra::crs(r_cost, describe = TRUE)$code,
  r_minmax[1, 1], r_minmax[2, 1]
))
stopifnot(nrow(r_cost) == 19200L, ncol(r_cost) == 16800L)

# 5. Salvar config_revisao.rds
config_revisao <- list(
  anos_corte_principais = c(1920L, 1950L),
  anos_corte_extras     = c(1872L, 1958L),
  cost_raster_path      = cost_raster_path,
  obg_dir               = file.path(obg_dir, "replication-package"),
  status_pacotes        = status_pacotes,
  data_setup            = as.character(Sys.time())
)

saveRDS(config_revisao, "01-dados/processados/revisao_pareceres/config_revisao.rds")
cat("\n✓ Configuracao salva em 01-dados/processados/revisao_pareceres/config_revisao.rds\n")
cat("=== CONCLUIDO 00_setup_pacotes_e_insumos.R ===\n")
