# ==============================================================================
# MODULO 4 - SCRIPT 04a: INSTALACAO LIMPA E AUDITORIA DE PACOTES ESPACIAIS
# Resolve caminho temporario nao-ASCII (Windows) e audita funcoes exportadas
# ==============================================================================

rtmp_dir <- "C:/Rtmp"
dir.create(rtmp_dir, showWarnings = FALSE, recursive = TRUE)
Sys.setenv(TMPDIR = rtmp_dir, TEMP = rtmp_dir, TMP = rtmp_dir)

setwd("C:/Users/André Elias/Documents/Pesquisa (Ferrovias)")

out_dir <- "03-resultados/revisao_pareceres/modulo4"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("=== ETAPA 1: INSTALACAO E AUDITORIA DE PACOTES ESPACIAIS ===\n")
cat("TEMP/TMPDIR:", tempdir(), "\n")

if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes", repos = "https://cloud.r-project.org")
}

# 1. Tentar binarios pre-compilados via R-universe primeiro
cat("\n1. Tentando instalar scpcR e spuR via R-universe (spatial-spur)...\n")
tryCatch({
  install.packages(
    c("scpcR", "spuR"),
    repos = c("https://spatial-spur.r-universe.dev", "https://cloud.r-project.org"),
    type = "both"
  )
}, error = function(e) cat("   Aviso R-universe spatial-spur:", conditionMessage(e), "\n"))

cat("\n2. Tentando instalar fwildclusterboot via R-universe (s3alfisc)...\n")
tryCatch({
  install.packages(
    "fwildclusterboot",
    repos = c("https://s3alfisc.r-universe.dev", "https://cloud.r-project.org"),
    type = "both"
  )
}, error = function(e) cat("   Aviso R-universe fwildclusterboot:", conditionMessage(e), "\n"))

# 2. Funcao auxiliar para instalar via GitHub ou zip local em C:/Rtmp (sem path longo/acento)
instalar_github_seguro <- function(pkg, repo, ref = NULL) {
  if (requireNamespace(pkg, quietly = TRUE)) {
    cat(sprintf("   ✓ %s ja instalado.\n", pkg))
    return(invisible(TRUE))
  }
  full_repo <- if (!is.null(ref)) paste0(repo, "@", ref) else repo
  cat(sprintf("   Tentando remotes::install_github('%s') com TEMP=C:/Rtmp...\n", full_repo))
  ok <- tryCatch({
    remotes::install_github(full_repo, upgrade = "never", quiet = FALSE)
    requireNamespace(pkg, quietly = TRUE)
  }, error = function(e) {
    cat(sprintf("   Falha install_github(%s): %s\n", pkg, conditionMessage(e)))
    FALSE
  })
  if (ok) return(invisible(TRUE))

  # Fallback: download ZIP do branch main/master e instalar local
  branches <- if (!is.null(ref)) c(ref) else c("main", "master")
  for (br in branches) {
    zip_url <- sprintf("https://github.com/%s/archive/refs/heads/%s.zip", repo, br)
    if (!is.null(ref)) {
      zip_url <- sprintf("https://github.com/%s/archive/refs/tags/%s.zip", repo, ref)
    }
    zip_path <- file.path(rtmp_dir, paste0(pkg, "_", br, ".zip"))
    ext_dir  <- file.path(rtmp_dir, paste0(pkg, "_src"))
    if (dir.exists(ext_dir)) unlink(ext_dir, recursive = TRUE, force = TRUE)
    dir.create(ext_dir, showWarnings = FALSE, recursive = TRUE)

    dl_ok <- tryCatch({
      download.file(zip_url, destfile = zip_path, mode = "wb", quiet = TRUE)
      TRUE
    }, error = function(e) FALSE)

    if (dl_ok && file.exists(zip_path)) {
      unzip(zip_path, exdir = ext_dir)
      sub_dirs <- list.dirs(ext_dir, recursive = FALSE, full.names = TRUE)
      if (length(sub_dirs) >= 1L) {
        pkg_root <- sub_dirs[1]
        has_src <- dir.exists(file.path(pkg_root, "src")) &&
          length(list.files(file.path(pkg_root, "src"), pattern = "\\.(c|cpp|f|f90)$", ignore.case = TRUE)) > 0L
        cat(sprintf("   Instalando local %s (has_src = %s)...\n", pkg_root, has_src))
        res_loc <- tryCatch({
          remotes::install_local(pkg_root, upgrade = "never", force = TRUE)
          requireNamespace(pkg, quietly = TRUE)
        }, error = function(e) {
          cat(sprintf("   Falha install_local(%s): %s\n", pkg, conditionMessage(e)))
          FALSE
        })
        if (res_loc) return(invisible(TRUE))
      }
    }
  }
  invisible(FALSE)
}

cat("\n3. Verificando/instalando fallbacks via GitHub/local...\n")
instalar_github_seguro("scpcR", "spatial-spur/scpcR")
instalar_github_seguro("spuR", "spatial-spur/spuR")
instalar_github_seguro("spatInfer", "morganwkelly/spatInfer")
instalar_github_seguro("fwildclusterboot", "s3alfisc/fwildclusterboot")

# 3. Auditoria de versao, funcoes exportadas e args()
pkgs_check <- c("scpcR", "spuR", "spatInfer", "fwildclusterboot",
                "fixest", "mgcv", "fields", "geodist", "sandwich", "lmtest", "spam", "MASS")

audit_rows <- list()
cat("\n=== AUDITORIA DE PACOTES E ASSINATURAS ===\n")
for (p in pkgs_check) {
  inst <- requireNamespace(p, quietly = TRUE)
  ver  <- if (inst) as.character(packageVersion(p)) else NA_character_
  funs <- if (inst) paste(sort(getNamespaceExports(p)), collapse = "; ") else ""
  cat(sprintf("- %-18s | instalado = %-5s | versao = %s\n", p, inst, ifelse(is.na(ver), "-", ver)))
  if (inst && p %in% c("scpcR", "spuR", "spatInfer", "fwildclusterboot")) {
    ns <- asNamespace(p)
    exps <- sort(getNamespaceExports(p))
    cat("  Exportadas:", paste(exps, collapse = ", "), "\n")
    for (fn in exps) {
      obj <- getExportedValue(p, fn)
      if (is.function(obj)) {
        arg_str <- paste(capture.output(print(args(obj))), collapse = " ")
        cat(sprintf("    args(%s): %s\n", fn, arg_str))
      }
    }
  }
  audit_rows[[length(audit_rows) + 1L]] <- data.frame(
    pacote = p,
    instalado = inst,
    versao = ver,
    funcoes_exportadas = funs,
    stringsAsFactors = FALSE
  )
}

audit_df <- do.call(rbind, audit_rows)
write.csv(audit_df, file.path(out_dir, "00_auditoria_pacotes_mod4.csv"), row.names = FALSE)
cat("\n✓ Auditoria salva em:", file.path(out_dir, "00_auditoria_pacotes_mod4.csv"), "\n")
