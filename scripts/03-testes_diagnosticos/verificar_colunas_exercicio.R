library(tidyverse)

# Verificar base e colunas de outcomes
base_buf <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
base_dist <- readRDS("01-dados/processados/base_distancia_continua.rds")

cat("N base_buf:", nrow(base_buf), "\n")
cat("N outcomes_interp:", nrow(outcomes_interp), "\n")
cat("N base_dist:", nrow(base_dist), "\n")

# Verificar PIB e População disponíveis
pib_cols <- grep("^pib_[0-9]+$", names(outcomes_interp), value = TRUE)
pop_cols <- grep("^pop_total_[0-9]+$", names(outcomes_interp), value = TRUE)
pibag_cols <- grep("^pibag_[0-9]+$", names(outcomes_interp), value = TRUE)
pibi_cols <- grep("^pibi_[0-9]+$", names(outcomes_interp), value = TRUE)
pibse_cols <- grep("^pibse_[0-9]+$", names(outcomes_interp), value = TRUE)
idhm_cols <- grep("^adh_idhm_[0-9]+$", names(outcomes_interp), value = TRUE)
urb_cols <- grep("^tx_urbanizacao_[0-9]+$", names(outcomes_interp), value = TRUE)

cat("PIB cols:", pib_cols, "\n")
cat("Pop cols:", pop_cols, "\n")
cat("PIB Agro cols:", pibag_cols, "\n")
cat("PIB Ind cols:", pibi_cols, "\n")
cat("PIB Serv cols:", pibse_cols, "\n")
cat("IDHM cols:", idhm_cols, "\n")
cat("Urb cols:", urb_cols, "\n")
