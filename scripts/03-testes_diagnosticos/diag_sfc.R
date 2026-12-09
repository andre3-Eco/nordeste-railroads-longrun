base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
cat("class base:", class(base), "\n")
base_dist <- readRDS("01-dados/processados/base_distancia_continua.rds")
cat("class base_dist:", class(base_dist), "\n")
outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
cat("class outcomes_interp:", class(outcomes_interp), "\n")

# Check which column in each is a list or sfc
cat("base list cols:\n")
print(names(base)[sapply(base, is.list)])
cat("base_dist list cols:\n")
print(names(base_dist)[sapply(base_dist, is.list)])
cat("outcomes_interp list cols:\n")
print(names(outcomes_interp)[sapply(outcomes_interp, is.list)])
