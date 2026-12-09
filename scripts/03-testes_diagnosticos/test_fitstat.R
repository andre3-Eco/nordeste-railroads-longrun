suppressPackageStartupMessages({
  library(fixest)
})

# Quick test of fitstat structure
df_test <- data.frame(
  y = rnorm(100),
  x = rnorm(100),
  z = rnorm(100),
  fe = rep(1:5, 20)
)
m <- feols(y ~ 1 | fe | x ~ z, data = df_test)
fs <- fitstat(m, "ivf")
cat("class of fs:", class(fs), "\n")
cat("str of fs:\n")
str(fs)
cat("as.numeric(fs[[1]]):", as.numeric(fs[[1]]), "\n")
