# 00. Paquetes necesarios --------------------------------------------------
# Ejecute este script una sola vez para instalar lo que falte.

paquetes <- c(
  "readr", "dplyr", "tidyr", "purrr", "ggplot2", "naniar", "rsample",
  "recipes", "parsnip", "workflows", "yardstick", "themis", "ranger",
  "glmnet", "broom"
)

faltan <- setdiff(paquetes, rownames(installed.packages()))
if (length(faltan) > 0) install.packages(faltan)

for (d in c("resultados/figuras", "resultados/tablas", "datos/procesados")) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
