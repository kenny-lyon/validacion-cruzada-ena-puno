# 01. Carga y limpieza -----------------------------------------------------
# Lee la base consolidada de la ENA 2014-2025 y se queda con Puno (CCDD = 21).
# Pregunta: ¿qué tan bien predice un modelo el uso de riego en productores
# NUEVOS de Puno, y cómo estimar ese error de forma confiable?

source("R/funciones.R")
dir.create("datos/procesados", recursive = TRUE, showWarnings = FALSE)

ena <- read_csv(
  "datos/ena_2014_2025_productor.csv.gz",
  col_types = cols(departamento = "c", conglomerado = "c"),
  show_col_types = FALSE
)
cat("Base nacional:", nrow(ena), "productores\n")

puno <- ena |>
  filter(departamento == "21") |>
  select(anio, conglomerado, riego, all_of(vars_modelo)) |>
  mutate(riego = if_else(riego == 1, "si", "no"))   # evento de interés: "si"

cat("Puno:", nrow(puno), "productores |", n_distinct(puno$anio), "años |",
    n_distinct(paste(puno$anio, puno$conglomerado)), "conglomerados-año\n")

write_csv(puno, "datos/procesados/ena_puno_riego.csv.gz")
