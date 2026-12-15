# 03. Una sola partición (holdout) ------------------------------------------
# Se repite la partición 70/30 muchas veces con el MISMO modelo para ver
# cuánto cambia el error según qué observaciones caen en cada parte.
# Se hace con la base completa y con una muestra pequeña (1 500 productores).

source("R/funciones.R")
puno <- cargar_puno()
chica <- dividir_muestra_pequena(puno)$muestra

holdout_repetido <- function(datos, reps, grado = 3) {
  bind_rows(lapply(seq_len(reps), function(s) {
    set.seed(s)
    p <- initial_split(datos, prop = 0.70)      # partición simple, sin estratificar
    m <- error_en_referencia(training(p), testing(p), grado = grado)
    mutate(m, semilla = s)
  }))
}

res <- bind_rows(
  holdout_repetido(puno,  100) |> mutate(datos = "Base completa (n = 16 428)"),
  holdout_repetido(chica, 100) |> mutate(datos = "Muestra pequeña (n = 1 500)")
)
write_csv(res, "resultados/tablas/03_holdout_100_particiones.csv")

resumen <- res |>
  group_by(datos) |>
  summarise(across(c(auc, brier),
                   list(min = min, media = mean, max = max, de = sd),
                   .names = "{.col}_{.fn}"), .groups = "drop") |>
  mutate(razon_brier_max_min = brier_max / brier_min)
print(as.data.frame(resumen))
write_csv(resumen, "resultados/tablas/03_holdout_resumen.csv")

g <- res |>
  pivot_longer(c(auc, brier), names_to = "metrica", values_to = "valor") |>
  mutate(metrica = recode(metrica, auc = "AUC-ROC (validación)", brier = "Brier = MSE (validación)")) |>
  ggplot(aes(valor)) +
  geom_histogram(bins = 25, fill = col_verde, colour = "white") +
  facet_grid(datos ~ metrica, scales = "free") +
  labs(x = NULL, y = "Particiones (de 100)",
       title = "Otra partición, otro error",
       subtitle = "Mismo modelo (polinomio de grado 3), 100 particiones aleatorias 70/30") + tema_cv
guardar_fig(g, "03_holdout_variabilidad.png", 9, 6)
