# 10. Modelo final ------------------------------------------------------------
# Tras elegir con validación cruzada (script 06), el modelo final se reentrena con
# TODAS las observaciones de Puno. El error esperado en datos nuevos es el de la
# validación cruzada / la prueba (AUC ≈ 0.65), no el del ajuste final.
# Para PREDECIR, la CV eligió el random forest (min_n = 400), aunque con una
# ventaja pequeña sobre la regresión logística. Para INTERPRETAR se usa la
# regresión logística (rendimiento casi igual y coeficientes legibles): se
# reportan odds ratios por 1 DE en variables numéricas. Son asociaciones, no
# efectos causales; no se usan los factores de expansión y los IC no corrigen
# la correlación dentro del conglomerado.

source("R/funciones.R")
library(broom)

puno <- cargar_puno()
elegido <- read_csv("resultados/tablas/06_modelo_elegido.csv", show_col_types = FALSE)
datos <- puno |> select(riego, all_of(vars_modelo))

ajuste <- fit(crear_workflow(crear_receta(datos, grado = elegido$grado), spec_glm()), datos)

# glm modela P(segundo nivel = "no"): se invierte el signo para P(riego = "si")
coefs <- extract_fit_parsnip(ajuste) |> tidy() |>
  filter(term != "(Intercept)") |>
  mutate(estimate = -estimate,
         odds_ratio = exp(estimate),
         ic_inf = exp(estimate - 1.96 * std.error),
         ic_sup = exp(estimate + 1.96 * std.error)) |>
  arrange(desc(odds_ratio))
print(coefs, n = Inf)
write_csv(coefs, "resultados/tablas/10_odds_ratios.csv")

g <- coefs |>
  mutate(term = reorder(term, odds_ratio)) |>
  ggplot(aes(odds_ratio, term)) +
  geom_vline(xintercept = 1, linetype = 2, colour = "grey50") +
  geom_pointrange(aes(xmin = ic_inf, xmax = ic_sup), colour = col_verde) +
  scale_x_log10() +
  labs(x = "Odds ratio (escala log, IC 95 %)", y = NULL,
       title = "Modelo final: asociación con el uso de riego en Puno",
       subtitle = "Regresión logística reentrenada con las 16 428 observaciones") +
  tema_cv
guardar_fig(g, "10_odds_ratios.png", 8, 5.5)
