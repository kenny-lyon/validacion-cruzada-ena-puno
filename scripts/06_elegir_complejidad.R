# 06. Elegir la complejidad con validación cruzada (flujo completo) -----------
# Base completa de Puno y pipeline (recipes + workflows):
#   1) Se separa un 20 % de prueba que NO se toca hasta el final.
#   2) Con el 80 % restante, la validación cruzada de 10 pliegues (estratificada)
#      elige el grado del polinomio.
#   3) Se compara con un random forest y se elige el hiperparámetro min_n por CV.
#   4) Se reentrena el elegido con todo el 80 % y se evalúa UNA vez en la prueba.

source("R/funciones.R")
puno <- cargar_puno()

set.seed(2026)
corte <- initial_split(puno, prop = 0.80, strata = riego, pool = 0.01)
train <- training(corte); test <- testing(corte)
cat("Entrenamiento:", nrow(train), "| Prueba:", nrow(test), "\n")

# --- 1) Grado del polinomio (regresión logística) ----------------------------
folds10 <- vfold_cv(train, v = 10, strata = riego, pool = 0.01)
grados <- 1:8
tab_grado <- bind_rows(lapply(grados, function(g) {
  pred <- predicciones_cv(folds10, grado = g, incluir_entrenamiento = TRUE)
  m <- metricas_por_pliegue(pred)
  m |> group_by(conjunto) |>
    summarise(brier_de = sd(brier), auc = mean(auc), brier = mean(brier), .groups = "drop") |>
    mutate(grado = g)
}))
print(as.data.frame(tab_grado |> arrange(conjunto, grado)))
write_csv(tab_grado, "resultados/tablas/06_curva_grado.csv")

val <- tab_grado |> filter(conjunto == "validación")
mejor <- val |> slice_min(brier, n = 1)
ee <- mejor$brier_de / sqrt(10)                      # error estándar del promedio
g_1se <- val |> filter(brier <= mejor$brier + ee) |> slice_min(grado, n = 1) |> pull(grado)
cat("Grado con menor Brier en CV:", mejor$grado, "| regla de 1 error estándar:", g_1se, "\n")

g1 <- tab_grado |>
  mutate(conjunto = recode(conjunto, entrenamiento = "Entrenamiento", validación = "Validación cruzada (k = 10)")) |>
  ggplot(aes(grado, brier, colour = conjunto)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_x_continuous(breaks = grados) +
  scale_colour_manual(values = c("Entrenamiento" = col_gris, "Validación cruzada (k = 10)" = col_verde)) +
  labs(x = "Grado del polinomio", y = "Brier (promedio de 10 pliegues)", colour = NULL,
       title = "Elegir el grado con la base completa",
       subtitle = "Con 13 000 productores, más complejidad casi no cambia el error") +
  tema_cv + theme(legend.position = "top")
guardar_fig(g1, "06_elegir_grado.png", 8, 4.5)

# --- 2) Random forest: min_n elegido por CV (5 pliegues) ---------------------
folds5 <- vfold_cv(train, v = 5, strata = riego, pool = 0.01)
min_ns <- c(25, 50, 100, 200, 400, 800, 1600)
tab_rf <- bind_rows(lapply(min_ns, function(mn) {
  cat("RF min_n =", mn, "\n")
  pred <- predicciones_cv(folds5, grado = 1, spec = spec_rf(min_n = mn))
  metricas_por_pliegue(pred) |>
    summarise(auc_de = sd(auc), brier_de = sd(brier), auc = mean(auc), brier = mean(brier)) |>
    mutate(min_n = mn)
}))
print(as.data.frame(tab_rf))
write_csv(tab_rf, "resultados/tablas/06_rf_min_n.csv")

g2 <- ggplot(tab_rf, aes(factor(min_n), auc)) +
  geom_pointrange(aes(ymin = auc - auc_de, ymax = auc + auc_de), colour = col_rojo) +
  labs(x = "min_n del random forest", y = "AUC-ROC en CV (media ± 1 DE, 5 pliegues)",
       title = "Elegir min_n por validación cruzada") + tema_cv
guardar_fig(g2, "06_rf_min_n.png", 7, 4)

# --- 3) Comparar modelos con los mismos pliegues (5) -------------------------
pred_glm <- predicciones_cv(folds5, grado = g_1se)
cv_glm <- metricas_por_pliegue(pred_glm) |>
  summarise(auc_de = sd(auc), brier_de = sd(brier), auc = mean(auc), brier = mean(brier))
mn_mejor <- tab_rf |> slice_max(auc, n = 1) |> pull(min_n)
cv_rf <- tab_rf |> filter(min_n == mn_mejor) |> select(auc, auc_de, brier, brier_de)
comparacion <- bind_rows(
  mutate(cv_glm, modelo = paste0("Regresión logística (grado ", g_1se, ")")),
  mutate(cv_rf,  modelo = paste0("Random forest (min_n = ", mn_mejor, ")"))
)
print(as.data.frame(comparacion))
# Comparación pareada por pliegue (mismos pliegues): ¿la diferencia de AUC es
# mayor que su error estándar? Si no, se prefiere el modelo más simple.
auc_glm <- metricas_por_pliegue(pred_glm)$auc
pred_rf <- predicciones_cv(folds5, grado = 1, spec = spec_rf(min_n = mn_mejor))
auc_rf  <- metricas_por_pliegue(pred_rf)$auc
dif <- auc_rf - auc_glm
ee_dif <- sd(dif) / sqrt(length(dif))
cat("Diferencia de AUC (RF - glm):", round(mean(dif), 4), "| error estándar:", round(ee_dif, 4), "\n")
elegido <- if (mean(dif) > ee_dif) "rf" else "glm"
cat("Modelo elegido:", elegido, "(se prefiere el simple si la diferencia no supera 1 error estándar)\n")

# --- 4) Evaluación final UNA sola vez en la prueba ---------------------------
prueba_glm <- error_en_referencia(train, test, grado = g_1se, spec = spec_glm())
prueba_rf  <- error_en_referencia(train, test, grado = 1, spec = spec_rf(min_n = mn_mejor))
final <- bind_rows(
  mutate(comparacion[1, ], auc_prueba = prueba_glm$auc, brier_prueba = prueba_glm$brier),
  mutate(comparacion[2, ], auc_prueba = prueba_rf$auc,  brier_prueba = prueba_rf$brier)
) |> select(modelo, auc_cv = auc, auc_cv_de = auc_de, auc_prueba,
            brier_cv = brier, brier_cv_de = brier_de, brier_prueba)
print(as.data.frame(final))
write_csv(final, "resultados/tablas/06_comparacion_cv_vs_prueba.csv")

write_csv(tibble(modelo_elegido = elegido, grado = g_1se, min_n = mn_mejor),
          "resultados/tablas/06_modelo_elegido.csv")

# Pliegues individuales del modelo elegido (como las láminas de la guía)
write_csv(metricas_por_pliegue(predicciones_cv(folds10, grado = g_1se)),
          "resultados/tablas/06_pliegues_modelo_elegido.csv")
