# 07. Variantes de la validación cruzada --------------------------------------
# a) Estratificada vs no estratificada (clase desbalanceada: 8.9 % con riego).
# b) Aleatoria vs agrupada (conglomerado) vs series de tiempo (por año).
# Se usa la regresión logística con el grado elegido en el script 06 (1) y,
# como contraste, un random forest muy flexible (min_n = 5).

source("R/funciones.R")
puno <- cargar_puno()
elegido <- read_csv("resultados/tablas/06_modelo_elegido.csv", show_col_types = FALSE)
g <- elegido$grado

# ---------------------------------------------------------------------------
# a) Estratificada vs no estratificada, en la muestra pequeña (133 "si")
# ---------------------------------------------------------------------------
chica <- dividir_muestra_pequena(puno)$muestra
reps <- 20
k <- 10

corrida <- function(estratificar, r) {
  set.seed(5000 + r)
  folds <- if (estratificar) vfold_cv(chica, v = k, strata = riego, pool = 0.01) else vfold_cv(chica, v = k)
  pred <- predicciones_cv(folds, grado = g)
  m <- metricas_por_pliegue(pred)
  tibble(estratificada = estratificar, rep = r,
         si_min = min(m$n_si), si_max = max(m$n_si),
         auc_pooled = auc_vec(pred$riego, pred$.pred_si),
         brier_pooled = brier_vec(pred$riego, pred$.pred_si),
         auc_de_pliegues = sd(m$auc))
}
res_a <- bind_rows(lapply(c(FALSE, TRUE), function(e) bind_rows(lapply(seq_len(reps), function(r) corrida(e, r)))))
resumen_a <- res_a |>
  group_by(estratificada) |>
  summarise(si_por_pliegue_min = min(si_min), si_por_pliegue_max = max(si_max),
            auc_media = mean(auc_pooled), auc_de_entre_repeticiones = sd(auc_pooled),
            auc_de_entre_pliegues = mean(auc_de_pliegues),
            brier_de_entre_repeticiones = sd(brier_pooled), .groups = "drop")
print(as.data.frame(resumen_a))
write_csv(resumen_a, "resultados/tablas/07a_estratificada.csv")

# ---------------------------------------------------------------------------
# b) Aleatoria vs agrupada vs series de tiempo, en la base completa
# ---------------------------------------------------------------------------
esquemas <- function(semilla) {
  set.seed(semilla)
  list(
    "Aleatoria (estratificada)" = vfold_cv(puno, v = 5, strata = riego, pool = 0.01),
    "Agrupada por conglomerado" = group_vfold_cv(puno, group = grupo, v = 5)
  )
}
modelos <- list(
  "Regresión logística" = list(grado = g, spec = spec_glm()),
  "Random forest (min_n = 5)" = list(grado = 1, spec = spec_rf(min_n = 5))
)

filas <- list()
for (r in 1:3) {
  for (nm_e in names(esquemas(r))) for (nm_m in names(modelos)) {
    cat("rep", r, "|", nm_e, "|", nm_m, "\n")
    rs <- esquemas(r)[[nm_e]]
    mm <- modelos[[nm_m]]
    m <- metricas_por_pliegue(predicciones_cv(rs, mm$grado, mm$spec, semilla = r))
    filas[[length(filas) + 1]] <- tibble(esquema = nm_e, modelo = nm_m, rep = r,
                                         auc = mean(m$auc), brier = mean(m$brier))
  }
}
# Series de tiempo (una sola partición posible: no se baraja el tiempo)
ts <- pliegues_por_anio(puno, min_anios_entrenamiento = 3)
por_anio <- list()
for (nm_m in names(modelos)) {
  mm <- modelos[[nm_m]]
  cat("series de tiempo |", nm_m, "\n")
  m <- metricas_por_pliegue(predicciones_cv(ts, mm$grado, mm$spec))
  por_anio[[nm_m]] <- m |>
    mutate(anio_validacion = as.integer(sub("valida_", "", ts$id[pliegue])), modelo = nm_m,
           prevalencia = n_si / n)
  filas[[length(filas) + 1]] <- tibble(esquema = "Series de tiempo (por año)", modelo = nm_m,
                                       rep = 1, auc = mean(m$auc), brier = mean(m$brier))
}
res_b <- bind_rows(filas)
resumen_b <- res_b |>
  group_by(esquema, modelo) |>
  summarise(auc_media = mean(auc), auc_de_entre_repeticiones = sd(auc),
            brier_media = mean(brier), .groups = "drop")
print(as.data.frame(resumen_b))
write_csv(resumen_b, "resultados/tablas/07b_esquemas.csv")

anio_tab <- bind_rows(por_anio)
print(as.data.frame(anio_tab |> filter(modelo == "Regresión logística") |>
                      select(anio_validacion, n, prevalencia, auc, brier)))
write_csv(anio_tab, "resultados/tablas/07b_series_tiempo_por_anio.csv")

g1 <- resumen_b |>
  mutate(esquema = factor(esquema, levels = c("Aleatoria (estratificada)", "Agrupada por conglomerado",
                                              "Series de tiempo (por año)"))) |>
  ggplot(aes(esquema, auc_media, colour = modelo)) +
  geom_point(size = 3, position = position_dodge(width = 0.4)) +
  scale_colour_manual(values = c("Regresión logística" = col_verde,
                                 "Random forest (min_n = 5)" = col_rojo)) +
  labs(x = NULL, y = "AUC-ROC medio en validación", colour = NULL,
       title = "El esquema de validación cambia la estimación",
       subtitle = "Misma base y mismos modelos; solo cambia cómo se forman los pliegues") +
  tema_cv + theme(legend.position = "top")
guardar_fig(g1, "07_esquemas_cv.png", 9, 4.8)

g2 <- anio_tab |>
  filter(modelo == "Regresión logística") |>
  select(anio_validacion, `AUC-ROC` = auc, `% con riego en el año` = prevalencia) |>
  pivot_longer(-anio_validacion) |>
  ggplot(aes(factor(anio_validacion), value)) +
  geom_col(fill = col_verde) +
  facet_wrap(~name, scales = "free_y") +
  labs(x = "Año de validación (se entrena con los años anteriores)", y = NULL,
       title = "Series de tiempo: validar hacia adelante",
       subtitle = "En 2023 cambia el marco muestral (de 102 a 486 conglomerados) y sube el % con riego") +
  tema_cv
guardar_fig(g2, "07_series_de_tiempo.png", 10, 4.5)

g3 <- res_a |>
  mutate(esquema = if_else(estratificada, "Estratificada", "No estratificada")) |>
  ggplot(aes(esquema, auc_pooled)) +
  geom_boxplot(fill = "#d1e8df", colour = col_verde) +
  geom_jitter(width = 0.1, alpha = 0.5) +
  labs(x = NULL, y = "AUC estimado por CV (10 pliegues)",
       title = "Estratificar equilibra los pliegues",
       subtitle = "20 repeticiones de CV (10 pliegues) en la muestra pequeña: 133 productores con riego") +
  tema_cv
guardar_fig(g3, "07_estratificada.png", 6, 4.5)
