# 04. Validación cruzada desde cero -----------------------------------------
# Equivalente al Ejemplo 1 de la guía, con datos reales de Puno.
# Muestra pequeña (1 500 productores) para que el sobreajuste sea visible.
# El resto de la base (≈ 14 900 productores) hace de "verdad": mide el error
# real del modelo en datos nuevos, que en la práctica no tendríamos.

source("R/funciones.R")
source("R/cv_desde_cero.R")

puno <- cargar_puno()
sp <- dividir_muestra_pequena(puno)
muestra <- preparar_base(sp$muestra)
resto   <- preparar_base(sp$resto)
todo    <- bind_rows(muestra, resto)
n_m <- nrow(muestra)
cat("Muestra:", n_m, "| con riego:", sum(muestra$y), "| referencia:", nrow(resto), "\n")

# --- 1) Un solo reparto en 5 pliegues, el mismo para todos los modelos ------
pliegues <- hacer_pliegues(muestra$y, k = 5, semilla = 2)
print(vapply(pliegues, length, integer(1)))
print(vapply(pliegues, function(v) sum(muestra$y[v]), numeric(1)))  # "si" por pliegue

# --- 2) Detalle de un modelo (grado 3): MSE_i de cada pliegue y CV(5) --------
oof3 <- cv_kfold(muestra, pliegues, 3)
det3 <- metricas_pliegues(muestra, oof3, pliegues)
print(det3)
cat("CV(5) Brier del grado 3 =", round(mean(det3$brier), 4),
    "| DE de los pliegues =", round(sd(det3$brier), 4), "\n")
write_csv(det3, "resultados/tablas/04_pliegues_grado3.csv")

# --- 3) Elegir el grado: entrenamiento vs validación cruzada vs verdad -------
grados <- 1:10
tabla <- bind_rows(lapply(grados, function(g) {
  oof <- cv_kfold(muestra, pliegues, g)
  m   <- metricas_pliegues(muestra, oof, pliegues)
  ent <- ajustar_predecir(todo, seq_len(n_m), seq_len(n_m), g, tambien_ent = TRUE)
  ref <- ajustar_predecir(todo, seq_len(n_m), n_m + seq_len(nrow(resto)), g)$val
  tibble(
    grado = g,
    brier_entrenamiento = brier_base(muestra$y, ent$ent),
    brier_cv = mean(m$brier), brier_cv_de = sd(m$brier),
    brier_verdad = brier_base(resto$y, ref),
    auc_entrenamiento = auc_base(muestra$y, ent$ent),
    auc_cv = mean(m$auc),
    auc_verdad = auc_base(resto$y, ref)
  )
}))
print(as.data.frame(round(tabla, 4)))
write_csv(tabla, "resultados/tablas/04_curva_grado.csv")

g_min <- tabla$grado[which.min(tabla$brier_cv)]
cat("Grado con menor error de validación cruzada:", g_min, "\n")

# --- 4) Figura: error y complejidad -----------------------------------------
curva <- tabla |>
  select(grado, `Entrenamiento` = brier_entrenamiento,
         `Validación cruzada (k = 5)` = brier_cv,
         `Verdad (datos nuevos)` = brier_verdad) |>
  pivot_longer(-grado, names_to = "error", values_to = "brier")

g <- ggplot(curva, aes(grado, brier, colour = error, linetype = error)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  geom_vline(xintercept = g_min, linetype = 3, colour = col_gris) +
  scale_x_continuous(breaks = grados) +
  scale_colour_manual(values = c("Entrenamiento" = col_gris,
                                 "Validación cruzada (k = 5)" = col_verde,
                                 "Verdad (datos nuevos)" = col_rojo)) +
  labs(x = "Grado del polinomio (complejidad)", y = "Brier (MSE de probabilidades)",
       colour = NULL, linetype = NULL,
       title = "Error y complejidad: el error de entrenamiento siempre baja",
       subtitle = "Muestra de 1 500 productores de Puno; línea punteada = mínimo de la validación cruzada") +
  tema_cv + theme(legend.position = "top")
guardar_fig(g, "04_error_vs_complejidad.png", 9, 5)

# --- 5) LOOCV (k = n) para los grados 1 a 3 ---------------------------------
loocv <- bind_rows(lapply(1:3, function(g) {
  t0 <- Sys.time()
  oof <- cv_kfold(muestra, as.list(seq_len(n_m)), g)       # n ajustes
  tibble(grado = g, brier_loocv = brier_base(muestra$y, oof),
         auc_loocv = auc_base(muestra$y, oof),
         segundos = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}))
print(as.data.frame(round(loocv, 4)))
write_csv(loocv, "resultados/tablas/04_loocv.csv")
