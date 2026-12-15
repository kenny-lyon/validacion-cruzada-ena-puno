# 08. Validación cruzada anidada ---------------------------------------------
# Un modelo con muchos términos (polinomio de grado 8 en edad y parcelas) se
# regulariza con lasso; el parámetro λ se elige por validación cruzada.
#   - Estimación INGENUA: el error de la CV que eligió λ (se usa el mismo dato
#     para elegir y para evaluar: optimista).
#   - Estimación ANIDADA: ciclo interno elige λ, ciclo externo estima el error
#     de TODO el procedimiento (elegir λ + ajustar).
#   - VERDAD: el procedimiento aplicado a la muestra y evaluado en ≈ 14 900
#     productores que no participaron.

source("R/funciones.R")
library(glmnet)
source("R/cv_desde_cero.R")      # auc_base()
auc_base_y <- auc_base

puno <- cargar_puno()
sp <- dividir_muestra_pequena(puno)
muestra <- sp$muestra |> select(riego, all_of(vars_modelo))
resto   <- sp$resto   |> select(riego, all_of(vars_modelo))
GRADO <- 8

matriz <- function(receta_prep, datos) {
  b <- bake(receta_prep, new_data = datos)
  list(x = as.matrix(select(b, -riego)), y = as.numeric(b$riego == "si"))
}

# Ajusta (receta + lasso con λ por CV interna) con `ana` y devuelve una función
# de predicción y el λ elegido
procedimiento <- function(ana, semilla, nfolds = 5) {
  rec <- prep(crear_receta(ana, grado = GRADO), training = ana)
  d <- matriz(rec, ana)
  set.seed(semilla)
  cv <- cv.glmnet(d$x, d$y, family = "binomial", alpha = 1, nfolds = nfolds,
                  type.measure = "deviance", keep = TRUE)
  list(
    predecir = function(nuevos) {
      m <- matriz(rec, nuevos)
      as.numeric(predict(cv, newx = m$x, s = "lambda.min", type = "response"))
    },
    cv = cv, d = d,
    idx = which(cv$lambda == cv$lambda.min)
  )
}

reps <- 20
res <- bind_rows(lapply(seq_len(reps), function(r) {
  # Ingenua: la misma CV elige λ y estima el error (se reporta su predicción fuera de muestra)
  p <- procedimiento(muestra, semilla = r)
  p_ing <- plogis(p$cv$fit.preval[, p$idx])
  naive <- tibble(auc = auc_base_y(p$d$y, p_ing), brier = mean((p$d$y - p_ing)^2))

  # Verdad: ese mismo procedimiento evaluado en el resto
  p_ver <- p$predecir(resto)
  y_ver <- as.numeric(resto$riego == "si")
  verdad <- tibble(auc = auc_base_y(y_ver, p_ver), brier = mean((y_ver - p_ver)^2))

  # Anidada: validación externa de 5 pliegues; dentro de cada una se vuelve a elegir λ
  set.seed(100 + r)
  ext <- vfold_cv(muestra, v = 5, strata = riego)
  oof <- vector("list", 5)
  for (i in 1:5) {
    ana <- analysis(ext$splits[[i]]); val <- assessment(ext$splits[[i]])
    pr <- procedimiento(ana, semilla = 1000 * r + i)
    oof[[i]] <- tibble(y = as.numeric(val$riego == "si"), p = pr$predecir(val))
  }
  oof <- bind_rows(oof)
  anidada <- tibble(auc = auc_base_y(oof$y, oof$p), brier = mean((oof$y - oof$p)^2))

  bind_rows(mutate(naive, metodo = "Ingenua (la CV que elige λ)"),
            mutate(anidada, metodo = "Anidada (ciclo externo)"),
            mutate(verdad, metodo = "Verdad (datos nuevos)")) |>
    mutate(rep = r, lambda = p$cv$lambda.min, n_terminos = sum(coef(p$cv, s = "lambda.min")[-1] != 0))
}))

write_csv(res, "resultados/tablas/08_anidada_por_repeticion.csv")

resumen <- res |>
  group_by(metodo) |>
  summarise(auc_media = mean(auc), auc_de = sd(auc),
            brier_media = mean(brier), brier_de = sd(brier),
            terminos_medios = mean(n_terminos), .groups = "drop")
print(as.data.frame(resumen))
write_csv(resumen, "resultados/tablas/08_anidada_resumen.csv")

orden <- c("Ingenua (la CV que elige λ)", "Anidada (ciclo externo)", "Verdad (datos nuevos)")
g <- res |>
  mutate(metodo = factor(metodo, levels = orden)) |>
  ggplot(aes(metodo, brier, colour = metodo)) +
  geom_boxplot(fill = NA, linewidth = 0.8, outlier.shape = NA) +
  geom_jitter(width = 0.12, alpha = 0.5) +
  scale_colour_manual(values = c(col_gris, col_verde, col_rojo), guide = "none") +
  labs(x = NULL, y = "Brier estimado (menor = mejor)",
       title = "Validación anidada: estimar el error de todo el procedimiento",
       subtitle = "Lasso con polinomio de grado 8; 20 repeticiones sobre 1 500 productores de Puno") +
  tema_cv
guardar_fig(g, "08_validacion_anidada.png", 9, 4.8)
