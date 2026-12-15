# Validación cruzada "desde cero" con R base (equivalente al Ejemplo 1 de la
# guía en Python/NumPy): se ve cada paso sin esconderlo dentro de un paquete.

preparar_base <- function(d) {
  d |>
    mutate(
      y  = as.numeric(riego == "si"),
      lp = log(parcelas),             # NA si no tiene parcelas registradas
      lt = log(tam_hogar),
      educ1 = as.numeric(educ == 1), educ2 = as.numeric(educ == 2),
      educ3 = as.numeric(educ == 3), selva = as.numeric(region == 3)
    )
}

# Polinomio de grado g en edad y en log(parcelas) + el resto de predictores
formula_grado <- function(g) {
  as.formula(paste0(
    "y ~ poly(edad, ", g, ") + poly(lp, ", g, ") + mujer + educ1 + educ2 + educ3 +",
    " lengua_originaria + lt + titulo + pecuaria + semilla + fertiliz +",
    " capacita + asist + asoc + credito + selva"
  ))
}

auc_base <- function(y, p) {            # AUC por la suma de rangos (Mann-Whitney)
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
brier_base <- function(y, p) mean((y - p)^2)   # = MSE de las probabilidades

# Ajusta con las filas `ent` y predice las filas `val`.
# La imputación usa SOLO la mediana de `ent` (sin fuga de información).
ajustar_predecir <- function(d, ent, val, g, tambien_ent = FALSE) {
  d$lp[is.na(d$lp)] <- median(d$lp[ent], na.rm = TRUE)
  m <- suppressWarnings(glm(formula_grado(g), data = d[ent, ], family = binomial))
  out <- list(val = suppressWarnings(predict(m, newdata = d[val, ], type = "response")))
  if (tambien_ent) out$ent <- fitted(m)
  out
}

# Pliegues estratificados: se reparte por separado los "si" y los "no"
hacer_pliegues <- function(y, k, semilla) {
  set.seed(semilla)
  fold <- integer(length(y))
  for (clase in unique(y)) {
    idx <- which(y == clase)
    fold[idx] <- sample(rep_len(seq_len(k), length(idx)))
  }
  split(seq_along(y), fold)
}

# k-fold: devuelve las predicciones fuera de muestra de TODAS las observaciones
cv_kfold <- function(d, pliegues, g) {
  oof <- numeric(nrow(d))
  for (val in pliegues) {                          # cada pliegue valida una vez
    ent <- setdiff(seq_len(nrow(d)), val)          # el resto entrena
    oof[val] <- ajustar_predecir(d, ent, val, g)$val
  }
  oof
}

# Métricas por pliegue a partir de las predicciones fuera de muestra
metricas_pliegues <- function(d, oof, pliegues) {
  tibble(
    pliegue = seq_along(pliegues),
    brier = vapply(pliegues, function(v) brier_base(d$y[v], oof[v]), numeric(1)),
    auc   = vapply(pliegues, function(v) auc_base(d$y[v], oof[v]), numeric(1))
  )
}
