# 09. Fuga de información -----------------------------------------------------
# Toda transformación que APRENDE de los datos (imputar, estandarizar,
# balancear, seleccionar variables) debe ajustarse dentro de cada pliegue,
# solo con los datos de entrenamiento.
#
# Parte A (datos reales de Puno): cuatro formas de hacerlo, validación cruzada
#   de 5 pliegues sobre el 80 % de entrenamiento; la "verdad" es el 20 % de
#   prueba, que nunca participa.
# Parte B (simulación con ruido puro): selección de variables antes de la CV.

source("R/funciones.R")
puno <- cargar_puno()

set.seed(2026)
corte <- initial_split(puno, prop = 0.80, strata = riego, pool = 0.01)
train <- training(corte); test <- testing(corte)

# CV con datos ya preprocesados "a mano" (sin receta): modelo con fórmula
cv_manual <- function(d, spec, semilla) {
  set.seed(semilla)
  folds <- vfold_cv(d, v = 5, strata = riego, pool = 0.01)
  oof <- bind_rows(lapply(seq_along(folds$splits), function(i) {
    ana <- analysis(folds$splits[[i]]); val <- assessment(folds$splits[[i]])
    wf <- workflow() |> add_formula(riego ~ .) |> add_model(spec)
    ajuste <- suppressWarnings(fit(wf, ana))
    tibble(pliegue = i, conjunto = "validación", riego = val$riego,
           .pred_si = suppressWarnings(predict(ajuste, val, type = "prob"))$.pred_si)
  }))
  oof
}

modelos <- list(
  "Regresión logística" = list(grado = 1, spec = spec_glm()),
  "Random forest (min_n = 25)" = list(grado = 1, spec = spec_rf(min_n = 25))
)

filas <- list()
for (nm in names(modelos)) {
  mm <- modelos[[nm]]
  cat("Modelo:", nm, "\n")
  set.seed(11)
  f5 <- vfold_cv(train, v = 5, strata = riego, pool = 0.01)

  # P1. Pipeline sin balanceo (referencia honesta)
  p1 <- resumen_cv(predicciones_cv(f5, mm$grado, mm$spec))
  # P2. Pipeline con balanceo DENTRO de cada pliegue (honesto)
  p2 <- resumen_cv(predicciones_cv(f5, mm$grado, mm$spec, balancear = TRUE))
  # L1. Imputar y estandarizar TODA la base antes de dividir (fuga leve)
  d_manual <- preprocesar_manual(train)
  l1 <- resumen_cv(cv_manual(d_manual, mm$spec, 11))
  # L2. Además balancear (duplicar casos) ANTES de dividir (fuga fuerte)
  d_bal <- sobremuestrear_manual(d_manual, 11)
  l2 <- resumen_cv(cv_manual(d_bal, mm$spec, 11))

  # Verdad: modelo honesto (pipeline con balanceo) entrenado con todo `train`, evaluado en `test`
  verdad <- error_en_referencia(train, test, mm$grado, mm$spec, balancear = TRUE)

  filas[[nm]] <- bind_rows(
    tibble(escenario = "P1 Pipeline, sin balanceo (honesto)", auc = p1$auc_media[p1$conjunto == "validación"]),
    tibble(escenario = "P2 Pipeline, balanceo dentro del pliegue (honesto)", auc = p2$auc_media[p2$conjunto == "validación"]),
    tibble(escenario = "L1 Estandarizar/imputar antes de dividir", auc = l1$auc_media),
    tibble(escenario = "L2 Balancear antes de dividir", auc = l2$auc_media),
    tibble(escenario = "Verdad: AUC en la prueba (honesto)", auc = verdad$auc)
  ) |> mutate(modelo = nm)
}
res_a <- bind_rows(filas)
print(as.data.frame(res_a))
write_csv(res_a, "resultados/tablas/09a_fuga_datos_reales.csv")

orden <- unique(res_a$escenario)
g1 <- res_a |>
  mutate(escenario = factor(escenario, levels = rev(orden))) |>
  ggplot(aes(auc, escenario, colour = modelo)) +
  geom_point(size = 3, position = position_dodge(width = 0.5)) +
  geom_vline(xintercept = 0.5, linetype = 3, colour = "grey60") +
  scale_colour_manual(values = c("Regresión logística" = col_verde,
                                 "Random forest (min_n = 25)" = col_rojo)) +
  labs(x = "AUC-ROC", y = NULL, colour = NULL,
       title = "Fuga de información en datos reales de Puno",
       subtitle = "Balancear antes de dividir infla el AUC del random forest (filas duplicadas en ambos lados)") +
  tema_cv + theme(legend.position = "top", plot.title.position = "plot")
guardar_fig(g1, "09a_fuga_datos_reales.png", 10, 5)

# ---------------------------------------------------------------------------
# Parte B: SIMULACIÓN. Variable respuesta aleatoria (no hay nada que predecir):
# 50 observaciones y 500 predictores de ruido. El AUC verdadero es 0.5.
# ---------------------------------------------------------------------------
source("R/cv_desde_cero.R")

simular <- function(semilla, n = 50, p = 500, top = 10, k = 5) {
  set.seed(semilla)
  X <- matrix(rnorm(n * p), n, p)
  y <- rbinom(n, 1, 0.5)
  pliegues <- split(sample(n), rep_len(seq_len(k), n))
  seleccionar <- function(filas) {                 # los `top` predictores con mayor diferencia de medias
    d <- abs(colMeans(X[filas[y[filas] == 1], , drop = FALSE]) -
             colMeans(X[filas[y[filas] == 0], , drop = FALSE])) / apply(X[filas, ], 2, sd)
    order(d, decreasing = TRUE)[seq_len(top)]
  }
  ajustar <- function(ent, val, vars) {
    dat <- data.frame(y = y[ent], X[ent, vars, drop = FALSE])
    m <- suppressWarnings(glm(y ~ ., data = dat, family = binomial))
    suppressWarnings(predict(m, newdata = data.frame(X[val, vars, drop = FALSE]), type = "response"))
  }
  # Mal: seleccionar con TODAS las observaciones y luego hacer CV
  vars_todas <- seleccionar(seq_len(n))
  oof_mal <- numeric(n); oof_bien <- numeric(n)
  for (val in pliegues) {
    ent <- setdiff(seq_len(n), val)
    oof_mal[val]  <- ajustar(ent, val, vars_todas)
    oof_bien[val] <- ajustar(ent, val, seleccionar(ent))   # Bien: seleccionar dentro del pliegue
  }
  tibble(semilla = semilla, mal = auc_base(y, oof_mal), bien = auc_base(y, oof_bien))
}
sim <- bind_rows(lapply(1:200, simular))
resumen_b <- tibble(
  esquema = c("Seleccionar variables ANTES de la CV (fuga)", "Seleccionar DENTRO de cada pliegue (correcto)"),
  auc_medio = c(mean(sim$mal), mean(sim$bien)),
  auc_de = c(sd(sim$mal), sd(sim$bien)),
  auc_verdadero = 0.5
)
print(as.data.frame(resumen_b))
write_csv(resumen_b, "resultados/tablas/09b_fuga_simulacion.csv")

g2 <- sim |>
  pivot_longer(c(mal, bien), names_to = "esquema", values_to = "auc") |>
  mutate(esquema = recode(esquema, mal = "Selección antes de la CV\\n(fuga)",
                          bien = "Selección dentro de\\ncada pliegue")) |>
  ggplot(aes(esquema, auc)) +
  geom_hline(yintercept = 0.5, linetype = 2, colour = col_rojo) +
  geom_boxplot(fill = "#d1e8df", colour = col_verde) +
  labs(x = NULL, y = "AUC estimado por CV (200 simulaciones)",
       title = "Simulación con ruido puro: el AUC verdadero es 0.5",
       subtitle = "50 observaciones, 500 predictores sin relación con la respuesta") +
  tema_cv
guardar_fig(g2, "09b_fuga_simulacion.png", 7, 4.8)
