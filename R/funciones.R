# Funciones del proyecto: validación cruzada
# Datos: ENA 2014-2025, productores agropecuarios de Puno (INEI)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(recipes)
  library(workflows)
  library(parsnip)
  library(rsample)
  library(yardstick)
  library(themis)
})

# ---- Constantes -------------------------------------------------------------

vars_modelo <- c(
  "mujer", "edad", "educ", "lengua_originaria", "tam_hogar", "parcelas",
  "titulo", "pecuaria", "semilla", "fertiliz", "capacita", "asist", "asoc",
  "credito", "region"
)
niveles_educ   <- c("sin_nivel", "primaria", "secundaria", "superior")
niveles_region <- c("sierra", "selva")

tema_cv <- theme_minimal(base_size = 13)
col_verde <- "#2a7f62"
col_rojo  <- "#c8553d"
col_gris  <- "#6b7280"

# ---- Datos ------------------------------------------------------------------

# Base de Puno lista para usar. `grupo` identifica la unidad primaria de
# muestreo (conglomerado dentro de cada año), que se usa en la CV agrupada.
cargar_puno <- function(ruta = "datos/procesados/ena_puno_riego.csv.gz") {
  read_csv(ruta, col_types = cols(conglomerado = "c"), show_col_types = FALSE) |>
    mutate(
      riego = factor(riego, levels = c("si", "no")),   # evento = "si"
      grupo = paste(anio, conglomerado, sep = "_")
    )
}

# Muestra pequeña fija (equivale a los "30 puntos" de la guía): sirve para que
# el sobreajuste sea visible. El resto de la base (`resto`) actúa como
# "verdad": un conjunto grande e independiente para medir el error real.
dividir_muestra_pequena <- function(datos, n = 1500, semilla = 2026) {
  set.seed(semilla)
  idx <- datos |>
    mutate(.fila = row_number()) |>
    group_by(riego) |>
    slice_sample(prop = n / nrow(datos)) |>
    pull(.fila)
  list(muestra = datos[idx, ], resto = datos[-idx, ])
}

# ---- Especificaciones de modelo ---------------------------------------------

spec_glm <- function() logistic_reg() |> set_engine("glm")

spec_rf <- function(min_n = 100, semilla = 1, importancia = "none") {
  rand_forest(trees = 300, min_n = min_n) |>
    set_engine("ranger", seed = semilla, importance = importancia) |>
    set_mode("classification")
}

# ---- Pipeline: receta de preprocesamiento ------------------------------------
# `grado` = grado del polinomio en edad y parcelas (complejidad del modelo).
# Todo lo que se aprende (mediana, medias, desviaciones, coeficientes del
# polinomio ortogonal, dummies) se calcula solo con los datos de entrenamiento.
crear_receta <- function(datos_train, grado = 1, balancear = FALSE, semilla = 1) {
  rec <- recipe(riego ~ ., data = datos_train) |>
    step_mutate(
      educ   = factor(educ, levels = 0:3, labels = niveles_educ),
      region = factor(region, levels = 2:3, labels = niveles_region)
    ) |>
    step_impute_median(parcelas) |>
    step_log(parcelas, tam_hogar) |>
    step_poly(edad, parcelas, degree = grado) |>
    step_dummy(all_nominal_predictors()) |>
    step_zv(all_predictors()) |>
    step_normalize(all_numeric_predictors())
  if (balancear) rec <- rec |> step_upsample(riego, over_ratio = 1, seed = semilla)
  rec
}

crear_workflow <- function(receta, modelo) {
  workflow() |> add_recipe(receta) |> add_model(modelo)
}

# ---- Métricas ----------------------------------------------------------------
# Brier = MSE de las probabilidades: es el equivalente del MSE de la guía.

auc_vec   <- function(y, p) roc_auc_vec(y, p, event_level = "first")
brier_vec <- function(y, p) brier_class_vec(y, p, event_level = "first")

metricas_de <- function(y, p) {
  tibble(auc = auc_vec(y, p), brier = brier_vec(y, p))
}

# ---- Validación cruzada con el pipeline --------------------------------------
# Recibe un conjunto de particiones de rsample (vfold_cv, group_vfold_cv,
# manual_rset...) y devuelve las predicciones fuera de muestra de cada pliegue.
# La receta se vuelve a ajustar DENTRO de cada pliegue (sin fuga).
predicciones_cv <- function(rset, grado = 1, spec = spec_glm(),
                            balancear = FALSE, semilla = 1,
                            incluir_entrenamiento = FALSE) {
  salida <- vector("list", length(rset$splits))
  for (i in seq_along(rset$splits)) {
    s   <- rset$splits[[i]]
    ana <- analysis(s)   |> select(riego, all_of(vars_modelo))
    eva <- assessment(s) |> select(riego, all_of(vars_modelo))
    rec <- crear_receta(ana, grado, balancear, semilla)
    ajuste <- suppressWarnings(fit(crear_workflow(rec, spec), ana))
    p_val <- suppressWarnings(predict(ajuste, eva, type = "prob"))
    filas <- tibble(pliegue = i, conjunto = "validación",
                    riego = eva$riego, .pred_si = p_val$.pred_si)
    if (incluir_entrenamiento) {
      p_ent <- suppressWarnings(predict(ajuste, ana, type = "prob"))
      filas <- bind_rows(filas, tibble(pliegue = i, conjunto = "entrenamiento",
                                       riego = ana$riego, .pred_si = p_ent$.pred_si))
    }
    salida[[i]] <- filas
  }
  bind_rows(salida)
}

# Métricas por pliegue (y conjunto)
metricas_por_pliegue <- function(pred) {
  pred |>
    group_by(pliegue, conjunto) |>
    summarise(auc = auc_vec(riego, .pred_si), brier = brier_vec(riego, .pred_si),
              n = n(), n_si = sum(riego == "si"), .groups = "drop")
}

# CV(k) = promedio de las métricas de los k pliegues (+ desviación estándar)
resumen_cv <- function(pred) {
  m <- metricas_por_pliegue(pred)
  m |>
    group_by(conjunto) |>
    summarise(auc_media = mean(auc), auc_de = sd(auc),
              brier_media = mean(brier), brier_de = sd(brier),
              .groups = "drop")
}

# Error "verdadero": ajusta con `ana` y evalúa en un conjunto grande y aparte
error_en_referencia <- function(ana, ref, grado = 1, spec = spec_glm(),
                                balancear = FALSE, semilla = 1) {
  ana <- ana |> select(riego, all_of(vars_modelo))
  ref <- ref |> select(riego, all_of(vars_modelo))
  rec <- crear_receta(ana, grado, balancear, semilla)
  ajuste <- suppressWarnings(fit(crear_workflow(rec, spec), ana))
  p <- suppressWarnings(predict(ajuste, ref, type = "prob"))
  metricas_de(ref$riego, p$.pred_si)
}

# ---- Particiones especiales --------------------------------------------------

# Series de tiempo: se entrena con los años anteriores y se valida con el año
# siguiente (expanding window); nunca se baraja el tiempo.
pliegues_por_anio <- function(datos, min_anios_entrenamiento = 3) {
  anios <- sort(unique(datos$anio))
  val   <- anios[-seq_len(min_anios_entrenamiento)]
  splits <- lapply(val, function(a) {
    make_splits(list(analysis = which(datos$anio < a),
                     assessment = which(datos$anio == a)), data = datos)
  })
  manual_rset(splits, ids = paste0("valida_", val))
}

# ---- Preprocesamiento MANUAL (sin pipeline), para mostrar la fuga ------------
preprocesar_manual <- function(datos) {
  d <- datos |>
    select(riego, all_of(vars_modelo)) |>
    mutate(
      parcelas  = if_else(is.na(parcelas), median(parcelas, na.rm = TRUE), parcelas),
      parcelas  = log(parcelas),
      tam_hogar = log(tam_hogar),
      educ   = factor(educ, levels = 0:3, labels = niveles_educ),
      region = factor(region, levels = 2:3, labels = niveles_region)
    )
  X <- as.data.frame(model.matrix(riego ~ ., data = d)[, -1, drop = FALSE])
  X <- X[, vapply(X, function(x) sd(x) > 0, logical(1)), drop = FALSE]
  X <- X |> mutate(across(everything(), ~ as.numeric(scale(.x))))
  bind_cols(riego = d$riego, X)
}

sobremuestrear_manual <- function(d, semilla) {
  set.seed(semilla)
  pos <- d |> filter(riego == "si")
  neg <- d |> filter(riego == "no")
  extra <- pos[sample(nrow(pos), nrow(neg) - nrow(pos), replace = TRUE), ]
  bind_rows(neg, pos, extra)
}

guardar_fig <- function(g, nombre, ancho = 8, alto = 4.5) {
  ggsave(file.path("resultados/figuras", nombre), g, width = ancho,
         height = alto, dpi = 150)
}
