# 05. Elegir k: sesgo, varianza y costo ---------------------------------------
# Mismo modelo (polinomio de grado 5), misma muestra pequeña de Puno.
# Para cada k se repite la validación cruzada 20 veces con repartos distintos:
# la media frente a la "verdad" muestra el SESGO; la desviación entre
# repeticiones muestra la VARIANZA; el tiempo muestra el COSTO.

source("R/funciones.R")
source("R/cv_desde_cero.R")

puno <- cargar_puno()
sp <- dividir_muestra_pequena(puno)
muestra <- preparar_base(sp$muestra)
resto   <- preparar_base(sp$resto)
todo    <- bind_rows(muestra, resto)
n_m <- nrow(muestra)
g <- 5

verdad <- brier_base(
  resto$y, ajustar_predecir(todo, seq_len(n_m), n_m + seq_len(nrow(resto)), g)$val
)
cat("Error verdadero (Brier) del modelo ajustado con toda la muestra:", round(verdad, 5), "\n")

ks <- c(2, 3, 5, 10, 20, 50)
reps <- 20

res <- bind_rows(lapply(ks, function(k) {
  t0 <- Sys.time()
  b <- vapply(seq_len(reps), function(r) {
    pl <- hacer_pliegues(muestra$y, k, semilla = 1000 * k + r)
    brier_base(muestra$y, cv_kfold(muestra, pl, g))
  }, numeric(1))
  tibble(k = as.character(k), media = mean(b), de_entre_repeticiones = sd(b),
         segundos_por_cv = as.numeric(difftime(Sys.time(), t0, units = "secs")) / reps,
         ajustes = as.numeric(k))
}))

# LOOCV (k = n): determinista, una sola corrida
t0 <- Sys.time()
b_loo <- brier_base(muestra$y, cv_kfold(muestra, as.list(seq_len(n_m)), g))
res <- bind_rows(res, tibble(k = "n (LOOCV)", media = b_loo, de_entre_repeticiones = NA,
                             segundos_por_cv = as.numeric(difftime(Sys.time(), t0, units = "secs")),
                             ajustes = as.numeric(n_m)))
res <- res |> mutate(sesgo_vs_verdad = media - verdad)
print(as.data.frame(res))
write_csv(res, "resultados/tablas/05_elegir_k.csv")

g1 <- res |>
  mutate(k = factor(k, levels = res$k),
         de_entre_repeticiones = coalesce(de_entre_repeticiones, 0)) |>
  ggplot(aes(k, media)) +
  geom_hline(yintercept = verdad, linetype = 2, colour = col_rojo) +
  geom_pointrange(aes(ymin = media - de_entre_repeticiones,
                      ymax = media + de_entre_repeticiones), colour = col_verde) +
  annotate("text", x = 1, y = verdad, label = "error verdadero", colour = col_rojo,
           vjust = -0.8, hjust = 0.2, size = 3.5) +
  labs(x = "k (número de pliegues)", y = "Brier estimado por CV",
       title = "Elegir k: sesgo y varianza",
       subtitle = "Media ± 1 DE de 20 repeticiones por k (muestra de 1 500 productores)") +
  tema_cv
guardar_fig(g1, "05_elegir_k.png", 8, 4.5)
