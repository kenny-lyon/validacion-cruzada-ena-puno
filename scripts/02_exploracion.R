# 02. Exploración ----------------------------------------------------------
# Qué debemos saber antes de validar: desbalance, faltantes, estructura de
# conglomerados (observaciones parecidas entre sí) y cambios entre años.

source("R/funciones.R")
library(naniar)

puno <- cargar_puno()

# 1) Clase objetivo
tab_riego <- puno |> count(riego) |> mutate(prop = n / sum(n))
print(tab_riego)
write_csv(tab_riego, "resultados/tablas/02_clase_objetivo.csv")

# 2) Faltantes
faltantes <- miss_var_summary(puno |> select(all_of(vars_modelo)))
print(faltantes |> filter(n_miss > 0))
write_csv(faltantes, "resultados/tablas/02_faltantes.csv")

# 3) Estructura de grupos: productores de un mismo conglomerado-año
tam_grupo <- puno |> count(grupo, name = "productores")
print(summary(tam_grupo$productores))
write_csv(tam_grupo |> summarise(grupos = n(), media = mean(productores),
                                 mediana = median(productores), max = max(productores)),
          "resultados/tablas/02_grupos.csv")

# 4) Cambios entre años
por_anio <- puno |>
  group_by(anio) |>
  summarise(n = n(), conglomerados = n_distinct(conglomerado),
            pct_riego = 100 * mean(riego == "si"), .groups = "drop")
print(por_anio)
write_csv(por_anio, "resultados/tablas/02_por_anio.csv")

# Figuras
g1 <- ggplot(por_anio, aes(factor(anio), pct_riego)) +
  geom_col(fill = col_verde) +
  labs(x = "Año", y = "% con riego", title = "Uso de riego en Puno por año (ENA)") + tema_cv
guardar_fig(g1, "02_riego_por_anio.png", 7, 4)

g2 <- ggplot(tam_grupo, aes(productores)) +
  geom_histogram(binwidth = 1, fill = col_verde, colour = "white") +
  labs(x = "Productores por conglomerado-año", y = "Conglomerados",
       title = "Los productores vienen en grupos",
       subtitle = "Productores del mismo conglomerado se parecen: motivo de la CV agrupada") + tema_cv
guardar_fig(g2, "02_tamano_conglomerados.png", 7, 4)
