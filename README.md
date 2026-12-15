# Validación cruzada aplicada a la ENA de Puno

Ejemplo original en **R** (Positron) para el curso de Ciencia de Datos I (UNA Puno).
Tema asignado: **validación cruzada**.

**Autor:** Kenny Leonel Ccora Quispe · Escuela Profesional de Ingeniería Estadística e Informática, UNA Puno

## Pregunta

Un modelo para predecir si un productor agropecuario de Puno usa riego, ¿qué tan bien predice en
productores **nuevos**? Y, sobre todo, ¿cómo estimar ese error de forma confiable y qué errores de
validación inflan los resultados?

## Datos

- **Fuente:** Encuesta Nacional Agropecuaria (ENA), INEI, 2014-2019 y 2022-2025
  (<http://iinei.inei.gob.pe/microdatos/>).
- **Archivo:** `datos/ena_2014_2025_productor.csv.gz`, base consolidada (297 716 productores, 23 variables;
  diccionario en `datos/diccionario.csv`).
- **Población del ejemplo:** productores de Puno (CCDD = 21): **16 428** observaciones en **2 262
  conglomerados-año** (promedio de 7.3 productores por conglomerado).
- **Variable objetivo:** `riego` (1 = al menos un cultivo con riego); solo **8.9 %** riega.
- **Predictores (15):** mujer, edad, educación, lengua originaria, tamaño del hogar, número de parcelas,
  título de propiedad, actividad pecuaria, semilla certificada, fertilizantes, capacitación, asistencia
  técnica, asociatividad, crédito y región natural.
- **Métricas:** AUC-ROC y **Brier** (promedio de (y − p̂)²), que es el MSE de la guía aplicado a
  probabilidades. Un modelo sin información (probabilidad constante 0.089) tiene Brier = 0.0812.
- Licencia de los datos derivados: CC BY 4.0 (ver `LICENSE-DATOS.md`). Citar al INEI como fuente.

## Etapas y resultados

Cada etapa es un script en `scripts/`. Las cifras salen de `resultados/tablas/`.

### 03. Una sola partición: otra partición, otro error
Mismo modelo, 100 particiones aleatorias 70/30.

| Datos | AUC (mín - máx) | Brier (mín - máx) |
|---|---|---|
| Base completa (16 428) | 0.609 - 0.674 | 0.0726 - 0.0840 (×1.16) |
| Muestra pequeña (1 500) | 0.479 - 0.668 | 0.0602 - 0.1072 (×1.78) |

Con pocos datos, el error de validación casi se duplica según el azar de la partición.

### 04. Validación cruzada desde cero (R base) y error vs. complejidad
Muestra de 1 500 productores; las otras ≈ 14 900 filas hacen de "verdad" (datos nuevos que en la
práctica no tendríamos). Complejidad = grado del polinomio en `edad` y `parcelas` (1 a 10).

- El error de **entrenamiento** baja siempre (Brier 0.0779 → 0.0759).
- La **validación cruzada** (k = 5) elige el grado 1 (Brier 0.0805; verdad 0.0801): acierta con el error real.
- Los grados 9 y 10 se vuelven inestables (CV 0.109 y 0.095) aunque el entrenamiento mejore.
- LOOCV da lo mismo que 5 pliegues (0.0805 en el grado 1) pero tarda ≈ 20 s frente a menos de 1 s.

### 05. Elegir k: sesgo, varianza y costo
Mismo modelo (grado 5), 20 repeticiones por k; error verdadero = 0.0817.

| k | Brier medio | DE entre repeticiones | Sesgo vs. verdad | Segundos por CV |
|---|---|---|---|---|
| 2 | 0.0824 | 0.0015 | +0.0008 | 0.04 |
| 3 | 0.0813 | 0.0013 | −0.0004 | 0.04 |
| 5 | 0.0808 | 0.0008 | −0.0008 | 0.09 |
| 10 | 0.0803 | 0.0006 | −0.0013 | 0.18 |
| 20 | 0.0800 | 0.0002 | −0.0016 | 0.36 |
| 50 | 0.0800 | 0.0002 | −0.0016 | 0.87 |
| n (LOOCV) | 0.0801 | – | −0.0016 | 27.7 |

Con k = 2 la estimación es pesimista (entrena con la mitad) y la más inestable. Desde k = 10 la
varianza ya es baja; k = 20, 50 o LOOCV cuestan mucho más y casi no mejoran.

### 06. Flujo completo: elegir con CV, evaluar una vez en la prueba
20 % de prueba (3 286) que no se toca; con el 80 % restante (13 142) se hace CV estratificada de 10
pliegues y un pipeline (`recipes` + `workflows`) que se reajusta **dentro de cada pliegue**.

- **Grado del polinomio:** el menor Brier de CV está en el grado 7, pero la **regla de 1 error estándar**
  elige el grado **1** (el más simple dentro de la incertidumbre). Con 13 000 observaciones la
  complejidad extra casi no cambia el error (Brier de CV ≈ 0.0793 en todos los grados).
- **Random forest:** `min_n` se elige por CV (5 pliegues); el mejor es **400** (AUC 0.648), con un
  máximo interior (25: 0.630; 200: 0.647; 1 600: 0.641).
- **Comparación pareada** (mismos pliegues): RF − regresión logística = +0.0085 de AUC, mayor que su
  error estándar (0.0035), así que se elige el random forest.

| Modelo | AUC en CV | AUC en prueba | Brier en CV | Brier en prueba |
|---|---|---|---|---|
| Regresión logística (grado 1) | 0.640 | 0.653 | 0.0792 | 0.0787 |
| Random forest (min_n = 400) | 0.648 | 0.655 | 0.0791 | 0.0789 |

La CV anticipa bien el desempeño en la prueba. El poder predictivo es **modesto** (el Brier mejora
solo ≈ 3 % frente al modelo sin información).

### 07. Variantes
- **Estratificada:** con la muestra pequeña, la CV sin estratificar deja entre 6 y 21 casos con riego
  por pliegue; la estratificada, 13 o 14. Equilibra los pliegues, aunque aquí la variabilidad entre
  repeticiones del AUC combinado fue similar (0.009 vs. 0.011).
- **Aleatoria vs. agrupada vs. series de tiempo** (AUC medio):

| Esquema | Regresión logística | Random forest (min_n = 5) |
|---|---|---|
| Aleatoria (estratificada) | 0.642 | 0.623 |
| Agrupada por conglomerado | 0.638 | 0.611 |
| Series de tiempo (por año) | 0.614 | 0.589 |

  La validación aleatoria es la más optimista. Al validar hacia adelante en el tiempo el AUC cae ≈ 0.03.
  En 2023 cambia el marco muestral (de 102 a 486 conglomerados) y el % con riego sube de ≈ 6 % a
  ≈ 13 %: el Brier sube de 0.053 (2022) a 0.117 (2023), señal de un cambio de distribución.

### 08. Validación anidada
Lasso sobre un polinomio de grado 8; λ se elige por CV interna. 20 repeticiones con 1 500 productores.

| Estimación | Brier | AUC |
|---|---|---|
| Ingenua (la CV que elige λ) | 0.0797 | 0.596 |
| Anidada (ciclo externo) | 0.0797 | 0.589 |
| Verdad (datos nuevos) | 0.0807 | 0.610 |

Aquí ajustar solo un λ produce poco optimismo (≈ 0.001 de Brier); la anidada da un AUC ligeramente
menor y más variable, como se espera. Importa más cuando se comparan muchos hiperparámetros o modelos
con pocos datos. (El AUC "verdadero" es mayor porque el modelo final usa los 1 500 casos y no el 80 %.)

### 09. Fuga de información
**Datos reales** (CV de 5 pliegues sobre el 80 % de entrenamiento; verdad = prueba):

| Escenario | Reg. logística | Random forest |
|---|---|---|
| P1 Pipeline, sin balanceo | 0.640 | 0.628 |
| P2 Pipeline, balanceo dentro del pliegue | 0.640 | 0.599 |
| L1 Estandarizar/imputar antes de dividir | 0.640 | 0.628 |
| **L2 Balancear antes de dividir** | 0.643 | **0.916** |
| Verdad (AUC en la prueba) | 0.653 | 0.591 |

Estandarizar o imputar antes de dividir casi no cambió nada aquí (pocos NA, variables simples), pero
duplicar casos antes de dividir infló el AUC del random forest de ≈ 0.60 a 0.92.

**Simulación** (ruido puro, 50 observaciones, 500 predictores; AUC verdadero = 0.5): seleccionar
variables antes de la CV da AUC = **0.81**; seleccionarlas dentro de cada pliegue, 0.49.

### 10. Modelo final
Se reentrena con todas las observaciones. Para predecir, la CV eligió el random forest; para
**interpretar** se usa la regresión logística (rendimiento casi igual): odds ratios por 1 DE en
variables numéricas (`resultados/tablas/10_odds_ratios.csv`).
- Región selva: OR 0.54 (IC 95 % 0.46-0.63), menos riego que la sierra.
- Actividad pecuaria: 1.33 (1.22-1.45) · educación secundaria: 1.22 · primaria: 1.18 · capacitación: 1.17 ·
  asociatividad: 1.14 · semilla certificada: 1.11 · crédito: 1.10.
- Lengua originaria: 0.90 (0.85-0.94) · número de parcelas: 0.92 (0.87-0.97).

Son asociaciones, no efectos causales.

## Limitaciones

- No se usan los factores de expansión (`peso`): los resultados describen la muestra, no estiman la
  población de Puno. Los IC de los odds ratios no corrigen la correlación dentro del conglomerado.
- La "verdad" de las etapas 04, 05 y 08 viene de una sola muestra pequeña (semilla 2026).
- Los datos agrupan varios años y hay un cambio de marco muestral en 2023.
- Con filas duplicadas (balanceo) los errores estándar no serían válidos; los odds ratios se calculan
  sin balancear.
- `rsample` avisa de "stratifying groups that make up 1 %": se usa `pool = 0.01` a propósito, porque con
  el 8.9 % de casos con riego el valor por defecto (0.1) agruparía el estrato minoritario y no
  estratificaría.

## Estructura

```
├── datos/
│   ├── ena_2014_2025_productor.csv.gz    # base consolidada ENA (entrada)
│   ├── diccionario.csv
│   └── procesados/ena_puno_riego.csv.gz  # subconjunto de Puno (script 01)
├── R/
│   ├── funciones.R                       # pipeline (recipes), CV con workflows, métricas, particiones
│   └── cv_desde_cero.R                   # CV en R base (equivalente al ejemplo 1 de la guía)
├── scripts/                              # un script por etapa
│   ├── 00_paquetes.R  01_carga_limpieza.R  02_exploracion.R  03_particion_simple.R
│   ├── 04_cv_desde_cero.R  05_elegir_k.R  06_elegir_complejidad.R  07_variantes.R
│   └── 08_validacion_anidada.R  09_fuga_informacion.R  10_modelo_final.R
├── resultados/{figuras,tablas}/
└── run_all.R
```

## Entorno

Resultados generados con (ver `resultados/sessionInfo.txt`):

- **R 4.5.1** (2025-06-13 ucrt), x86_64-w64-mingw32, Windows 11 x64 (build 26300).
- Locale `Spanish_Mexico.utf8`, zona horaria `America/Lima`.

| Paquete | Versión | Uso |
|---|---|---|
| readr | 2.2.0 | lectura de datos |
| dplyr | 1.1.4 | manipulación |
| tidyr | 1.3.2 | manipulación |
| purrr | 1.2.2 | iteración |
| ggplot2 | 4.0.4 | figuras |
| naniar | 1.1.0 | datos faltantes |
| rsample | 1.3.2 | particiones y pliegues de CV |
| recipes | 1.3.3 | preprocesamiento (pipeline) |
| parsnip | 1.7.0 | especificación de modelos |
| workflows | 1.3.0 | pipeline receta + modelo |
| yardstick | 1.5.0 | métricas (AUC, Brier) |
| themis | 1.1.0 | balanceo de clases |
| ranger | 0.18.0 | random forest |
| glmnet | 5.2 | lasso |
| broom | 1.0.11 | odds ratios |

`scripts/00_paquetes.R` instala los que falten (la versión disponible en CRAN puede ser más reciente).

## Cómo reproducir

1. Instalar R (≥ 4.3; probado con 4.5.1) y Positron (o RStudio).
2. Clonar el repositorio y abrir la carpeta como proyecto en Positron.
3. En la consola de R, desde la raíz del proyecto:

```r
source("run_all.R")      # unos 15-20 minutos
```

También se puede ejecutar etapa por etapa (`source("scripts/04_cv_desde_cero.R")`, etc.). Las semillas están
fijas, así que los resultados son reproducibles. `resultados/sessionInfo.txt` guarda las versiones de R y de
los paquetes usados. Los scripts usan UTF-8 (R ≥ 4.2 en Windows ya lo es por defecto).

## Licencia

Código: MIT. Datos derivados: CC BY 4.0 (ver `LICENSE-DATOS.md`).
