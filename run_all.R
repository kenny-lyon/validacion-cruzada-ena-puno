# Ejecuta todo el análisis de principio a fin (desde la raíz del proyecto).
# Tiempo aproximado: 15-20 minutos.

for (s in c("00_paquetes", "01_carga_limpieza", "02_exploracion", "03_particion_simple",
            "04_cv_desde_cero", "05_elegir_k", "06_elegir_complejidad", "07_variantes",
            "08_validacion_anidada", "09_fuga_informacion", "10_modelo_final")) {
  cat("\n=====", s, "=====\n")
  source(file.path("scripts", paste0(s, ".R")), echo = FALSE, encoding = "UTF-8")
}
writeLines(capture.output(sessionInfo()), "resultados/sessionInfo.txt")
