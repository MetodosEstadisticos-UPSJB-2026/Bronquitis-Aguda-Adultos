
# ============================================================
# PROYECTO: BRONQUITIS AGUDA EN PERSONAS ADULTAS
# GRUPO 3 - METODOS ESTADISTICOS - UPSJB
# Archivo: analisis_bronquitis_aguda.R
# ============================================================

# 1. INSTALAR Y CARGAR PAQUETES
paquetes <- c("readr", "dplyr", "ggplot2", "janitor")

instalar <- paquetes[!paquetes %in% installed.packages()[, "Package"]]

if (length(instalar) > 0) {
  install.packages(instalar)
}

library(readr)
library(dplyr)
library(ggplot2)
library(janitor)

# 2. IMPORTAR LA BASE DE DATOS
# Coloca tu archivo CSV dentro de la carpeta datos.
# Nombre esperado: datos_bronquitis.csv

if (file.exists("datos/datos_bronquitis.csv")) {

  datos <- read_csv("datos/datos_bronquitis.csv") |>
    clean_names()

  print("Base de datos cargada correctamente")

} else {

  stop("No se encontró datos/datos_bronquitis.csv. Primero coloca tu base de datos CSV en la carpeta datos.")
}

# 3. REVISAR LA INFORMACIÓN
cat("\n--- ESTRUCTURA DE LA BASE DE DATOS ---\n")
str(datos)

cat("\n--- PRIMERAS OBSERVACIONES ---\n")
print(head(datos))

cat("\n--- DATOS FALTANTES ---\n")
print(colSums(is.na(datos)))

# 4. RESUMEN ESTADÍSTICO
cat("\n--- RESUMEN ESTADÍSTICO ---\n")
summary(datos)

# 5. FRECUENCIA POR SEXO
if ("sexo" %in% names(datos)) {

  frecuencia_sexo <- datos |>
    count(sexo, name = "frecuencia") |>
    mutate(porcentaje = round(frecuencia / sum(frecuencia) * 100, 2))

  print(frecuencia_sexo)

  grafico_sexo <- ggplot(datos, aes(x = sexo)) +
    geom_bar(fill = "steelblue") +
    labs(
      title = "Distribución de pacientes según sexo",
      x = "Sexo",
      y = "Número de pacientes"
    ) +
    theme_minimal()

  print(grafico_sexo)

  ggsave("graficos/distribucion_sexo.png",
         grafico_sexo, width = 7, height = 5)
}

# 6. FRECUENCIA POR GRUPOS DE EDAD
if ("edad" %in% names(datos)) {

  grafico_edad <- ggplot(datos, aes(x = edad)) +
    geom_histogram(
      binwidth = 10,
      fill = "darkseagreen",
      color = "black"
    ) +
    labs(
      title = "Distribución de pacientes según edad",
      x = "Edad en años",
      y = "Frecuencia"
    ) +
    theme_minimal()

  print(grafico_edad)

  ggsave("graficos/distribucion_edad.png",
         grafico_edad, width = 7, height = 5)
}

# 7. FRECUENCIA DE SÍNTOMAS
sintomas <- c("tos", "fiebre", "dolor_garganta",
              "esputo", "dificultad_respiratoria")

for (variable in sintomas) {

  if (variable %in% names(datos)) {

    cat("\n--- FRECUENCIA DE", variable, "---\n")
    print(table(datos[[variable]], useNA = "ifany"))
  }
}

# 8. GUARDAR RESULTADOS
if (!dir.exists("resultados")) {
  dir.create("resultados")
}

if (!dir.exists("graficos")) {
  dir.create("graficos")
}

write_csv(
  datos,
  "resultados/base_datos_revisada.csv"
)

cat("\nANÁLISIS PRELIMINAR FINALIZADO.\n")
cat("Revisa las tablas y gráficos generados.\n")
