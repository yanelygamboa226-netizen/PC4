
# Autora: Yanely Gamboa Mayhua
# Practica Calificada 4
# Analisis de la relacion entre horas de practica y puntaje
# Prueba bilateral de correlacion de Pearson
# PC4 - Sistematizacion y Metodos Estadisticos
# Analisis reproducible con R base. Abrir el proyecto en su raiz.
# Ejecutar desde una sesion nueva: source("analisis.R")

archivo <- file.path("datos", "practica.csv")
if (!file.exists(archivo)) stop("Falta datos/practica.csv. Abra primero el proyecto RStudio.")
datos <- read.csv(archivo, stringsAsFactors = FALSE, na.strings = c("", "NA"))

# Comprobaciones de estructura e identificadores.
columnas_esperadas <- c("id", "horas", "puntaje")
if (!identical(names(datos), columnas_esperadas)) stop("Las columnas no son id, horas, puntaje.")
if (anyNA(datos$id) || anyDuplicated(datos$id)) stop("Hay ID vacios o repetidos.")
if (!is.numeric(datos$horas) || !is.numeric(datos$puntaje)) stop("Horas y puntaje deben ser numericos.")
if (any(datos$horas < 0, na.rm = TRUE)) stop("Se detectaron horas negativas.")
if (any(datos$puntaje < 0 | datos$puntaje > 20, na.rm = TRUE)) stop("Puntaje fuera de 0 a 20.")

# El mismo conjunto de pares completos se usa en todos los calculos.
pares_validos <- complete.cases(datos[, c("horas", "puntaje")])
analizados <- datos[pares_validos, , drop = FALSE]
excluidos <- datos$id[!pares_validos]
n_recibidos <- nrow(datos)
n_analizados <- nrow(analizados)
if (n_analizados < 4L) stop("No hay suficientes pares completos.")

# Estadistica descriptiva: desviacion estandar MUESTRAL (sd usa n-1).
media_horas <- mean(analizados$horas)
de_horas <- sd(analizados$horas)
media_puntaje <- mean(analizados$puntaje)
de_puntaje <- sd(analizados$puntaje)

# Correlacion de Pearson bilateral; nivel de confianza 95%.
prueba <- cor.test(analizados$horas, analizados$puntaje,
                   method = "pearson", alternative = "two.sided", conf.level = 0.95)
r <- unname(prueba$estimate)
p <- prueba$p.value
ic <- unname(prueba$conf.int)

# Crear productos regenerables sin modificar el archivo de datos original.
dir.create("resultados", showWarnings = FALSE, recursive = TRUE)
resumen <- data.frame(
  indicador = c("registros_recibidos", "registros_analizados", "registros_excluidos",
                "ids_excluidos", "media_horas", "de_muestral_horas",
                "media_puntaje", "de_muestral_puntaje", "pearson_r", "p_bilateral",
                "ic95_inferior", "ic95_superior", "alfa"),
  valor = c(as.character(n_recibidos), as.character(n_analizados),
            as.character(length(excluidos)), paste(excluidos, collapse = ";"),
            format(media_horas, digits = 12), format(de_horas, digits = 12),
            format(media_puntaje, digits = 12), format(de_puntaje, digits = 12),
            format(r, digits = 12), format(p, digits = 12),
            format(ic[1], digits = 12), format(ic[2], digits = 12), "0.05"),
  stringsAsFactors = FALSE
)
write.csv(resumen, file.path("resultados", "resumen.csv"), row.names = FALSE)

png(file.path("resultados", "dispersion.png"), width = 1200, height = 850, res = 140)
plot(analizados$horas, analizados$puntaje, pch = 19,
     main = "Horas de practica con R y puntaje de estadistica",
     xlab = "Horas semanales de practica con R",
     ylab = "Puntaje en estadistica (0-20)",
     xlim = c(0, 11), ylim = c(0, 20))
abline(lm(puntaje ~ horas, data = analizados), lty = 2)
grid()
dev.off()

interpretacion <- if (p < 0.05) {
  "Se rechaza H0 de correlacion lineal poblacional nula al 5%."
} else {
  "No se rechaza H0 de correlacion lineal poblacional nula al 5%."
}
texto <- c(
  "PC4 - CORRELACION DE PEARSON (BILATERAL)",
  paste("Recibidos:", n_recibidos),
  paste("Pares completos:", n_analizados),
  paste("Registros excluidos por puntaje faltante:", paste(excluidos, collapse = ", ")),
  sprintf("Media/DE muestral horas: %.4f / %.4f", media_horas, de_horas),
  sprintf("Media/DE muestral puntaje: %.4f / %.4f", media_puntaje, de_puntaje),
  sprintf("r: %.6f", r),
  sprintf("p bilateral: %.8f", p),
  sprintf("IC del 95%% para r: [%.6f, %.6f]", ic[1], ic[2]),
  paste("Decision:", interpretacion),
  "Interpretacion: relacion lineal positiva y fuerte en esta pequena muestra simulada.",
  "Limitacion: no demuestra causalidad; n=10 y datos simulados no permiten generalizar.",
  "",
  "SALIDA COMPLETA DE cor.test:",
  capture.output(print(prueba))
)
writeLines(texto, file.path("resultados", "correlacion.txt"), useBytes = TRUE)
capture.output(sessionInfo(), file = file.path("resultados", "sesion.txt"))
cat(paste(texto[1:12], collapse = "\n"), "\n")
cat("Archivos generados en resultados/: resumen.csv, dispersion.png, correlacion.txt, sesion.txt\n")
