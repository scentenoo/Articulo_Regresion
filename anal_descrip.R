paquetes <- c("readxl")
faltan <- paquetes[!sapply(paquetes, requireNamespace, quietly = TRUE)]
if (length(faltan) > 0) install.packages(faltan, repos = "https://cloud.r-project.org")
library(readxl)

# -----------------------------------------------------------------------------
url <- "https://github.com/scentenoo/Articulo_regresion/raw/main/datos.xlsx"
# Usa la copia local si existe; si no, la descarga del repositorio
if (file.exists("datos.xlsx")) {
  archivo <- "datos.xlsx"
} else {
  archivo <- tempfile(fileext = ".xlsx")
  download.file(url, destfile = archivo, mode = "wb")
}
datos <- as.data.frame(read_excel(archivo))

dim(datos)
str(datos[, c("GENDER", "STRATUM", "SCHOOL_NAT", "ACADEMIC_PROGRAM",
              "MAT_S11", "CR_S11", "CC_S11", "BIO_S11", "ENG_S11", "QR_PRO")])

predictores <- c("MAT_S11", "CR_S11", "CC_S11", "BIO_S11", "ENG_S11")
etiquetas <- c(MAT_S11 = "Matemáticas", CR_S11 = "Lectura crítica",
               CC_S11 = "Sociales y ciudadanas", BIO_S11 = "Biología",
               ENG_S11 = "Inglés")

colSums(is.na(datos[, c("QR_PRO", predictores)]))

sapply(datos[, c("STRATUM", "REVENUE", "EDU_MOTHER", "JOB")],
       function(x) sum(as.character(x) == "0"))

sapply(datos[, c("QR_PRO", predictores)],
       function(x) sum(x < 0 | x > 100))

resumen <- function(x) c(n = length(x), media = mean(x), mediana = median(x),
                         desv_est = sd(x), min = min(x), q1 = quantile(x, 0.25),
                         q3 = quantile(x, 0.75), max = max(x),
                         asimetria = mean((x - mean(x))^3) / sd(x)^3)
round(t(sapply(datos[, c("QR_PRO", predictores)], resumen)), 2)

c(en_100_pct  = round(100 * mean(datos$QR_PRO == 100), 2),
  mayor_95_pct = round(100 * mean(datos$QR_PRO >= 95), 2))


round(100 * prop.table(table(datos$GENDER)), 1)
round(100 * prop.table(table(datos$SCHOOL_NAT)), 1)
round(100 * prop.table(table(datos$STRATUM)), 1)
sort(table(datos$ACADEMIC_PROGRAM), decreasing = TRUE)


aggregate(QR_PRO ~ GENDER,     data = datos, FUN = function(x) round(c(media = mean(x), mediana = median(x), de = sd(x)), 2))
aggregate(QR_PRO ~ SCHOOL_NAT, data = datos, FUN = function(x) round(c(media = mean(x), mediana = median(x), de = sd(x)), 2))
aggregate(QR_PRO ~ STRATUM,    data = datos, FUN = function(x) round(c(n = length(x), media = mean(x), mediana = median(x)), 2))

por_programa <- aggregate(QR_PRO ~ ACADEMIC_PROGRAM, data = datos,
                          FUN = function(x) c(n = length(x), media = mean(x)))
por_programa <- do.call(data.frame, por_programa)
names(por_programa) <- c("programa", "n", "media")
por_programa <- por_programa[por_programa$n >= 100, ]
por_programa[order(-por_programa$media), ]

round(cor(datos[, c("QR_PRO", predictores)]), 3)
round(cor(datos[, c("QR_PRO", predictores)], method = "spearman"), 3)

par(mfrow = c(1, 2))
hist(datos$QR_PRO, breaks = 40, col = "steelblue", border = "white",
     xlab = "QR_PRO", main = "Razonamiento cuantitativo (Saber Pro)")
abline(v = mean(datos$QR_PRO), lty = 2)
boxplot(datos$QR_PRO, horizontal = TRUE, col = "steelblue",
        xlab = "QR_PRO", main = "Diagrama de caja")
par(mfrow = c(1, 1))

par(mfrow = c(2, 3))
for (v in predictores) {
  hist(datos[[v]], breaks = 30, col = "gray70", border = "white",
       xlab = v, main = etiquetas[v])
}
par(mfrow = c(1, 1))

par(mfrow = c(2, 3))
for (v in predictores) {
  plot(datos[[v]], datos$QR_PRO, pch = 16, cex = 0.3,
       col = rgb(70, 130, 180, 40, maxColorValue = 255),
       xlab = paste0(v, " (", etiquetas[v], ")"), ylab = "QR_PRO",
       main = paste("QR_PRO vs", v))
  lines(lowess(datos[[v]], datos$QR_PRO), col = "firebrick", lwd = 2)
}
par(mfrow = c(1, 1))

set.seed(1)
muestra <- datos[sample(nrow(datos), 2000), c("QR_PRO", predictores)]
pairs(muestra, pch = 16, cex = 0.3, col = rgb(0, 0, 0, 0.2),
      main = "Matriz de dispersión (muestra de 2000 estudiantes)")

par(mfrow = c(1, 2))
boxplot(QR_PRO ~ GENDER, data = datos, col = c("orchid", "skyblue"),
        xlab = "Sexo", ylab = "QR_PRO", main = "QR_PRO por sexo")
boxplot(QR_PRO ~ SCHOOL_NAT, data = datos, col = c("gray80", "gray50"),
        xlab = "Naturaleza del colegio", ylab = "QR_PRO",
        main = "QR_PRO por tipo de colegio")
par(mfrow = c(1, 1))

estr <- datos[as.character(datos$STRATUM) != "0", ]
boxplot(QR_PRO ~ STRATUM, data = estr, col = "steelblue", las = 2,
        xlab = "", ylab = "QR_PRO", main = "QR_PRO por estrato")

banda <- cut(datos$MAT_S11, breaks = quantile(datos$MAT_S11, 0:6 / 6),
             include.lowest = TRUE)
boxplot(datos$QR_PRO ~ banda, col = "steelblue", las = 2, xlab = "",
        ylab = "QR_PRO", main = "QR_PRO por sextil de MAT_S11")
