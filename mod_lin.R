paquetes <- c("readxl", "ranger")
faltan <- paquetes[!sapply(paquetes, requireNamespace, quietly = TRUE)]
if (length(faltan) > 0) install.packages(faltan, repos = "https://cloud.r-project.org")

library(readxl)
library(ranger)



url <- "https://github.com/scentenoo/Articulo_regresion/raw/main/datos.xlsx"
if (file.exists("datos.xlsx")) {
  archivo <- "datos.xlsx"
} else {
  archivo <- tempfile(fileext = ".xlsx")
  download.file(url, destfile = archivo, mode = "wb")
}
datos <- as.data.frame(read_excel(archivo))
dim(datos)

# MAT = matematicas, CR = lectura critica, CC = sociales, BIO = biologia, ENG = ingles
predictores <- c("MAT_S11", "CR_S11", "CC_S11", "BIO_S11", "ENG_S11")
d <- datos[, c("QR_PRO", predictores)]
colSums(is.na(d))
summary(d)

form <- QR_PRO ~ MAT_S11 + CR_S11 + CC_S11 + BIO_S11 + ENG_S11

rmse <- function(y, yhat) sqrt(mean((y - yhat)^2))
r2 <- function(y, yhat) 1 - sum((y - yhat)^2) / sum((y - mean(y))^2)


#### Random forest ####

set.seed(2025)
rf <- ranger(form, data = d, num.trees = 400, max.depth = 5,
             importance = "permutation")
rf

# error OOB
c(RMSE_OOB = sqrt(rf$prediction.error), R2_OOB = rf$r.squared)


#### Importancia de variables (tabla 6) ####

# en el articulo no dicen en que escala esta el "aporte", entonces
# comparo mas que todo el orden y el porcentaje
imp <- sort(rf$variable.importance, decreasing = TRUE)
tabla6 <- data.frame(variable = names(imp),
                     imp = round(imp, 2),
                     pct = round(100 * imp / sum(imp), 1),
                     row.names = NULL)
tabla6

# lo que sale en el articulo
art6 <- data.frame(variable = c("MAT_S11", "BIO_S11", "CR_S11", "CC_S11", "ENG_S11"),
                   aporte = c(147.14, 93.39, 42.74, 27.79, 9.03))
art6$pct <- round(100 * art6$aporte / sum(art6$aporte), 1)
art6


#### Validacion cruzada 10 folds (tabla 7) ####

set.seed(2025)
k <- 10
fold <- sample(rep(1:k, length.out = nrow(d)))

cv <- data.frame(fold = 1:k, RMSE = NA, R2 = NA)
for (i in 1:k) {
  train <- d[fold != i, ]
  test <- d[fold == i, ]
  m <- ranger(form, data = train, num.trees = 400, max.depth = 5, seed = 2025 + i)
  pred <- predict(m, data = test)$predictions
  cv$RMSE[i] <- rmse(test$QR_PRO, pred)
  cv$R2[i] <- r2(test$QR_PRO, pred)
}
round(cv, 2)
colMeans(cv[, -1])

# articulo: RMSE 10.95, R2 0.69
rbind(articulo = c(RMSE = 10.95, R2 = 0.69),
      replica = round(colMeans(cv[, -1]), 2))


#### Graficos ####

# dependencia parcial: fijo la variable en cada valor de la rejilla
# para todos los estudiantes y promedio lo que predice el modelo
dep_parcial <- function(modelo, datos, var, n = 40) {
  x <- seq(min(datos[[var]]), max(datos[[var]]), length.out = n)
  y <- sapply(x, function(v) {
    aux <- datos
    aux[[var]] <- v
    mean(predict(modelo, data = aux)$predictions)
  })
  data.frame(x, y)
}

dp_mat <- dep_parcial(rf, d, "MAT_S11")
dp_bio <- dep_parcial(rf, d, "BIO_S11")

# figura 1 del articulo
par(mfrow = c(1, 2))
plot(dp_mat, type = "l", lwd = 2, col = "steelblue",
     xlab = "MAT_S11", ylab = "QR_PRO predicho", main = "Matematicas")
rug(d$MAT_S11, col = "gray60")
abline(v = 50, lty = 2, col = "gray50")
plot(dp_bio, type = "l", lwd = 2, col = "darkorange",
     xlab = "BIO_S11", ylab = "QR_PRO predicho", main = "Biologia")
rug(d$BIO_S11, col = "gray60")
abline(v = 40, lty = 2, col = "gray50")
par(mfrow = c(1, 1))

# importancia
par(mar = c(5, 7, 3, 2))
barplot(rev(tabla6$pct), names.arg = rev(tabla6$variable), horiz = TRUE,
        las = 1, col = "steelblue", xlab = "%", main = "Importancia por permutacion")
par(mar = c(5, 4, 4, 2) + 0.1)

# rmse y r2 por fold, la linea roja es lo del articulo
par(mfrow = c(1, 2))
plot(cv$fold, cv$RMSE, type = "b", pch = 19, xlab = "fold", ylab = "RMSE",
     ylim = range(c(cv$RMSE, 10.95)))
abline(h = 10.95, lty = 2, col = "red")
plot(cv$fold, cv$R2, type = "b", pch = 19, xlab = "fold", ylab = "R2",
     ylim = range(c(cv$R2, 0.69)))
abline(h = 0.69, lty = 2, col = "red")
par(mfrow = c(1, 1))

# observados vs predichos
plot(rf$predictions, d$QR_PRO, pch = 16, cex = 0.4, col = rgb(0, 0, 1, 0.2),
     xlab = "predicho (OOB)", ylab = "observado")
abline(0, 1, col = "red", lwd = 2)


#### Modelo lineal (comparacion) ####

mod <- lm(form, data = d)
summary(mod)

yhat <- fitted(mod)
c(RMSE = rmse(d$QR_PRO, yhat), R2 = r2(d$QR_PRO, yhat))

# QR_PRO va de 1 a 100, revisar si el lm predice por fuera
mean(yhat < 0 | yhat > 100) * 100
max(yhat)

par(mfrow = c(2, 2))
plot(mod)
par(mfrow = c(1, 1))
