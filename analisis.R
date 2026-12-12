paquetes <- c("readxl", "gamlss", "ZeroOneDists", "ranger", "lmtest")
faltan <- paquetes[!sapply(paquetes, requireNamespace, quietly = TRUE)]
if (length(faltan) > 0) install.packages(faltan, repos = "https://cloud.r-project.org")
suppressMessages({
  library(readxl); library(gamlss); library(ZeroOneDists)
  library(ranger); library(lmtest)
})

args <- commandArgs(trailingOnly = TRUE)
raiz <- if (length(args) > 0) args[1] else "."
dir.create(file.path(raiz, "figs"), showWarnings = FALSE)
dir.create(file.path(raiz, "tablas"), showWarnings = FALSE)
salida <- file.path(raiz, "resultados.txt")
cat("", file = salida)
reg <- function(...) {
  txt <- paste0(...)
  cat(txt, "\n", file = salida, append = TRUE); cat(txt, "\n")
}
R <- list()
fmt <- function(x, k = 2) formatC(x, format = "f", digits = k, decimal.mark = ",",
                                  big.mark = ".")
fmtp <- function(p) sapply(p, function(q) {
  if (q < 1e-300) return("$<10^{-300}$")
  if (q >= 0.001) return(fmt(q, 3))
  e <- floor(log10(q)); m <- round(q / 10^e)
  if (m == 10) { m <- 1; e <- e + 1 }
  sprintf("$%d\\times10^{%d}$", m, e)
})
ctrl <- gamlss.control(n.cyc = 200, trace = FALSE)

col_m <- "#257de0"; col_h <- "#f47230"; gris <- "#666666"; gris2 <- "#bbbbbb"

# datos
url <- "https://github.com/scentenoo/Articulo_regresion/raw/main/datos.xlsx"
archivo <- file.path(raiz, "datos.xlsx")
if (!file.exists(archivo)) {
  archivo <- tempfile(fileext = ".xlsx")
  download.file(url, destfile = archivo, mode = "wb")
}
d0 <- as.data.frame(read_excel(archivo))
R$n_bruto <- nrow(d0)

d <- d0[as.character(d0$STRATUM) != "0", ]
PRUEBA <- Sys.getenv("PRUEBA") != ""
if (PRUEBA) { set.seed(9); d <- d[sample(nrow(d), 2500), ] }
R$n <- nrow(d)

S11 <- c("MAT_S11", "CR_S11", "CC_S11", "BIO_S11", "ENG_S11")
f_s11 <- paste(S11, collapse = " + ")

d$y      <- d$QR_PRO / 100
d$techo  <- as.integer(d$QR_PRO == 100)
d$sexo   <- factor(ifelse(d$GENDER == "M", "Hombre", "Mujer"),
                   levels = c("Mujer", "Hombre"))
d$estrato <- factor(as.integer(sub("Stratum ", "", d$STRATUM)))
d$S11    <- rowMeans(d[, S11])
d$banda  <- cut(d$S11, quantile(d$S11, 0:6 / 6), include.lowest = TRUE,
                labels = 1:6)

sin_dato <- function(x) { x <- as.character(x); x[x == "0"] <- "Sin dato"; factor(x) }
for (v in c("EDU_MOTHER", "REVENUE", "JOB", "SISBEN"))
  d[[v]] <- sin_dato(d[[v]])
for (v in c("SEL", "SEL_IHE")) d[[v]] <- factor(d[[v]])
for (v in c("INTERNET", "COMPUTER", "CAR", "MOBILE", "SCHOOL_NAT"))
  d[[v]] <- factor(d[[v]])
tab_prog <- table(d$ACADEMIC_PROGRAM)
d$programa <- factor(ifelse(d$ACADEMIC_PROGRAM %in% names(tab_prog[tab_prog >= 30]),
                            d$ACADEMIC_PROGRAM, "OTROS"))
d$universidad <- factor(d$UNIVERSITY)

socio <- c("estrato", "EDU_MOTHER", "REVENUE", "SISBEN", "JOB", "SCHOOL_NAT",
           "INTERNET", "COMPUTER", "CAR", "MOBILE", "SEL", "SEL_IHE")

# descriptivos de la respuesta
asim <- function(x) mean((x - mean(x))^3) / sd(x)^3
R$media <- mean(d$QR_PRO); R$de <- sd(d$QR_PRO); R$mediana <- median(d$QR_PRO)
R$asim <- asim(d$QR_PRO); R$pct100 <- 100 * mean(d$techo)
R$pct_mujer <- 100 * mean(d$sexo == "Mujer")
R$n_cont <- sum(d$techo == 0)
R$n_prog <- nlevels(d$programa); R$n_univ <- nlevels(d$universidad)
reg("n bruto = ", R$n_bruto, "; n = ", R$n, "; n parte continua = ", R$n_cont)
reg(sprintf("QR_PRO: media %.2f, DE %.2f, mediana %.0f, asimetría %.2f, %%en 100 = %.2f",
            R$media, R$de, R$mediana, R$asim, R$pct100))
reg(sprintf("Mujeres %.1f%%; programas (agrupados) %d; universidades %d",
            R$pct_mujer, R$n_prog, R$n_univ))

desc <- t(sapply(d[, c("QR_PRO", S11)], function(x)
  c(media = mean(x), de = sd(x), min = min(x), mediana = median(x),
    max = max(x), asim = asim(x))))
etq <- c(QR_PRO = "QR\\_PRO (Saber Pro)", MAT_S11 = "Matemáticas (S11)",
         CR_S11 = "Lectura crítica (S11)", CC_S11 = "Sociales y ciudadanas (S11)",
         BIO_S11 = "Biología (S11)", ENG_S11 = "Inglés (S11)")
lin <- sprintf("%s & %s & %s & %s & %s & %s & %s \\\\",
               etq[rownames(desc)], fmt(desc[, 1]), fmt(desc[, 2]), fmt(desc[, 3], 0),
               fmt(desc[, 4], 0), fmt(desc[, 5], 0), fmt(desc[, 6]))
writeLines(lin, file.path(raiz, "tablas", "descriptivos.tex"))

# replica
rmse <- function(y, yh) sqrt(mean((y - yh)^2))
r2   <- function(y, yh) 1 - sum((y - yh)^2) / sum((y - mean(y))^2)
form <- as.formula(paste("QR_PRO ~", f_s11))

mco <- lm(form, data = d)
yh <- fitted(mco)
bp <- bptest(mco)
R$mco <- list(r2 = summary(mco)$r.squared, rmse = rmse(d$QR_PRO, yh),
              fuera = 100 * mean(yh < 0 | yh > 100), max = max(yh),
              bp = unname(bp$statistic), bp_p = bp$p.value)
reg(sprintf("MCO: R2 %.3f, RMSE %.2f, %% predicciones fuera de [0,100] %.2f, máx %.1f, BP %.1f (p=%.1e)",
            R$mco$r2, R$mco$rmse, R$mco$fuera, R$mco$max, R$mco$bp, R$mco$bp_p))

cv_rf <- function(datos, formula, resp, k = 10, ...) {
  set.seed(2025)
  fold <- sample(rep(1:k, length.out = nrow(datos)))
  res <- sapply(1:k, function(i) {
    m <- ranger(formula, data = datos[fold != i, ], num.trees = 400,
                seed = 2025 + i, ...)
    p <- predict(m, data = datos[fold == i, ])$predictions
    y <- datos[[resp]][fold == i]
    c(rmse(y, p), r2(y, p))
  })
  rowMeans(res)
}
rf1 <- cv_rf(d, form, "QR_PRO", max.depth = 5)
rf2 <- cv_rf(d, form, "QR_PRO")
rf3 <- cv_rf(d, as.formula(paste("G_SC ~", f_s11)), "G_SC", max.depth = 5)
R$rf <- rbind(exacta = rf1, sin_prof = rf2, gsc = rf3)
reg(sprintf("RF (400 árboles, prof. 5, CV 10): RMSE %.2f, R2 %.3f | sin límite: %.2f, %.3f | G_SC: %.2f, %.3f",
            rf1[1], rf1[2], rf2[1], rf2[2], rf3[1], rf3[2]))
writeLines(c(
  "Reportado en el artículo original & 10,95 & 0,69 \\\\",
  sprintf("Configuración reportada (400 árboles, profundidad 5) & %s & %s \\\\",
          fmt(rf1[1], 2), fmt(rf1[2], 3)),
  sprintf("Sin límite de profundidad & %s & %s \\\\", fmt(rf2[1], 2), fmt(rf2[2], 3)),
  sprintf("Respuesta = puntaje global (G\\_SC) & %s & %s \\\\", fmt(rf3[1], 2), fmt(rf3[2], 3)),
  sprintf("Regresión lineal (MCO, ajuste en la muestra) & %s & %s \\\\",
          fmt(R$mco$rmse, 2), fmt(R$mco$r2, 3))),
  file.path(raiz, "tablas", "rf.tex"))

# modelo propuesto en dos partes
dc <- d[d$techo == 0, ]
f_mu <- as.formula(paste("y ~", f_s11))

familias <- c("LOGITNO", "BER2", "BER", "BE", "SIMPLEX", "UPHN", "UHLG", "UMB")
ajusta <- function(fam, fmu, fsig = ~1, datos = "dc") {
  tryCatch(do.call("gamlss", list(formula = fmu, sigma.formula = fsig,
                                  family = get(fam)(), data = as.name(datos),
                                  control = ctrl)),
           error = function(e) { message(fam, ": ", conditionMessage(e)); NULL })
}
fits <- lapply(familias, ajusta, fmu = f_mu)
names(fits) <- familias
aic <- sapply(fits, function(m) if (is.null(m)) NA else AIC(m))
npar <- sapply(fits, function(m) if (is.null(m)) NA else m$df.fit)
gd <- sapply(fits, function(m) if (is.null(m)) NA else deviance(m))
orden <- order(aic)
R$aic <- data.frame(familia = familias, df = npar, gd = gd, aic = aic)[orden, ]
reg("AIC por familia (mu ~ Saber 11):"); for (i in orden)
  reg(sprintf("  %-8s df=%2d  AIC=%10.1f", familias[i], npar[i], aic[i]))
nombre_fam <- c(LOGITNO = "Logit-normal (LOGITNO)", BER2 = "Beta rectangular 2 (BER2)$^\\dagger$",
                BER = "Beta rectangular (BER)$^\\dagger$", BE = "Beta (BE)",
                SIMPLEX = "Simplex (SIMPLEX)", UPHN = "Unit power half-normal (UPHN)$^\\dagger$",
                UHLG = "Unit half-logistic geometric (UHLG)$^\\dagger$",
                UMB = "Unit Maxwell--Boltzmann (UMB)$^\\dagger$")
writeLines(sprintf("%s & %d & %s & %s \\\\", nombre_fam[familias[orden]], npar[orden],
                   fmt(aic[orden], 1), fmt(aic[orden] - min(aic, na.rm = TRUE), 1)),
           file.path(raiz, "tablas", "familias.tex"))

set.seed(2026)
d$muestra <- factor(ifelse(runif(nrow(d)) < 0.5, "Descubrimiento", "Confirmación"),
                    levels = c("Descubrimiento", "Confirmación"))
dc <- d[d$techo == 0, ]
dD <- dc[dc$muestra == "Descubrimiento", ]; dC <- dc[dc$muestra == "Confirmación", ]
R$nD <- nrow(dD); R$nC <- nrow(dC)
reg("n descubrimiento = ", R$nD, "; n confirmación = ", R$nC)

tabla_mu <- function(m) {
  invisible(capture.output(s <- summary(m, type = "qr")))
  s[seq_len(sum(!is.na(coef(m, "mu")))), , drop = FALSE]
}
coef_mu <- function(m, termino) {
  t <- tabla_mu(m)
  if (!termino %in% rownames(t)) {
    partes <- strsplit(termino, ":")[[1]]
    termino <- rownames(t)[sapply(strsplit(rownames(t), ":"), function(x) setequal(x, partes))]
  }
  b <- t[termino, 1]; se <- t[termino, 2]
  c(b = b, se = se, li = b - 1.96 * se, ls = b + 1.96 * se,
    p = 2 * pnorm(-abs(b / se)))
}

coef_mu_v <- function(m, termino) {
  b <- coef(m, "mu"); k <- which(names(b) == termino)
  se <- sqrt(diag(vcov(m)))[k]
  c(b = unname(b[k]), se = unname(se), li = unname(b[k] - 1.96 * se),
    ls = unname(b[k] + 1.96 * se), p = unname(2 * pnorm(-abs(b[k] / se))))
}

# brecha por sexo
f_sexo <- as.formula(paste("y ~", f_s11, "+ sexo"))
mD <- ajusta("LOGITNO", f_sexo, datos = "dD")
mC <- ajusta("LOGITNO", f_sexo, datos = "dC")
R$sexo_D <- coef_mu(mD, "sexoHombre"); R$sexo_C <- coef_mu(mC, "sexoHombre")
reg(sprintf("Sexo (LOGITNO) descubrimiento: b=%.3f [%.3f, %.3f] p=%.1e",
            R$sexo_D[1], R$sexo_D[3], R$sexo_D[4], R$sexo_D[5]))
reg(sprintf("Sexo (LOGITNO) confirmación:   b=%.3f [%.3f, %.3f] p=%.1e",
            R$sexo_C[1], R$sexo_C[3], R$sexo_C[4], R$sexo_C[5]))

# robustez a controles
ctrls <- list(
  "Solo Saber 11" = "",
  "+ programa académico" = "+ programa",
  "+ universidad" = "+ universidad",
  "+ programa + universidad" = "+ programa + universidad",
  "+ variables socioeconómicas" = paste("+", paste(socio, collapse = " + ")),
  "+ todo lo anterior" = paste("+ programa + universidad +", paste(socio, collapse = " + ")))
rob <- t(sapply(ctrls, function(ex) {
  m <- ajusta("LOGITNO", as.formula(paste("y ~", f_s11, "+ sexo", ex)), datos = "dC")
  coef_mu(m, "sexoHombre")
}))
R$sexo_ctrl <- rob
reg("Sexo con controles (confirmación):"); print(round(rob, 4))
writeLines(sprintf("%s & %s & [%s; %s] & %s \\\\", names(ctrls), fmt(rob[, 1], 3),
                   fmt(rob[, 3], 3), fmt(rob[, 4], 3), fmtp(rob[, 5])),
           file.path(raiz, "tablas", "sexo_controles.tex"))

# robustez entre familias
fam_sexo <- t(sapply(c("LOGITNO", "BER2", "BE", "SIMPLEX"), function(f) {
  m <- ajusta(f, f_sexo, datos = "dC"); coef_mu_v(m, "sexoHombre")
}))
R$sexo_fam <- fam_sexo
reg("Sexo entre familias (confirmación):"); print(round(fam_sexo, 4))

# arbitro sin modelo
logit <- function(p) log(p / (1 - p))
arb <- t(sapply(levels(d$banda), function(b) {
  x <- d[d$banda == b, ]
  mm <- median(x$QR_PRO[x$sexo == "Mujer"]); mh <- median(x$QR_PRO[x$sexo == "Hombre"])
  c(n = nrow(x), mujer = mm, hombre = mh, dif = mh - mm,
    dif_logit = logit(min(mh, 99.5) / 100) - logit(min(mm, 99.5) / 100))
}))
R$arbitro <- arb
reg("Árbitro sin modelo (medianas por banda):"); print(round(arb, 3))

# tamano del efecto en puntos
mT <- ajusta("LOGITNO", f_sexo, datos = "dc")
perf <- sapply(c(p10 = .1, p50 = .5, p90 = .9),
               function(q) sapply(dc[, S11], function(x) unname(quantile(x, q))))
efecto <- t(sapply(colnames(perf), function(q) {
  nd <- as.data.frame(t(perf[, q]))[rep(1, 2), ]; nd$sexo <- factor(c("Mujer", "Hombre"),
                                                                   levels = levels(d$sexo))
  mu <- predict(mT, newdata = nd, what = "mu", type = "response", data = dc)
  c(mujer = 100 * mu[1], hombre = 100 * mu[2], brecha = 100 * (mu[2] - mu[1]))
}))
R$efecto <- efecto
reg("Brecha en puntos por perfil:"); print(round(efecto, 2))

# interaccion sexo x mat_s11
f_int <- as.formula(paste("y ~", f_s11, "+ sexo + sexo:MAT_S11"))
R$int_D <- coef_mu(ajusta("LOGITNO", f_int, datos = "dD"), "sexoHombre:MAT_S11")
R$int_C <- coef_mu(ajusta("LOGITNO", f_int, datos = "dC"), "sexoHombre:MAT_S11")
reg(sprintf("Interacción sexo:MAT  D: b=%.4f p=%.1e | C: b=%.4f p=%.1e",
            R$int_D[1], R$int_D[5], R$int_C[1], R$int_C[5]))

mI <- ajusta("LOGITNO", f_int, datos = "dc")
R$int_T <- coef_mu(mI, "sexoHombre:MAT_S11")
bI <- coef(mI, "mu"); kI <- grep(":", names(bI))
qmat <- quantile(dc$MAT_S11, c(.1, .9))
R$int_brecha <- c(mat = unname(qmat), brecha = unname(bI["sexoHombre"] + bI[kI] * qmat))
reg(sprintf("Interacción (toda la parte continua): b=%.4f p=%.1e; brecha logit en MAT=%g: %.3f; en MAT=%g: %.3f",
            R$int_T[1], R$int_T[5], qmat[1], R$int_brecha[3], qmat[2], R$int_brecha[4]))

dc$ly <- logit(dc$y)
part <- sapply(1:20, function(k) {
  set.seed(100 + k); u <- runif(nrow(dc)) < 0.5
  sapply(list(u, !u), function(ix)
    coef(lm(as.formula(paste("ly ~", f_s11, "+ sexo")), data = dc[ix, ]))["sexoHombre"])
})
R$particiones <- range(part)
reg(sprintf("Sexo en 20 particiones aleatorias (40 mitades): de %.3f a %.3f", min(part), max(part)))

R$mat_banda <- sapply(levels(d$banda), function(b) {
  x <- d[d$banda == b, ]; mean(x$MAT_S11[x$sexo == "Hombre"]) - mean(x$MAT_S11[x$sexo == "Mujer"])
})
reg("Diferencia media de MAT_S11 (hombre - mujer) por banda: ",
    paste(round(R$mat_banda, 2), collapse = ", "))

# parte de techo
g0 <- glm(techo ~ sexo, family = binomial, data = d)
g1 <- glm(as.formula(paste("techo ~", f_s11, "+ sexo")), family = binomial, data = d)
or <- function(g) { b <- coef(summary(g))["sexoHombre", ]
  c(or = exp(b[1]), li = exp(b[1] - 1.96 * b[2]), ls = exp(b[1] + 1.96 * b[2]), p = b[4]) }
R$techo_or0 <- or(g0); R$techo_or1 <- or(g1)
reg(sprintf("Techo OR hombre/mujer sin ajustar %.2f; ajustado por S11 %.2f [%.2f, %.2f] p=%.1e",
            R$techo_or0[1], R$techo_or1[1], R$techo_or1[2], R$techo_or1[3], R$techo_or1[4]))

writeLines(c(
  sprintf("Descubrimiento (LOGITNO, $n=%s$) & %s & [%s; %s] & %s \\\\",
          fmt(R$nD, 0), fmt(R$sexo_D[1], 3), fmt(R$sexo_D[3], 3), fmt(R$sexo_D[4], 3), fmtp(R$sexo_D[5])),
  sprintf("Confirmación (LOGITNO, $n=%s$) & %s & [%s; %s] & %s \\\\",
          fmt(R$nC, 0), fmt(R$sexo_C[1], 3), fmt(R$sexo_C[3], 3), fmt(R$sexo_C[4], 3), fmtp(R$sexo_C[5])),
  "\\midrule",
  sprintf("Confirmación, familia %s & %s & [%s; %s] & %s \\\\", rownames(fam_sexo)[-1],
          fmt(fam_sexo[-1, 1], 3), fmt(fam_sexo[-1, 3], 3), fmt(fam_sexo[-1, 4], 3),
          fmtp(fam_sexo[-1, 5]))),
  file.path(raiz, "tablas", "sexo_replica.tex"))

writeLines(c(sprintf("%s & %s & %s & %s & %s \\\\", rownames(arb), fmt(arb[, "n"], 0),
                     fmt(arb[, "mujer"], 1), fmt(arb[, "hombre"], 1), fmt(arb[, "dif"], 1))),
           file.path(raiz, "tablas", "arbitro.tex"))

# aporte de cada variable
dD$ly <- logit(dD$y)
base <- lm(as.formula(paste("ly ~", f_s11)), data = dD)
r2b <- summary(base)$r.squared
cand <- c("universidad", "sexo", "programa", "EDU_MOTHER", "SEL_IHE", "REVENUE",
          "estrato", "SISBEN", "SEL", "SCHOOL_NAT", "JOB", "INTERNET", "COMPUTER",
          "CAR", "MOBILE")
dr2 <- t(sapply(cand, function(v) {
  m <- update(base, as.formula(paste(". ~ . +", v)))
  gl <- length(coef(m)) - length(coef(base))
  c(dr2 = summary(m)$r.squared - r2b, gl = gl,
    por_gl = (summary(m)$r.squared - r2b) / gl,
    p = anova(base, m)$`Pr(>F)`[2])
}))
dr2 <- dr2[order(-dr2[, "dr2"]), ]
dC$ly <- logit(dC$y)
baseC <- lm(as.formula(paste("ly ~", f_s11)), data = dC)
dr2C <- sapply(rownames(dr2), function(v)
  summary(update(baseC, as.formula(paste(". ~ . +", v))))$r.squared - summary(baseC)$r.squared)
R$r2_baseC <- summary(baseC)$r.squared
R$r2_base <- r2b; R$dr2 <- dr2; R$dr2C <- dr2C
reg("Delta R2 en confirmación: ", paste(names(dr2C), round(dr2C, 4), collapse = "; "))
reg(sprintf("R2 base (logit, descubrimiento) = %.4f", r2b)); print(signif(dr2, 3))
nom_var <- c(universidad = "Universidad", sexo = "Sexo", programa = "Programa académico",
             EDU_MOTHER = "Educación de la madre", SEL_IHE = "Nivel socioeconómico de la IES",
             REVENUE = "Ingresos del hogar", estrato = "Estrato", SISBEN = "SISBEN",
             SEL = "Nivel socioeconómico", SCHOOL_NAT = "Colegio oficial/privado",
             JOB = "Trabaja", INTERNET = "Internet en casa", COMPUTER = "Computador",
             CAR = "Automóvil", MOBILE = "Teléfono móvil")
writeLines(sprintf("%s & %s & %d & %s & %s \\\\", nom_var[rownames(dr2)], fmt(dr2[, 1], 4),
                   as.integer(dr2[, 2]), fmt(dr2[, 3], 5), fmt(dr2C, 4)),
           file.path(raiz, "tablas", "delta_r2.tex"))

# dispersion
sd_implicita <- function(m, fam, nd) {
  pr <- predictAll(m, newdata = nd, data = m$datos_ajuste, output = "matrix")
  mu0 <- pr[1, "mu"]
  dens <- get(paste0("d", fam))
  sapply(1:nrow(nd), function(i) {
    a <- list(mu = mu0)
    if ("sigma" %in% colnames(pr)) a$sigma <- pr[i, "sigma"]
    if ("nu" %in% colnames(pr)) a$nu <- pr[i, "nu"]
    f <- function(y) do.call(dens, c(list(x = y), a))
    m1 <- integrate(function(y) y * f(y), 0, 1, subdivisions = 2000L)$value
    m2 <- integrate(function(y) y^2 * f(y), 0, 1, subdivisions = 2000L)$value
    sqrt(m2 - m1^2)
  })
}
disp <- function(var, niveles, nom) {
  datos <- get(nom)
  nd <- as.data.frame(t(sapply(datos[, S11], median)))[rep(1, length(niveles)), ]
  nd[[var]] <- factor(niveles, levels = levels(datos[[var]]))
  t(sapply(c("LOGITNO", "BER2", "BER", "BE", "SIMPLEX"), function(f) {
    fm <- as.formula(paste("y ~", f_s11, "+", var))
    m0 <- ajusta(f, fm, datos = nom)
    m1 <- ajusta(f, fm, fsig = as.formula(paste("~", var)), datos = nom)
    m1$datos_ajuste <- datos
    lrt <- deviance(m0) - deviance(m1); gl <- m1$df.fit - m0$df.fit
    s <- sd_implicita(m1, f, nd)
    c(aic = AIC(m1), lrt = lrt, p = pchisq(lrt, gl, lower.tail = FALSE),
      razon = s[2] / s[1])
  }))
}
disp_sexo <- disp("sexo", c("Mujer", "Hombre"), "dc")
disp_estr <- disp("estrato", c("1", "6"), "dc")
R$disp_sexo <- disp_sexo; R$disp_estr <- disp_estr
reg("Dispersión por sexo (razón DE implícita hombre/mujer):"); print(signif(disp_sexo, 4))
reg("Dispersión por estrato (razón DE implícita estrato 6 / estrato 1):"); print(signif(disp_estr, 4))

iqr_r <- function(x, g, a, b) IQR(x[g == b]) / IQR(x[g == a])
arb_disp <- t(sapply(levels(dc$banda), function(b) {
  x <- dc[dc$banda == b, ]
  c(iqr_mujer = IQR(x$QR_PRO[x$sexo == "Mujer"]),
    iqr_hombre = IQR(x$QR_PRO[x$sexo == "Hombre"]),
    razon_sexo = iqr_r(x$QR_PRO, x$sexo, "Mujer", "Hombre"),
    razon_estr = iqr_r(x$QR_PRO, x$estrato, "1", "6"),
    iqr_total = IQR(x$QR_PRO),
    razon_sexo_logit = iqr_r(qlogis(x$y), x$sexo, "Mujer", "Hombre"),
    razon_estr_logit = iqr_r(qlogis(x$y), x$estrato, "1", "6"),
    iqr_total_logit = IQR(qlogis(x$y)))
}))
R$arb_disp <- arb_disp
reg("Árbitro de dispersión (IQR por banda, parte continua):"); print(round(arb_disp, 2))

writeLines(c(
  sprintf("%s & %s & %s & %s & %s & %s \\\\", rownames(disp_sexo),
          fmt(disp_sexo[, "aic"], 1), fmtp(disp_sexo[, "p"]), fmt(disp_sexo[, "razon"], 3),
          fmtp(disp_estr[, "p"]), fmt(disp_estr[, "razon"], 3))),
  file.path(raiz, "tablas", "dispersion.tex"))

# comparacion predictiva fuera de muestra
gh <- function(n = 30) {
  i <- 1:(n - 1); J <- matrix(0, n, n)
  J[cbind(i, i + 1)] <- J[cbind(i + 1, i)] <- sqrt(i / 2)
  e <- eigen(J, symmetric = TRUE)
  list(x = e$values, w = sqrt(pi) * e$vectors[1, ]^2)
}
GH <- gh()
media_logitno <- function(mu, sigma)
  sapply(seq_along(mu), function(i)
    sum(GH$w * plogis(qlogis(mu[i]) + sigma[i] * sqrt(2) * GH$x)) / sqrt(pi))

set.seed(2025)
fold <- sample(rep(1:10, length.out = nrow(d)))
f_techo <- as.formula(paste("techo ~", f_s11, "+ sexo"))
cv <- t(sapply(1:10, function(i) {
  tr <- d[fold != i, ]; te <- d[fold == i, ]
  p_mco <- predict(lm(form, data = tr), newdata = te)
  p_rf <- predict(ranger(form, data = tr, num.trees = 400, max.depth = 5,
                         seed = 2025 + i), data = te)$predictions
  p_rfs <- predict(ranger(update(form, . ~ . + sexo), data = tr, num.trees = 400,
                          max.depth = 5, seed = 2025 + i), data = te)$predictions
  p_mcos <- predict(lm(update(form, . ~ . + sexo), data = tr), newdata = te)
  gt0 <- glm(update(f_techo, . ~ . - sexo), family = binomial, data = tr)
  pt0 <- predict(gt0, newdata = te, type = "response")
  mc0 <- gamlss(f_mu, family = LOGITNO(), data = tr[tr$techo == 0, ], control = ctrl)
  pa0 <- predictAll(mc0, newdata = te[, S11], data = tr[tr$techo == 0, ])
  p_2p0 <- 100 * (pt0 + (1 - pt0) * media_logitno(pa0$mu, pa0$sigma))
  gt <- glm(f_techo, family = binomial, data = tr)
  pt <- predict(gt, newdata = te, type = "response")
  trc <- tr[tr$techo == 0, ]
  mc <- gamlss(f_sexo, family = LOGITNO(), data = trc, control = ctrl)
  pa <- predictAll(mc, newdata = te[, c(S11, "sexo")], data = trc)
  ec <- media_logitno(pa$mu, pa$sigma)
  p_2p <- 100 * (pt + (1 - pt) * ec)
  y <- te$QR_PRO
  c(mco_rmse = rmse(y, p_mco), mco_mae = mean(abs(y - p_mco)),
    mco_fuera = 100 * mean(p_mco > 100 | p_mco < 0),
    rf_rmse = rmse(y, p_rf), rf_mae = mean(abs(y - p_rf)),
    mcos_rmse = rmse(y, p_mcos), mcos_mae = mean(abs(y - p_mcos)),
    mcos_fuera = 100 * mean(p_mcos > 100 | p_mcos < 0),
    rfs_rmse = rmse(y, p_rfs), rfs_mae = mean(abs(y - p_rfs)),
    dp0_rmse = rmse(y, p_2p0), dp0_mae = mean(abs(y - p_2p0)),
    dp_rmse = rmse(y, p_2p), dp_mae = mean(abs(y - p_2p)),
    dp_fuera = 100 * mean(p_2p > 100 | p_2p < 0),
    cobertura = mean((y <= 100 * qLOGITNO(.95, pa$mu, pa$sigma))[te$techo == 0]))
}))
R$cv <- colMeans(cv)
reg("CV 10 pliegues:"); print(round(R$cv, 3))

R$aic_final <- AIC(mT); R$aic_sin_sexo <- AIC(fits$LOGITNO)
R$coef_final <- tabla_mu(mT)[, 1:2]
R$sigma_final <- exp(coef(mT, "sigma"))
R$coef_techo <- coef(summary(g1))
reg("Modelo final LOGITNO (parte continua):"); print(round(R$coef_final, 4))
reg(sprintf("sigma = %.4f; AIC con sexo %.1f vs sin sexo %.1f", R$sigma_final,
            R$aic_final, R$aic_sin_sexo))
b <- R$coef_final; ct <- R$coef_techo
nomc <- c("(Intercept)" = "Intercepto", MAT_S11 = "Matemáticas (S11)",
          CR_S11 = "Lectura crítica (S11)", CC_S11 = "Sociales y ciudadanas (S11)",
          BIO_S11 = "Biología (S11)", ENG_S11 = "Inglés (S11)", sexoHombre = "Sexo: hombre")
writeLines(sprintf("%s & %s & %s & %s & %s \\\\", nomc[rownames(b)],
                   fmt(b[, 1], 4), fmt(b[, 2], 4), fmt(ct[rownames(b), 1], 4),
                   fmt(ct[rownames(b), 2], 4)),
           file.path(raiz, "tablas", "modelo_final.tex"))

# diagnostico y sensibilidad del modelo final
ml <- lm(as.formula(paste("ly ~", f_s11, "+ sexo")), data = dc)
X <- model.matrix(ml)[, -1]
R$vif <- sapply(colnames(X), function(v) 1 / (1 - summary(lm(X[, v] ~ X[, colnames(X) != v]))$r.squared))
R$cook_max <- max(cooks.distance(ml))
curt <- function(r) mean((r - mean(r))^4) / var(r)^2
R$curtosis_final <- curt(resid(mT))
reg(sprintf("VIF máximo %.2f; Cook máx %.4f; curtosis residuos cuantílicos %.2f",
            max(R$vif), R$cook_max, R$curtosis_final))

gen.Family("TF", "logit"); gen.Family("JSU", "logit")
f_pb <- as.formula(paste("y ~", paste0("pb(", S11, ")", collapse = " + "), "+ sexo"))
sens_mod <- list(
  "LOGITNO (modelo final)" = mT,
  "LOGITNO, $\\sigma \\sim$ Saber 11 + sexo" = ajusta("LOGITNO", f_sexo,
                     fsig = as.formula(paste("~", f_s11, "+ sexo")), datos = "dc"),
  "LOGITNO, Saber 11 suavizado con \\texttt{pb()}" = ajusta("LOGITNO", f_pb, datos = "dc"),
  "logit-$t$ (\\texttt{gen.Family(\"TF\", \"logit\")})" = ajusta("logitTF", f_sexo, datos = "dc"),
  "logit-JSU (\\texttt{gen.Family(\"JSU\", \"logit\")})" = ajusta("logitJSU", f_sexo, datos = "dc"))
n_c <- nrow(dc)
sens <- t(sapply(names(sens_mod), function(k) {
  m <- sens_mod[[k]]
  cb <- if (k == "LOGITNO (modelo final)") coef_mu(m, "sexoHombre") else
    tryCatch(coef_mu_v(m, "sexoHombre"), error = function(e) coef_mu(m, "sexoHombre"))
  c(b = unname(cb[1]), se = unname(cb[2]), aic = AIC(m), bic = GAIC(m, k = log(n_c)),
    curt = curt(resid(m)))
}))
R$sens <- sens
reg("Sensibilidad del coeficiente de sexo:"); print(round(sens, 4))
writeLines(sprintf("%s & %s & %s & %s & %s & %s \\\\", rownames(sens), fmt(sens[, "b"], 3),
                   fmt(sens[, "se"], 3), fmt(sens[, "aic"] - sens[1, "aic"], 1),
                   fmt(sens[, "bic"] - sens[1, "bic"], 1), fmt(sens[, "curt"], 2)),
           file.path(raiz, "tablas", "sensibilidad.tex"))

aic_2p <- AIC(g1) + AIC(mT)
f_sexo_all <- as.formula(paste("y ~", f_s11, "+ sexo"))
beinf <- tryCatch(do.call("gamlss", list(formula = f_sexo_all, sigma.formula = ~1,
                  nu.formula = as.formula(paste("~", f_s11, "+ sexo")),
                  family = BEINF1(), data = as.name("d"), control = ctrl)), error = function(e) NULL)
R$aic_2p <- aic_2p; R$aic_beinf1 <- if (is.null(beinf)) NA else AIC(beinf)
reg(sprintf("AIC dos partes (logística + LOGITNO) = %.1f; BEINF1 = %.1f", aic_2p, R$aic_beinf1))

pdf(file.path(raiz, "figs", "wormplots.pdf"), width = 9, height = 6.4)
par(mfrow = c(2, 2), mar = c(4.2, 4.2, 2.2, 1), cex.main = 1)
for (k in 1:3) {
  f <- c("LOGITNO", "BER2", "BE")[k]
  wp(resid = resid(fits[[f]]), ylim.all = 2)
  title(main = paste0("(", letters[k], ") ", f, " (sólo Saber 11)"))
}
wp(resid = resid(mT), ylim.all = 2)
title(main = "(d) Modelo final: LOGITNO con sexo")
dev.off()

saveRDS(R, file.path(raiz, "resultados.rds"))
save.image(file.path(raiz, "espacio_trabajo.RData"))

# figuras
pdf(file.path(raiz, "figs", "respuesta_mco.pdf"), width = 9, height = 3.6)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2, 1), las = 1, cex.axis = .9)
h <- hist(d$QR_PRO, breaks = seq(0, 100, 2), plot = FALSE)
plot(h, col = gris2, border = "white", main = "(a) Distribución de QR_PRO",
     xlab = "QR_PRO (Saber Pro)", ylab = "Frecuencia")
rect(98, 0, 100, sum(d$QR_PRO == 100), col = col_h, border = "white")
text(97, sum(d$QR_PRO == 100), sprintf("%s%% en 100", fmt(R$pct100, 1)),
     pos = 2, cex = .8, col = "#191919")
set.seed(3); s <- sample(nrow(d), min(4000, nrow(d)))
plot(yh[s], resid(mco)[s], pch = 16, cex = .35, col = adjustcolor(gris, .35),
     xlab = "Valor ajustado (MCO)", ylab = "Residual", main = "(b) Residuales del modelo lineal")
abline(h = 0, col = "#191919", lwd = 1)
abline(v = 100, lty = 2, col = col_h, lwd = 2)
text(100, max(resid(mco)), "ajustado > 100", pos = 2, cex = .8, col = "#191919")
dev.off()

gr <- seq(quantile(dc$S11, .02), quantile(dc$S11, .98), length.out = 60)
ajuste_s11 <- function(s) {
  sapply(S11, function(v) s * mean(dc[[v]]) / mean(dc$S11))
}
nd <- as.data.frame(ajuste_s11(gr)); nd <- rbind(nd, nd)
nd$sexo <- factor(rep(c("Mujer", "Hombre"), each = length(gr)), levels = levels(d$sexo))
mu_g <- predict(mT, newdata = nd, what = "mu", type = "response", data = dc)
med_b <- t(sapply(levels(dc$banda), function(b) {
  x <- dc[dc$banda == b, ]
  c(s = median(x$S11), m = median(x$QR_PRO[x$sexo == "Mujer"]),
    h = median(x$QR_PRO[x$sexo == "Hombre"]))
}))
pdf(file.path(raiz, "figs", "brecha_sexo.pdf"), width = 9, height = 3.8)
par(mfrow = c(1, 2), mar = c(4.2, 4.4, 2, 1), las = 1, cex.axis = .9)
i1 <- 1:length(gr); i2 <- i1 + length(gr)
plot(gr, 100 * mu_g[i1], type = "l", lwd = 2, col = col_m, ylim = c(30, 100),
     xlab = "Promedio Saber 11", ylab = "QR_PRO (mediana)", main = "(a) Escala de puntos")
lines(gr, 100 * mu_g[i2], lwd = 2, col = col_h)
points(med_b[, "s"], med_b[, "m"], pch = 21, bg = col_m, col = "white", cex = 1.4)
points(med_b[, "s"], med_b[, "h"], pch = 22, bg = col_h, col = "white", cex = 1.4)
legend("bottomright", c("Mujeres (modelo)", "Hombres (modelo)", "Mujeres (mediana observada)",
                        "Hombres (mediana observada)"),
       lwd = c(2, 2, NA, NA), pch = c(NA, NA, 21, 22), col = c(col_m, col_h, "white", "white"),
       pt.bg = c(NA, NA, col_m, col_h), pt.cex = 1.4, bty = "n", cex = .75)
bl <- qlogis(mu_g[i2]) - qlogis(mu_g[i1]); bp_ <- 100 * (mu_g[i2] - mu_g[i1])
arb_l <- arb[, "dif_logit"]; arb_p <- arb[, "dif"]
plot(gr, 100 * bl / bl[1], type = "l", lwd = 2, col = "#191919", ylim = c(0, 140),
     xlab = "Promedio Saber 11", ylab = "Brecha (% de la del perfil más bajo)",
     main = "(b) Escala logit frente a puntos")
lines(gr, 100 * bp_ / bp_[1], lwd = 2, lty = 2, col = gris)
points(med_b[, "s"], 100 * arb_l / arb_l[1], pch = 19, col = "#191919")
points(med_b[, "s"], 100 * arb_p / arb_p[1], pch = 1, col = gris, lwd = 1.5)
abline(h = 100, col = gris2, lty = 3)
legend("bottomleft", c("Logit (modelo)", "Puntos (modelo)", "Logit (medianas)", "Puntos (medianas)"),
       lwd = c(2, 2, NA, NA), lty = c(1, 2, NA, NA), pch = c(NA, NA, 19, 1),
       col = c("#191919", gris, "#191919", gris), bty = "n", cex = .75)
dev.off()

pdf(file.path(raiz, "figs", "dispersion.pdf"), width = 9, height = 3.6)
par(mfrow = c(1, 2), mar = c(4.2, 7.6, 2, 1), las = 1, cex.axis = .85)
dib <- function(r, arb, titulo, xlab) {
  ord <- c(rev(rownames(r)))
  rng <- range(c(r[, "razon"], arb, 1)) + c(-.05, .05)
  k <- length(ord)
  plot(r[ord, "razon"], seq_len(k), xlim = rng, ylim = c(.5, k + 1.5), yaxt = "n",
       pch = 19, cex = 1.3, col = ifelse(r[ord, "p"] < 0.05, "#191919", gris2),
       xlab = xlab, ylab = "", main = titulo)
  axis(2, at = c(seq_len(k), k + 1), labels = c(ord, "Sin modelo (logit)"))
  abline(v = 1, col = gris, lty = 3)
  abline(h = k + .5, col = gris2)
  points(arb, rep(k + 1, length(arb)), pch = 21, bg = adjustcolor(col_m, .5),
         col = "white", cex = 1.2)
  points(median(arb), k + 1, pch = 23, bg = col_m, col = "white", cex = 1.7)
}
dib(disp_sexo, arb_disp[, "razon_sexo_logit"], "(a) Sexo",
    "Razón de DE hombre / mujer")
dib(disp_estr, arb_disp[, "razon_estr_logit"], "(b) Estrato",
    "Razón de DE estrato 6 / estrato 1")
dev.off()

saveRDS(R, file.path(raiz, "resultados.rds"))
reg("Listo.")
