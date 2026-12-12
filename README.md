# Articulo_regresion

Trabajo de aplicacion de Analisis de Regresion, UNAL Medellin, 2026-2S.

Articulo base: Delahoz-Dominguez, E., Zuluaga-Ortiz, R. y Garcia-Yerena, C. (2025). Evaluacion predictiva de las habilidades en razonamiento cuantitativo en ingenieria. magis, Revista Internacional de Investigacion en Educacion, 18, 1-16. https://doi.org/10.11144/Javeriana.m18.ehrc

Datos: Delahoz-Dominguez, E., Zuluaga, R. y Fontalvo-Herrera, T. (2020). Dataset of academic performance evolution for engineering students. Data in Brief, 30, 105537. https://doi.org/10.17632/83tcx8psxv.1

## Archivos

- datos.xlsx: base de datos, 12411 estudiantes y 44 variables.
- analisis.R: script principal, genera las cifras, tablas y figuras del articulo.
- anal_descrip.R: analisis descriptivo.
- mod_lin.R: replica del random forest y modelo lineal.

## Como correrlo

Desde la carpeta del repositorio:

    source("analisis.R")

Crea las carpetas figs y tablas y el archivo resultados.txt. Tarda unos 15 minutos.

Version de R: 4.3.3, con gamlss, ZeroOneDists, ranger, lmtest y readxl.

## Variables

- QR_PRO: razonamiento cuantitativo Saber Pro (respuesta, 1 a 100)
- MAT_S11: matematicas Saber 11
- CR_S11: lectura critica Saber 11
- CC_S11: sociales y ciudadanas Saber 11
- BIO_S11: biologia Saber 11
- ENG_S11: ingles Saber 11
- GENDER: sexo (F/M)
