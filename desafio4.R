# =============================================================================
# Desafío 4 - Pieza 3 de la maqueta: riesgo de una cartera regional con datos crudos
# Nombre: ____________________   RUT: 21651131-K
# Uso: Rscript desafio4.R   (en la carpeta con los 7 archivos de datos y SU cartera.csv)
# Salidas: riesgo.csv (31 filas), calidad_datos.csv (9 filas) y backtest.csv
# No usa setwd() ni rutas de mi computador: lee y escribe en la carpeta actual.
# =============================================================================
suppressPackageStartupMessages(library(data.table))
par  <- read.csv("parametros_riesgo.csv", colClasses = c(inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))     # sus 20 filas de carteras_D4.csv
cart <- as.data.table(cart)

alfa <- par$alfa; v <- par$ventana; inicio <- as.IDate(par$inicio)
lam  <- par$lambda; ga <- par$garch_alfa; gb <- par$garch_beta
z    <- qnorm(alfa)

# Decisión de interpretación (ver memo): un emisor de salidas_de_bolsa que NO tiene ninguna fila de
# precios en los archivos, ¿entrega su retorno_final al índice? TRUE = sí (lectura literal de la regla 4).
RF_SIN_PRECIOS <- TRUE

# Parseo rápido de fechas: se parsean solo los valores distintos (unos 4.000, no 17 millones)
pf <- function(x, fmt) { u <- unique(x); as.IDate(u, format = fmt)[match(x, u)] }

# ------------------------------------------------------------------ 1. LEER
mae <- fread("maestro_emisores.csv", colClasses = "character")
mae[, `:=`(desde = pf(desde, "%Y-%m-%d"), hasta = pf(hasta, "%Y-%m-%d"))]

scl <- fread("precios_SCL.csv", sep = ";", dec = ",", select = c("fecha", "ticker", "cierre", "version"),
             colClasses = list(character = c("fecha", "ticker")))
nyc <- fread("precios_NYC.csv", select = c("date", "ticker", "close", "version"),
             colClasses = list(character = c("date", "ticker")))
setnames(nyc, c("date", "close"), c("fecha", "cierre"))
scl[, fecha := pf(fecha, "%d/%m/%Y")]
nyc[, fecha := pf(fecha, "%Y-%m-%d")]
FILAS_SCL <- nrow(scl); FILAS_NYC <- nrow(nyc)

# Días hábiles del fondo: todas las fechas que aparecen en alguno de los dos archivos (crudos)
dias <- sort(unique(c(scl$fecha, nyc$fecha))); dias <- dias[!is.na(dias)]
DIAS_FONDO <- length(dias)

tc <- fread("tipo_cambio.csv", sep = ";", dec = ",", colClasses = list(character = "fecha"))
setnames(tc, 2, "X"); tc[, fecha := pf(fecha, "%d-%m-%Y")]
setorder(tc, fecha); tc <- tc[!duplicated(fecha, fromLast = TRUE)]; setkey(tc, fecha)

ev <- fread("eventos_corporativos.csv", colClasses = "character")
ev[, `:=`(fecha = pf(fecha, "%Y-%m-%d"), valor = as.numeric(sub(",", ".", valor)), tipo = toupper(trimws(tipo)))]

sal <- fread("salidas_de_bolsa.csv", sep = ";", dec = ",", colClasses = list(character = c("id", "ultimo_dia", "evento")))
sal[, ultimo_dia := pf(ultimo_dia, "%Y-%m-%d")]

# ------------------------------------------------------------------ 2. LIMPIAR
# 2a. Filas corregidas: por par fecha-ticker vale la versión más alta (no la última fila del archivo)
dedup <- function(p) {
  setorderv(p, c("ticker", "fecha", "version"), c(1L, 1L, -1L))
  p[!duplicated(p, by = c("ticker", "fecha"))]
}
n0 <- nrow(scl) + nrow(nyc)
scl <- dedup(scl); nyc <- dedup(nyc)
PARES_DUPLICADOS <- n0 - nrow(scl) - nrow(nyc)

# 2b. Ticker -> id según vigencia (desde <= fecha <= hasta); solo emisores de la bolsa del archivo
asig <- function(p, es_scl) {
  r <- mae[p, .(id = x.id, bolsa = x.bolsa, fecha = i.fecha, cierre = i.cierre),
           on = .(ticker, desde <= fecha, hasta >= fecha), nomatch = NULL]
  r <- r[bolsa == names(which.max(table(r$bolsa)))]
  r[, `:=`(bolsa = NULL, scl = es_scl)]
  r
}
pa <- rbind(asig(scl, TRUE), asig(nyc, FALSE)); rm(scl, nyc); invisible(gc())
pa <- pa[!duplicated(pa, by = c("id", "fecha"))]
ids_con_precio <- unique(pa$id)

# 2c. Salidas de bolsa: las filas posteriores a ultimo_dia no cuentan
pa[sal, ult := i.ultimo_dia, on = "id"]
FILAS_POST_SALIDA <- pa[!is.na(ult) & fecha > ult, .N]
pa <- pa[is.na(ult) | fecha <= ult]; pa[, ult := NULL]

# ------------------------------------------------------------------ 3. CRUZAR
# 3a. Tipo de cambio: último valor disponible (para cada día del fondo)
DIAS_FONDO_SIN_TC <- sum(!dias %in% tc$fecha)
tcd <- tc[data.table(fecha = dias), on = "fecha", roll = Inf]
tcd[, X := nafill(X, type = "nocb")]
pa[tcd, Xv := i.X, on = "fecha"]
pa[, X := fifelse(scl, Xv, 1)]; pa[, `:=`(Xv = NULL, scl = NULL)]

# 3b. Splits y dividendos por ticker vigente en la fecha del evento
e2 <- mae[ev, .(id = x.id, fecha = i.fecha, tipo = i.tipo, valor = i.valor),
          on = .(ticker, desde <= fecha, hasta >= fecha), nomatch = NULL]
SPLITS_CARTERA      <- e2[tipo == "SPLIT"     & id %in% cart$id, .N]
DIVIDENDOS_CARTERA  <- e2[tipo == "DIVIDENDO" & id %in% cart$id, .N]
ek <- e2[, .(k = prod(c(1, valor[tipo == "SPLIT"])), D = sum(valor[tipo == "DIVIDENDO"])), by = .(id, fecha)]
pa[ek, `:=`(k = i.k, D = i.D), on = c("id", "fecha")]
pa[is.na(k), `:=`(k = 1, D = 0)]

# 3c. Retorno total en USD entre filas consecutivas del emisor: ((P k + D)/X) / (P'/X') - 1
setorderv(pa, c("id", "fecha"))
pa[, r := ((cierre * k + D) / X) / shift(cierre / X) - 1, by = id]
R <- pa[!is.na(r), .(id, fecha, r)]
# (para verificar a mano: GUARDAR_PA <- TRUE; source('desafio4.R') deja la tabla pa en memoria)
if (!exists("GUARDAR_PA") || !isTRUE(GUARDAR_PA)) { rm(pa); invisible(gc()) }

# 3d. Retorno final de las salidas: primer día hábil del fondo posterior a ultimo_dia; después, caja (0)
sal[, fday := dias[findInterval(as.integer(ultimo_dia), as.integer(dias)) + 1L]]
rx <- sal[!is.na(fday), .(id, fecha = fday, r = retorno_final)]
if (!RF_SIN_PRECIOS) rx <- rx[id %in% ids_con_precio]
R <- rbind(R, rx)

# 3e. Cartera (pesos fijos), días >= inicio; índice de mercado = promedio simple de TODOS los emisores
Rc <- R[id %in% cart$id]; Rc[cart, w := i.peso, on = "id"]
S <- data.table(fecha = dias[dias >= inicio])
S[Rc[, .(rp = sum(w * r)), by = fecha], rp := i.rp, on = "fecha"]
S[R[fecha >= inicio, .(rmk = mean(r)), by = fecha], rmk := i.rmk, on = "fecha"]
S[is.na(rp), rp := 0]; S[is.na(rmk), rmk := 0]
n <- nrow(S); r <- S$rp; L <- -r; rmk <- S$rmk

# ------------------------------------------------------------------ 4. RIESGO
q7 <- function(x, p) quantile(x, p, type = 7, names = FALSE)

# 4a. Toda la muestra
VAR_HIST   <- q7(L, alfa)
ES_HIST    <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- -mean(r) + sd(r) * z
ES_NORMAL  <- -mean(r) + sd(r) * dnorm(z) / (1 - alfa)

# 4b. Backtest: día t = v+1..n con las v pérdidas anteriores (el día t no entra en su ventana)
idx <- (v + 1):n
var_h <- es_h <- var_n <- rep(NA_real_, n)
for (t in idx) {
  w <- L[(t - v):(t - 1)]
  q <- q7(w, alfa)
  var_h[t] <- q; es_h[t] <- mean(w[w >= q]); var_n[t] <- mean(w) + sd(w) * z
}

# 4c. RiskMetrics y GARCH(1,1) con parámetros dados (sig2[n+1] = día siguiente)
sig2 <- g2 <- rep(NA_real_, n + 1)
sig2[v + 1] <- g2[v + 1] <- var(r[1:v])
omega <- (1 - ga - gb) * sig2[v + 1]
for (t in (v + 2):(n + 1)) {
  sig2[t] <- lam * sig2[t - 1] + (1 - lam) * r[t - 1]^2
  g2[t]   <- omega + ga * r[t - 1]^2 + gb * g2[t - 1]
}
var_rm <- z * sqrt(sig2[1:n]); var_g <- z * sqrt(g2[1:n])

# 4d. FHS: pérdidas estandarizadas con la sigma de RiskMetrics; VaR desde t = 2v+1
e <- L / sqrt(sig2[1:n])
idxf <- (2 * v + 1):n
var_f <- rep(NA_real_, n)
for (t in idxf) var_f[t] <- sqrt(sig2[t]) * q7(e[(t - v):(t - 1)], alfa)

# 4e. Siguiente día (n+1)
VAR_RM_SIGUIENTE    <- z * sqrt(sig2[n + 1])
VAR_GARCH_SIGUIENTE <- z * sqrt(g2[n + 1])
VAR_FHS_SIGUIENTE   <- sqrt(sig2[n + 1]) * q7(e[(n - v + 1):n], alfa)

# 4f. Incumplimientos, Kupiec y Christoffersen
inc <- function(vr, ix) as.integer(L[ix] > vr[ix])
I_h <- inc(var_h, idx); I_n <- inc(var_n, idx); I_rm <- inc(var_rm, idx)
I_g <- inc(var_g, idx); I_f <- inc(var_f, idxf)
p0 <- 1 - alfa
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))
kupiec <- function(I) {
  T <- length(I); N <- sum(I); ph <- N / T
  -2 * (xlogy(T - N, 1 - p0) + xlogy(N, p0) - xlogy(T - N, 1 - ph) - xlogy(N, ph))
}
christ_ind <- function(I) {
  a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
  p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
  pp  <- (n01 + n11) / (n00 + n01 + n10 + n11)
  ll0 <- xlogy(n00 + n10, 1 - pp) + xlogy(n01 + n11, pp)
  ll1 <- xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)
  -2 * (ll0 - ll1)
}
pv <- function(lr, df) pchisq(lr, df, lower.tail = FALSE)
K_h <- kupiec(I_h); C_h <- christ_ind(I_h); K_rm <- kupiec(I_rm); C_rm <- christ_ind(I_rm)
K_g <- kupiec(I_g); C_g <- christ_ind(I_g); K_f <- kupiec(I_f)

# 4g. Z2 de Acerbi-Szekely sobre el backtest histórico (T = días del backtest)
T_bt   <- length(idx)
ES_BT_Z2 <- sum(L[idx] * I_h / es_h[idx]) / (T_bt * (1 - alfa)) - 1

# 4h. Contra el mercado (en la muestra)
RET_ACUM_MERCADO <- prod(1 + rmk) - 1
BETA_MERCADO     <- cov(r, rmk) / var(rmk)
VAR_HIST_ACTIVO  <- q7(rmk - r, alfa)

# ------------------------------------------------------------------ 5. ESCRIBIR
m <- c(VAR_HIST = VAR_HIST, ES_HIST = ES_HIST, VAR_NORMAL = VAR_NORMAL, ES_NORMAL = ES_NORMAL,
       VAR_RM_SIGUIENTE = VAR_RM_SIGUIENTE, VAR_GARCH_SIGUIENTE = VAR_GARCH_SIGUIENTE,
       VAR_FHS_SIGUIENTE = VAR_FHS_SIGUIENTE, N_DIAS = n, RET_ACUM = prod(1 + r) - 1,
       BT_N_OBS = length(idx), BT_INCUMPL_HIST = sum(I_h), BT_INCUMPL_NORMAL = sum(I_n),
       BT_INCUMPL_RM = sum(I_rm), BT_INCUMPL_GARCH = sum(I_g),
       KUPIEC_LR = K_h, KUPIEC_PVALOR = pv(K_h, 1),
       CHRIST_LR_IND = C_h, CHRIST_PVALOR_IND = pv(C_h, 1),
       CHRIST_LR_CC = K_h + C_h, CHRIST_PVALOR_CC = pv(K_h + C_h, 2),
       KUPIEC_PVALOR_RM = pv(K_rm, 1), CHRIST_PVALOR_CC_RM = pv(K_rm + C_rm, 2),
       KUPIEC_PVALOR_GARCH = pv(K_g, 1), CHRIST_PVALOR_CC_GARCH = pv(K_g + C_g, 2),
       BT_N_OBS_FHS = length(idxf), BT_INCUMPL_FHS = sum(I_f), KUPIEC_PVALOR_FHS = pv(K_f, 1),
       ES_BT_Z2 = ES_BT_Z2, RET_ACUM_MERCADO = RET_ACUM_MERCADO, BETA_MERCADO = BETA_MERCADO,
       VAR_HIST_ACTIVO = VAR_HIST_ACTIVO)
fwrite(data.table(metrica = names(m), valor = unname(m)), "riesgo.csv")

q <- c(FILAS_SCL = FILAS_SCL, FILAS_NYC = FILAS_NYC, DIAS_FONDO = DIAS_FONDO, PARES_DUPLICADOS = PARES_DUPLICADOS,
       EMISORES_CON_CAMBIO_TICKER = mae[, .N, by = id][N > 1, .N], DIAS_FONDO_SIN_TC = DIAS_FONDO_SIN_TC,
       FILAS_POST_SALIDA = FILAS_POST_SALIDA, SPLITS_CARTERA = SPLITS_CARTERA, DIVIDENDOS_CARTERA = DIVIDENDOS_CARTERA)
fwrite(data.table(indicador = names(q), valor = unname(q)), "calidad_datos.csv")

bt <- data.table(fecha = S$fecha, perdida = L, var_hist = var_h, es_hist = es_h, var_normal = var_n,
                 var_rm = var_rm, var_garch = var_g, var_fhs = var_f,
                 incumpl_hist = NA_integer_, incumpl_normal = NA_integer_, incumpl_rm = NA_integer_,
                 incumpl_garch = NA_integer_, incumpl_fhs = NA_integer_)
bt[idx, `:=`(incumpl_hist = I_h, incumpl_normal = I_n, incumpl_rm = I_rm, incumpl_garch = I_g)]
bt[idxf, incumpl_fhs := I_f]
fwrite(bt[idx], "backtest.csv")
cat("Listo: riesgo.csv, calidad_datos.csv y backtest.csv escritos.\n")
