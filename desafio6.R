# =============================================================================
# Desafío 6 - Habilidad o suerte y pronóstico de riesgo
# Nombre: Pedro Leixelard   RUT: 21651131-K
# Uso: Rscript desafio6.R
# Salidas: resultados_D6.csv y calidad_D6.csv
# No usa setwd() ni rutas de mi computador: lee y escribe en la carpeta actual.
# =============================================================================
suppressPackageStartupMessages(library(data.table))
par  <- read.csv("parametros_D6.csv", colClasses = c(inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))     # sus 20 filas de carteras_D4.csv
cart <- as.data.table(cart)

alfa <- par$alfa; v <- par$ventana; inicio <- as.IDate(par$inicio)
lam  <- par$lambda; ga <- par$garch_alfa_d4; gb <- par$garch_beta_d4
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
  r <- r[bolsa == if (es_scl) "SCL" else "NYC"]
  r[, `:=`(bolsa = NULL, scl = es_scl)]
  r
}
ps <- asig(scl, TRUE); rm(scl); invisible(gc())
pn <- asig(nyc, FALSE); rm(nyc); invisible(gc())
pa <- rbind(ps, pn); rm(ps, pn); invisible(gc())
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
stopifnot(!anyNA(tcd$X))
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
N <- nrow(S); r <- S$rp; rmk <- S$rmk
rm(R, Rc); invisible(gc())

# 4. TASA LIBRE DE RIESGO
b <- fread("tbill_3m.csv", colClasses = "character", na.strings = c("", ".", "NA"))
FILAS_TBILL <- nrow(b)
b[, fecha := pf(DATE, "%m/%d/%Y")]
b[, tasa := suppressWarnings(as.numeric(DTB3))]
TBILL_FALTANTES <- sum(is.na(b$tasa))
stopifnot(!anyNA(b$fecha))
bv <- b[is.finite(tasa), .(fecha, tasa)]
setorder(bv, fecha)
bv <- bv[!duplicated(fecha, fromLast = TRUE)]
DIAS_FONDO_SIN_TBILL <- sum(!S$fecha %in% bv$fecha)
S[, tasa := bv[S, on = "fecha", roll = Inf, x.tasa]]
stopifnot(!anyNA(S$tasa))
S[, rf := tasa / 100 / 252]
is <- which(S$fecha <= as.IDate(par$fin_estimacion))
oos <- which(S$fecha > as.IDate(par$fin_estimacion))
N_IS <- length(is); N_OOS <- length(oos)
stopifnot(N_IS > v, N_OOS > 0)
RF_PROMEDIO_PCT <- mean(S$tasa[is])
# 5. MEDIA, MCO Y NEWEY-WEST (Bartlett, sin ajuste de grados de libertad)
calcular <- function(r, m, rf) {
  e <- r - rf; em <- m - rf; n <- length(e)
  mu <- mean(e); d <- e - mu; L <- floor(4 * (n/100)^(2/9))
  V <- mean(d^2)
  X <- cbind(1, em); A <- solve(crossprod(X))
  coef <- drop(A %*% crossprod(X, e)); u <- e - drop(X %*% coef)
  Z <- X * u; H <- crossprod(Z)
  for (j in seq_len(L)) {
    a <- (j+1):n; b <- 1:(n-j); w <- 1-j/(L+1)
    V <- V + 2*w*sum(d[a]*d[b])/n
    C <- crossprod(Z[a,,drop=FALSE], Z[b,,drop=FALSE])
    H <- H + w*(C+t(C))
  }
  se <- sqrt(diag(A * sum(u^2)/(n-2)))
  nw <- sqrt(diag(A %*% H %*% A))
  c(MEDIA_EXCESO=mu, T_CLASICO=mu/(sd(e)/sqrt(n)), NW_LAGS=L,
    T_NW=mu/sqrt(V/n), ALFA_ANUAL=252*coef[1], BETA=unname(coef[2]),
    T_ALFA_CLASICO=coef[1]/se[1], T_ALFA_NW=coef[1]/nw[1], T_BETA_NW=unname(coef[2]/nw[2]))
}
hac <- calcular(r[is], rmk[is], S$rf[is])
# 6. GARCH Y RISKMetrics: varianza objetivo dentro de muestra
s0 <- var(r[is])
rec <- function(x, a, b, omega) {
  h <- numeric(length(x)+1L); h[1] <- s0
  for (i in seq_along(x)) h[i+1L] <- omega+a*x[i]^2+b*h[i]
  h
}
ll <- function(x,h) { h <- h[seq_along(x)]; -0.5*sum(log(2*pi)+log(h)+x^2/h) }
ri <- r[is]; best <- -Inf
for (a in (1:30)/100) for (bb in (50:98)/100) {
  if (a+bb >= .995) next
  val <- ll(ri,rec(ri,a,bb,(1-a-bb)*s0))
  if (val > best) { best <- val; GARCH_ALFA <- a; GARCH_BETA <- bb }
}
GARCH_LOGVER <- best
GARCH_PERSISTENCIA <- GARCH_ALFA+GARCH_BETA
GARCH_VIDA_MEDIA <- log(.5)/log(GARCH_PERSISTENCIA)
LOGVER_D4 <- ll(ri,rec(ri,ga,gb,(1-ga-gb)*s0))
LOGVER_RM <- ll(ri,rec(ri,1-lam,lam,0))
# 7. PRONOSTICOS FUERA DE MUESTRA: solo retornos anteriores al dia t
hg <- rec(r,GARCH_ALFA,GARCH_BETA,(1-GARCH_PERSISTENCIA)*s0)
he <- rec(r,1-lam,lam,0)
hh <- vapply(oos,function(i) var(r[(i-v):(i-1L)]),numeric(1))
ql <- function(h) mean(log(h)+r[oos]^2/h)
QLIKE_HIST <- ql(hh); QLIKE_EWMA <- ql(he[oos]); QLIKE_GARCH <- ql(hg[oos])
MEJOR_MODELO <- which.min(c(QLIKE_HIST,QLIKE_EWMA,QLIKE_GARCH))
INCUMPL_GARCH_OOS <- sum(-r[oos] > z*sqrt(hg[oos]))
p0 <- 1-alfa; k <- INCUMPL_GARCH_OOS
LR <- 2*(dbinom(k,N_OOS,k/N_OOS,log=TRUE)-dbinom(k,N_OOS,p0,log=TRUE))
KUPIEC_PVALOR_GARCH_OOS <- pchisq(max(0,LR),1,lower.tail=FALSE)
VOL_GARCH_SIGUIENTE <- sqrt(252*hg[N+1L])
# 8. SALIDAS OFICIALES (orden del enunciado)
res <- c(N_IS=N_IS,hac,GARCH_ALFA=GARCH_ALFA,GARCH_BETA=GARCH_BETA,
 GARCH_PERSISTENCIA=GARCH_PERSISTENCIA,GARCH_VIDA_MEDIA=GARCH_VIDA_MEDIA,
 GARCH_LOGVER=GARCH_LOGVER,LOGVER_D4=LOGVER_D4,LOGVER_RM=LOGVER_RM,N_OOS=N_OOS,
 QLIKE_HIST=QLIKE_HIST,QLIKE_EWMA=QLIKE_EWMA,QLIKE_GARCH=QLIKE_GARCH,
 MEJOR_MODELO=MEJOR_MODELO,INCUMPL_GARCH_OOS=INCUMPL_GARCH_OOS,
 KUPIEC_PVALOR_GARCH_OOS=KUPIEC_PVALOR_GARCH_OOS,VOL_GARCH_SIGUIENTE=VOL_GARCH_SIGUIENTE)
cal <- c(FILAS_TBILL=FILAS_TBILL,TBILL_FALTANTES=TBILL_FALTANTES,
 DIAS_FONDO_SIN_TBILL=DIAS_FONDO_SIN_TBILL,RF_PROMEDIO_PCT=RF_PROMEDIO_PCT)
stopifnot(length(res)==25L,length(cal)==4L,all(is.finite(res)),all(is.finite(cal)))
fwrite(data.table(metrica=names(res),valor=unname(res)),"resultados_D6.csv")
fwrite(data.table(indicador=names(cal),valor=unname(cal)),"calidad_D6.csv")
# 9. BITACORA PARA EL MEMO: escenarios incorrectos, sin afectar las salidas
misma <- match(S$fecha,bv$fecha)
rf0 <- bv$tasa[misma]/100/252; rf0[is.na(rf0)] <- 0
esc <- rbind(correcto=hac, faltantes_cero=calcular(r[is],rmk[is],rf0[is]),
 sin_dividir_100=calcular(r[is],rmk[is],S$rf[is]*100),
 sin_dividir_252=calcular(r[is],rmk[is],S$rf[is]*252))
# Fecha mal interpretada: descartar fechas imposibles y usar ultimo dato restante.
b <- fread("tbill_3m.csv", colClasses = "character",
           na.strings = c("", ".", "NA"))
b[, tasa := suppressWarnings(as.numeric(DTB3))]
bmal <- b[is.finite(tasa),.(fecha=pf(DATE,"%d/%m/%Y"),tasa)]
bmal <- bmal[!is.na(fecha)]; setorder(bmal,fecha)
bmal <- bmal[!duplicated(fecha,fromLast=TRUE)]
if(nrow(bmal)>0L) {
  rfmal <- bmal[S,on="fecha",roll=Inf,x.tasa]/100/252
  if(!anyNA(rfmal[is])) esc <- rbind(esc,fecha_invertida=calcular(r[is],rmk[is],rfmal[is]))
}
print(data.table(metrica=names(res),valor=unname(res)))
print(data.table(indicador=names(cal),valor=unname(cal)))
cat("\nBITACORA: escenarios incorrectos versus correcto\n")
print(esc)
cat("\nAutocorrelacion de retornos cuadrados (rezago 1):", cor(ri[-1]^2,ri[-length(ri)]^2),"\n")
cat("Incumplimientos esperados:", N_OOS*(1-alfa),"\n")
cat("FIN D6\n")
