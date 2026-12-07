# =============================================================================
# Desafío 5 - Pieza 4 de la maqueta: ¿cubrimos el fondo? Opciones, curva y riesgo de tasas
# Nombre: ____________________   RUT: ____________
# Uso: Rscript desafio5.R   (en la carpeta con las 6 bases del D4, SU cartera.csv y los 3 archivos nuevos)
# Salidas: resultados_D5.csv (35 filas) y calidad_tasas.csv (11 filas)
# No use setwd() ni rutas de su computador: lea y escriba en la carpeta actual.
# =============================================================================


# ============================================================
# SECCION 0: VERIFICACION DE ARCHIVOS
# Objetivo: comprobar que todos los datos esten disponibles.
# ============================================================

archivos <- c(
  "maestro_emisores.csv",
  "precios_SCL.csv",
  "precios_NYC.csv",
  "tipo_cambio.csv",
  "eventos_corporativos.csv",
  "salidas_de_bolsa.csv",
  "cartera.csv",
  "tasas_mercado.csv",
  "bonos_fondo.csv",
  "parametros_D5.csv"
)

verificacion <- data.frame(
  archivo = archivos,
  existe = file.exists(archivos)
)

print(verificacion)

if (!all(verificacion$existe)) {
  stop("Faltan archivos necesarios para el Desafio 5")
}

cat("Todos los archivos estan disponibles.\n")
par <- read.csv("parametros_D5.csv", colClasses = c(fecha_valoracion = "character", inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
stopifnot(nrow(cart) == 20L, abs(sum(cart$peso) - 1) < 1e-6)


# ============================================================
# SECCION 1: RECONOCIMIENTO DE LOS DATOS NUEVOS
# Objetivo: identificar formatos, errores y posibles trampas.
# Todavia NO modificamos los datos.
# ============================================================

# [REV01] Leer archivos originales
tasas_original <- read.csv(
  "tasas_mercado.csv",
  comment.char = "#",
  stringsAsFactors = FALSE
)

bonos_original <- read.csv(
  "bonos_fondo.csv",
  stringsAsFactors = FALSE
)

# [REV02] Revisar nombres de columnas
cat("\n=== COLUMNAS DE TASAS ===\n")
print(names(tasas_original))

cat("\n=== COLUMNAS DE BONOS ===\n")
print(names(bonos_original))

# [REV03] Mostrar las primeras 3 filas
cat("\n=== TASAS: PRIMERAS 3 FILAS ===\n")
print(head(tasas_original, 3))

cat("\n=== BONOS: PRIMERAS 3 FILAS ===\n")
print(head(bonos_original, 3))

# [REV04] Identificar convenciones, estados y unidades
cat("\n=== CONVENCIONES ===\n")
print(table(tasas_original$convencion, useNA = "ifany"))

cat("\n=== ESTADOS ===\n")
print(table(tasas_original$estado, useNA = "ifany"))

cat("\n=== UNIDADES DE PLAZO ===\n")
print(table(tasas_original$unidad, useNA = "ifany"))

# [REV05] Revisar tasas y versiones
cat("\n=== RESUMEN DE TASAS ===\n")
print(summary(tasas_original$tasa))

cat("\n=== VERSIONES ===\n")
print(table(tasas_original$version, useNA = "ifany"))

# [REV06] Revisar bonos y fecha de valoracion
cat("\n=== PARAMETROS D5 ===\n")
print(par)

cat("\n=== VENCIMIENTOS DE BONOS ===\n")
print(bonos_original[, c("bono", "vencimiento")])


# ============================================================
# SECCION 2: LIMPIEZA DE TASAS
# Objetivo: corregir las trampas del proveedor.
# ============================================================

# [N01] Cantidad original de cotizaciones
filas_tasas <- nrow(tasas_original)

# [N02] Conservar la version mas alta por instrumento
tasas_ordenadas <- tasas_original[
  order(tasas_original$instrumento,
        -tasas_original$version), ]

version_antigua <- duplicated(tasas_ordenadas$instrumento)

filas_version_antigua <- sum(version_antigua)

tasas_sin_duplicados <- tasas_ordenadas[
  !version_antigua, ]

# [N03] Excluir cotizaciones stale
filas_stale <- sum(tasas_sin_duplicados$estado != "ok")

tasas_limpias <- tasas_sin_duplicados[
  tasas_sin_duplicados$estado == "ok", ]

# [N04] Cantidad de tasas utilizadas
tasas_usadas <- nrow(tasas_limpias)

# [N05] Identificar tasas expresadas en porcentaje
tasas_limpias$en_porcentaje <- abs(tasas_limpias$tasa) > 1

# [N06] Convertir todas las tasas a fraccion
tasas_limpias$tasa_fraccion <- ifelse(
  tasas_limpias$en_porcentaje,
  tasas_limpias$tasa / 100,
  tasas_limpias$tasa
)

# [N07] Convertir tasas a capitalizacion continua
tasas_limpias$tasa_continua <- with(
  tasas_limpias,
  ifelse(
    convencion == "continua",
    tasa_fraccion,
    ifelse(
      convencion == "efectiva_anual",
      log(1 + tasa_fraccion),
      2 * log(1 + tasa_fraccion / 2)
    )
  )
)

# [N08] Revisar los resultados
cat("\n=== RESUMEN DE LIMPIEZA ===\n")
cat("Filas originales:", filas_tasas, "\n")
cat("Versiones antiguas:", filas_version_antigua, "\n")
cat("Cotizaciones stale:", filas_stale, "\n")
cat("Tasas utilizadas:", tasas_usadas, "\n")

cat("\n=== PRIMERAS 3 FILAS CORREGIDAS ===\n")
print(head(tasas_limpias[
  , c("instrumento", "tasa",
      "convencion", "tasa_fraccion",
      "tasa_continua")], 3))

# ============================================================
# SECCION 3: CONVERSION DE PLAZOS
# Objetivo: expresar todos los vencimientos en años.
# ============================================================

# [N09] Identificar las unidades originales
cat("\n=== UNIDADES ORIGINALES ===\n")
print(table(tasas_limpias$unidad))

# [N10] Convertir los plazos a años
tasas_limpias$plazo_anios <- with(
  tasas_limpias,
  ifelse(
    unidad == "dias",
    plazo / 365,
    ifelse(
      unidad == "meses",
      plazo / 12,
      plazo
    )
  )
)

# [N11] Comprobar que todos los plazos sean positivos
if (any(is.na(tasas_limpias$plazo_anios)) ||
    any(tasas_limpias$plazo_anios <= 0)) {
  stop("Hay plazos invalidos en tasas_mercado.csv")
}

# [N12] Revisar 3 filas antes y despues
cat("\n=== VERIFICACION DE PLAZOS ===\n")

print(head(tasas_limpias[
  , c("instrumento", "plazo",
      "unidad", "plazo_anios")], 3))

# [N13] Mostrar todos los plazos ordenados
cat("\n=== CURVA: PLAZOS EN ANIOS ===\n")

print(tasas_limpias[
  order(tasas_limpias$plazo_anios),
  c("instrumento", "plazo_anios",
    "tasa_continua")
])


# ============================================================
# SECCION 4: AJUSTE DE LA CURVA NSS
# Objetivo: estimar la curva de tasas continuas.
# ============================================================

# [N14] Funcion de los componentes NSS
f1_nss <- function(m, tau) {
  x <- m / tau
  ifelse(abs(x) < 1e-8, 1, -expm1(-x) / x)
}

matriz_nss <- function(m, tau1, tau2) {
  cbind(
    1,
    f1_nss(m, tau1),
    f1_nss(m, tau1) - exp(-m / tau1),
    f1_nss(m, tau2) - exp(-m / tau2)
  )
}

# [N15] Crear las grillas exigidas por el profesor
grilla_tau1 <- seq(0.25, 5, by = 0.25)
grilla_tau2 <- seq(5.5, 20, by = 0.5)

# [N16] Preparar datos observados
m <- tasas_limpias$plazo_anios
z_obs <- tasas_limpias$tasa_continua

mejor_sse <- Inf
mejor_tau1 <- NA_real_
mejor_tau2 <- NA_real_
mejor_beta <- rep(NA_real_, 4)

# [N17] Probar todas las combinaciones
for (tau1 in grilla_tau1) {
  for (tau2 in grilla_tau2) {
    
    X <- matriz_nss(m, tau1, tau2)
    
    ajuste <- lm.fit(x = X, y = z_obs)
    
    if (ajuste$rank < 4) next
    
    beta <- ajuste$coefficients
    
    residuos <- z_obs - as.vector(X %*% beta)
    sse <- sum(residuos^2)
    
    if (sse < mejor_sse) {
      mejor_sse <- sse
      mejor_tau1 <- tau1
      mejor_tau2 <- tau2
      mejor_beta <- beta
    }
  }
}

if (!is.finite(mejor_sse)) {
  stop("No se pudo ajustar la curva NSS")
}

# [N18] Guardar parametros de la curva
NSS_B0 <- unname(mejor_beta[1])
NSS_B1 <- unname(mejor_beta[2])
NSS_B2 <- unname(mejor_beta[3])
NSS_B3 <- unname(mejor_beta[4])

NSS_TAU1 <- mejor_tau1
NSS_TAU2 <- mejor_tau2

# [N19] Calcular error en puntos base
NSS_RMSE_PB <- sqrt(mejor_sse / length(m)) * 10000

# [N20] Funcion de tasa continua para cualquier plazo
z_nss <- function(plazo) {
  X <- matriz_nss(plazo, NSS_TAU1, NSS_TAU2)
  as.vector(X %*% c(NSS_B0, NSS_B1, NSS_B2, NSS_B3))
}

# [N21] Tasa libre de riesgo para la opcion
R_T <- z_nss(par$T)

# [N22] Mostrar resultados
cat("\n=== RESULTADOS CURVA NSS ===\n")

print(data.frame(
  parametro = c(
    "B0", "B1", "B2", "B3",
    "TAU1", "TAU2", "RMSE_PB", "R_T"
  ),
  valor = c(
    NSS_B0, NSS_B1, NSS_B2, NSS_B3,
    NSS_TAU1, NSS_TAU2, NSS_RMSE_PB, R_T
  )
))

# [N23] Verificar limites de la curva
cat("\n=== VALIDACION NSS ===\n")
cat("Corto plazo:", z_nss(0), "\n")
cat("Esperado corto plazo:", NSS_B0 + NSS_B1, "\n")
cat("Largo plazo:", z_nss(100000), "\n")
cat("Esperado largo plazo:", NSS_B0, "\n")

stopifnot(
  abs(z_nss(0) - (NSS_B0 + NSS_B1)) < 1e-8,
  abs(z_nss(100000) - NSS_B0) < 1e-4
)
# [VAL01] Verificar independientemente el RMSE de la curva NSS
predicciones <- z_nss(tasas_limpias$plazo_anios)

rmse_verificacion <- sqrt(
  mean((tasas_limpias$tasa_continua - predicciones)^2)
) * 10000

stopifnot(abs(rmse_verificacion - NSS_RMSE_PB) < 1e-8)


# ============================================================
# SECCION 5: LECTURA DE DATOS DEL DESAFIO 4
# Objetivo: reutilizar las bases del D4 sin datos futuros.
# ============================================================

suppressPackageStartupMessages(library(data.table))

# [D5-01] Parametros de valoracion
fecha_val <- as.IDate(par$fecha_valoracion)
inicio <- as.IDate(par$inicio)

v <- par$ventana
lam <- par$lambda
ga <- par$garch_alfa
gb <- par$garch_beta

cart_dt <- as.data.table(cart)

# [D5-02] Funcion para convertir fechas eficientemente
pf <- function(x, fmt) {
  u <- unique(x)
  as.IDate(u, format = fmt)[match(x, u)]
}

# [D5-03] Leer maestro de emisores
mae <- fread("maestro_emisores.csv",
             colClasses = "character")

mae[, `:=`(
  desde = pf(desde, "%Y-%m-%d"),
  hasta = pf(hasta, "%Y-%m-%d")
)]

# [D5-04] Leer precios originales
scl <- fread(
  "precios_SCL.csv",
  sep = ";",
  dec = ",",
  select = c("fecha", "ticker", "cierre", "version"),
  colClasses = list(character = c("fecha", "ticker"))
)

nyc <- fread(
  "precios_NYC.csv",
  select = c("date", "ticker", "close", "version"),
  colClasses = list(character = c("date", "ticker"))
)

setnames(nyc, c("date", "close"),
         c("fecha", "cierre"))

# [D5-05] Convertir fechas
scl[, fecha := pf(fecha, "%d/%m/%Y")]
nyc[, fecha := pf(fecha, "%Y-%m-%d")]

# [D5-06] Eliminar precios posteriores a la valoracion
scl <- scl[!is.na(fecha) & fecha <= fecha_val]
nyc <- nyc[!is.na(fecha) & fecha <= fecha_val]

# [D5-07] Construir calendario del fondo
dias <- sort(unique(c(scl$fecha, nyc$fecha)))

# [D5-08] Comprobar que no usamos datos futuros
stopifnot(
  max(scl$fecha) <= fecha_val,
  max(nyc$fecha) <= fecha_val,
  max(dias) <= fecha_val
)

cat("\n=== VERIFICACION DATOS D4 ===\n")
cat("Fecha de valoracion:", as.character(fecha_val), "\n")
cat("Filas SCL hasta valoracion:", nrow(scl), "\n")
cat("Filas NYC hasta valoracion:", nrow(nyc), "\n")
cat("Dias del fondo:", length(dias), "\n")
cat("Ultimo dia disponible:", as.character(max(dias)), "\n")

cat("\n=== TRES FILAS SCL ===\n")
print(head(scl, 3))

cat("\n=== TRES FILAS NYC ===\n")
print(head(nyc, 3))


# ============================================================
# SECCION 6: LIMPIEZA DE DUPLICADOS DE PRECIOS
# Objetivo: conservar la version mas alta por ticker y fecha.
# ============================================================

# [D5-09] Funcion de limpieza del Desafio 4
dedup <- function(p) {
  setorderv(
    p,
    c("ticker", "fecha", "version"),
    c(1L, 1L, -1L)
  )
  
  p[!duplicated(p, by = c("ticker", "fecha"))]
}

# [D5-10] Contar filas antes de limpiar
filas_antes <- nrow(scl) + nrow(nyc)

# [D5-11] Eliminar versiones antiguas
scl <- dedup(scl)
nyc <- dedup(nyc)

# [D5-12] Calcular filas eliminadas
duplicados_eliminados <- filas_antes - nrow(scl) - nrow(nyc)

# [D5-13] Comprobar que no queden duplicados
stopifnot(
  !anyDuplicated(scl, by = c("ticker", "fecha")),
  !anyDuplicated(nyc, by = c("ticker", "fecha"))
)

cat("\n=== LIMPIEZA DE DUPLICADOS ===\n")
cat("Filas antes:", filas_antes, "\n")
cat("Duplicados eliminados:", duplicados_eliminados, "\n")
cat("Filas despues:", nrow(scl) + nrow(nyc), "\n")



# ============================================================
# SECCION 7: ASIGNACION DE TICKERS A EMISORES
# Objetivo: identificar correctamente cada empresa.
# ============================================================

# [D5-14] Funcion para asignar ticker a ID de emisor
asig <- function(p, es_scl) {
  
  r <- mae[
    p,
    .(
      id = x.id,
      bolsa = x.bolsa,
      fecha = i.fecha,
      cierre = i.cierre
    ),
    on = .(
      ticker,
      desde <= fecha,
      hasta >= fecha
    ),
    nomatch = NULL
  ]
  
  r <- r[
    bolsa == names(which.max(table(r$bolsa)))
  ]
  
  r[, `:=`(
    bolsa = NULL,
    scl = es_scl
  )]
  
  return(r)
}

# [D5-15] Asignar emisores a cada mercado
pa <- rbind(
  asig(scl, TRUE),
  asig(nyc, FALSE)
)

# [D5-16] Evitar duplicados por emisor y fecha
filas_antes_id <- nrow(pa)

pa <- pa[
  !duplicated(pa, by = c("id", "fecha"))
]

duplicados_id <- filas_antes_id - nrow(pa)

# [D5-17] Identificar emisores con precios
ids_con_precio <- unique(pa$id)

# [D5-18] Verificar resultados
cat("\n=== ASIGNACION DE EMISORES ===\n")

cat("Filas con emisor asignado:", nrow(pa), "\n")
cat("Duplicados por ID y fecha:", duplicados_id, "\n")
cat("Emisores identificados:", length(ids_con_precio), "\n")

cat("\n=== PRIMERAS 3 FILAS ASIGNADAS ===\n")
print(head(pa, 3))

# [D5-19] Verificar que no queden duplicados
stopifnot(
  !anyDuplicated(pa, by = c("id", "fecha"))
)
# [MEM01] Liberar precios originales ya incorporados en pa
rm(scl, nyc)
invisible(gc())


# ============================================================
# SECCION 8: VALIDACION DE MERCADOS Y SALIDAS DE BOLSA
# Objetivo: eliminar precios posteriores a una salida de bolsa
# y evitar utilizar informacion futura.
# ============================================================

# [D5-20] Revisar la distribucion por mercado
cat("\n=== VALIDACION DE MERCADOS ===\n")
print(table(pa$scl, useNA = "ifany"))

# [D5-21] Leer las salidas de bolsa originales
sal_original <- fread(
  "salidas_de_bolsa.csv",
  sep = ";",
  dec = ",",
  colClasses = list(
    character = c("id", "ultimo_dia", "evento")
  )
)

sal_original[, ultimo_dia := pf(ultimo_dia, "%Y-%m-%d")]

# [D5-22] Conservar solo salidas hasta la valoracion
sal <- sal_original[
  !is.na(ultimo_dia) & ultimo_dia <= fecha_val
]

# Registrar las salidas posteriores excluidas
salidas_futuras <- sum(
  !is.na(sal_original$ultimo_dia) &
    sal_original$ultimo_dia > fecha_val
)

# [D5-23] Identificar precios posteriores a la salida
pa[sal, ult := i.ultimo_dia, on = "id"]

filas_post_salida <- pa[
  !is.na(ult) & fecha > ult, .N
]

# [D5-24] Eliminar precios posteriores a la salida
pa <- pa[
  is.na(ult) | fecha <= ult
]

pa[, ult := NULL]

# [D5-25] Comprobar fechas y duplicados
stopifnot(
  max(pa$fecha) <= fecha_val,
  !anyDuplicated(pa, by = c("id", "fecha"))
)

# [D5-26] Guardar resultados para trazabilidad
calidad_salidas <- data.frame(
  indicador = c(
    "SALIDAS_CONOCIDAS",
    "SALIDAS_FUTURAS_EXCLUIDAS",
    "PRECIOS_POST_SALIDA"
  ),
  valor = c(
    nrow(sal),
    salidas_futuras,
    filas_post_salida
  )
)

cat("\n=== SALIDAS DE BOLSA ===\n")
print(calidad_salidas)

cat("\n=== PRIMERAS 3 SALIDAS ===\n")
print(head(sal, 3))


# ============================================================
# SECCION 9: TIPO DE CAMBIO
# Objetivo: convertir precios SCL a USD sin usar datos futuros.
# ============================================================

# [D5-27] Leer tipo de cambio original
tc <- fread(
  "tipo_cambio.csv",
  sep = ";",
  dec = ",",
  colClasses = list(character = "fecha")
)

setnames(tc, 2, "X")

tc[, fecha := pf(fecha, "%d-%m-%Y")]

# [D5-28] Excluir cotizaciones posteriores a valoracion
tc <- tc[
  !is.na(fecha) & fecha <= fecha_val
]

# [D5-29] Ordenar y conservar ultima observacion por fecha
setorder(tc, fecha)

tc <- tc[
  !duplicated(fecha, fromLast = TRUE)
]

setkey(tc, fecha)

# [D5-30] Contar dias sin tipo de cambio original
dias_sin_tc <- sum(!dias %in% tc$fecha)

# [D5-31] Completar con el ultimo tipo de cambio disponible
tcd <- tc[
  data.table(fecha = dias),
  on = "fecha",
  roll = Inf
]

# [D5-32] Verificar fechas iniciales sin cobertura
dias_sin_cobertura <- sum(is.na(tcd$X))

if (dias_sin_cobertura > 0) {
  stop("Hay dias iniciales sin tipo de cambio previo")
}

# [D5-33] Incorporar tipo de cambio a los precios
pa[tcd, Xv := i.X, on = "fecha"]

pa[, X := fifelse(scl, Xv, 1)]

pa[, Xv := NULL]

# [D5-34] Validar tipo de cambio
stopifnot(
  !anyNA(pa$X),
  all(pa$X > 0)
)

# [D5-35] Guardar indicadores para trazabilidad
calidad_tc <- data.frame(
  indicador = c(
    "DIAS_SIN_TC",
    "DIAS_SIN_COBERTURA",
    "TC_MIN",
    "TC_MAX"
  ),
  valor = c(
    dias_sin_tc,
    dias_sin_cobertura,
    min(tc$X),
    max(tc$X)
  )
)

cat("\n=== TIPO DE CAMBIO ===\n")
print(calidad_tc)

cat("\n=== TRES FILAS CON TC ===\n")
print(head(pa[, .(id, fecha, cierre, scl, X)], 3))


# ============================================================
# SECCION 10: SPLITS Y DIVIDENDOS
# Objetivo: identificar eventos y preparar retornos sin
# dividendos, manteniendo trazabilidad.
# ============================================================

# [D5-36] Leer eventos corporativos originales
ev <- fread(
  "eventos_corporativos.csv",
  colClasses = "character"
)

ev[, `:=`(
  fecha = pf(fecha, "%Y-%m-%d"),
  valor = as.numeric(sub(",", ".", valor)),
  tipo = toupper(trimws(tipo))
)]

# [D5-37] Excluir eventos posteriores a valoracion
eventos_futuros <- sum(
  !is.na(ev$fecha) & ev$fecha > fecha_val
)

ev <- ev[
  !is.na(fecha) & fecha <= fecha_val
]

# [D5-38] Relacionar eventos con el emisor correcto
e2 <- mae[
  ev,
  .(
    id = x.id,
    fecha = i.fecha,
    tipo = i.tipo,
    valor = i.valor
  ),
  on = .(
    ticker,
    desde <= fecha,
    hasta >= fecha
  ),
  nomatch = NULL
]

# [D5-39] Contar eventos de la cartera
splits_cartera <- e2[
  tipo == "SPLIT" & id %in% cart_dt$id, .N
]

dividendos_cartera <- e2[
  tipo == "DIVIDENDO" & id %in% cart_dt$id, .N
]

# [D5-40] Preparar factores de split y dividendos
ek <- e2[
  ,
  .(
    k = prod(c(1, valor[tipo == "SPLIT"])),
    D = sum(valor[tipo == "DIVIDENDO"])
  ),
  by = .(id, fecha)
]

# [D5-41] Incorporar eventos a precios
pa[
  ek,
  `:=`(
    k = i.k,
    D = i.D
  ),
  on = c("id", "fecha")
]

# [D5-42] Dias sin evento
pa[
  is.na(k),
  `:=`(
    k = 1,
    D = 0
  )
]

# [D5-43] Validar eventos
stopifnot(
  all(pa$k > 0),
  all(is.finite(pa$D)),
  max(e2$fecha) <= fecha_val
)

# [D5-44] Guardar indicadores
calidad_eventos <- data.frame(
  indicador = c(
    "EVENTOS_FUTUROS_EXCLUIDOS",
    "SPLITS_CARTERA",
    "DIVIDENDOS_CARTERA"
  ),
  valor = c(
    eventos_futuros,
    splits_cartera,
    dividendos_cartera
  )
)

cat("\n=== EVENTOS CORPORATIVOS ===\n")
print(calidad_eventos)

cat("\n=== TRES FILAS CON EVENTOS ===\n")
print(head(pa[, .(id, fecha, cierre, k, D)], 3))


# ============================================================
# SECCION 11: RETORNOS DE PRECIO Y DIVIDENDOS
# ============================================================

# [D5-45] Calcular retornos por emisor, sin dividendos
setorder(pa, id, fecha)
pa[, `:=`(
  r_precio = (cierre * k / X) / shift(cierre / X) - 1,
  r_div = (D / X) / shift(cierre / X)
), by = id]

# [D5-46] Comprobar el split de la cartera
split_revision <- pa[id %in% cart_dt$id & k != 1,
                     .(id, fecha, k, r_precio)]
print(split_revision)

# [D5-47] Preparar retornos de emisores de la cartera
Rc <- pa[id %in% cart_dt$id & !is.na(r_precio),
         .(id, fecha, r_precio, r_div)]
Rc[cart_dt, peso := i.peso, on = "id"]

# [D5-48] Retornos diarios ponderados
retornos_diarios <- Rc[, .(
  r_precio = sum(peso * r_precio),
  r_div = sum(peso * r_div)
), by = fecha]

# [D5-49] Calendario y dias sin retorno
S <- data.table(fecha = dias[dias >= inicio & dias <= fecha_val])
S[retornos_diarios, `:=`(
  r_precio = i.r_precio,
  r_div = i.r_div
), on = "fecha"]
S[is.na(r_precio), r_precio := 0]
S[is.na(r_div), r_div := 0]

# [D5-50] Validaciones
stopifnot(
  max(S$fecha) <= fecha_val,
  !anyNA(S$r_precio),
  !anyNA(S$r_div)
)

cat("\n=== RETORNOS DE CARTERA ===\n")
cat("Dias:", nrow(S), "\n")
cat("Retorno medio diario:", mean(S$r_precio), "\n")
cat("Volatilidad diaria:", sd(S$r_precio), "\n")
cat("Dividendos diarios promedio:", mean(S$r_div), "\n")


# ============================================================
# SECCION 11B: RETORNOS FINALES DE SALIDAS DE BOLSA
# ============================================================

# [D5-51] Identificar salidas de empresas de la cartera
salidas_cartera <- sal[id %in% cart_dt$id]
N_SALIDAS_CARTERA <- nrow(salidas_cartera)

# [D5-52] Primer dia disponible posterior a cada salida
salidas_cartera[, fecha_retorno := as.IDate(NA)]
pos_salida <- findInterval(as.integer(salidas_cartera$ultimo_dia), as.integer(dias)) + 1L
valido_salida <- pos_salida <= length(dias)
salidas_cartera[valido_salida, fecha_retorno := dias[pos_salida[valido_salida]]]

# [D5-53] Evitar fechas posteriores a la valoracion
salidas_cartera <- salidas_cartera[
  !is.na(fecha_retorno) & fecha_retorno <= fecha_val
]

# [D5-54] Incorporar los retornos finales a la cartera
retornos_salidas <- merge(
  salidas_cartera[, .(id, fecha = fecha_retorno,
                      r_final = retorno_final)],
  cart_dt, by = "id"
)

retornos_salidas[, aporte := peso * r_final]

# [D5-55] Agregar el impacto al retorno diario
impacto_salidas <- retornos_salidas[
  , .(aporte = sum(aporte)), by = fecha
]

S[impacto_salidas, r_precio := r_precio + i.aporte,
  on = "fecha"]

# [D5-56] Guardar cifras para trazabilidad
APORTE_SALIDAS <- sum(retornos_salidas$aporte)
RET_MEDIO_CORREGIDO <- mean(S$r_precio)
VOL_DIARIA_CORREGIDA <- sd(S$r_precio)

cat("\n=== RETORNOS FINALES ===\n")
print(retornos_salidas[, .(id, fecha, r_final, aporte)])

cat("Empresas con salida:", N_SALIDAS_CARTERA, "\n")
cat("Impacto total ponderado:", APORTE_SALIDAS, "\n")
cat("Retorno medio corregido:", RET_MEDIO_CORREGIDO, "\n")
cat("Volatilidad diaria corregida:", VOL_DIARIA_CORREGIDA, "\n")

# [D5-57] Validar retornos finales y calendario
stopifnot(
  all(retornos_salidas$fecha %in% S$fecha),
  nrow(retornos_salidas) == N_SALIDAS_CARTERA,
  max(S$fecha) <= fecha_val
)

# [D5-58] Registrar retornos en fechas de salida
RETORNOS_DIAS_SALIDA <- S[
  fecha %in% retornos_salidas$fecha,
  .(fecha, r_precio, r_div)
]

print(RETORNOS_DIAS_SALIDA)


# ============================================================
# SECCION 12: VOLATILIDADES HISTORICA, EWMA Y GARCH
# ============================================================

# [D5-59] Parametros y retornos
r <- S$r_precio
n <- length(r)
v <- as.integer(par$ventana)
H <- as.integer(par$horizonte_dias)

stopifnot(n > v, H > 0, all(is.finite(r)),
          lam > 0, lam < 1, ga >= 0, gb >= 0,
          ga + gb < 1)

# [D5-60] Volatilidad historica de los ultimos 250 dias
SIGMA_HIST <- sd(tail(r, v)) * sqrt(252)

# [D5-61] Varianza EWMA al cierre de la valoracion
ewma2 <- var(head(r, v))
for (i in (v + 1):n)
  ewma2 <- lam * ewma2 + (1 - lam) * r[i]^2


# [D5-61] EWMA: volatilidad proyectada a 126 dias
# La varianza esperada permanece constante sin nuevos shocks
SIGMA_EWMA <- sqrt(ewma2 * 252)


# [D5-62] GARCH(1,1): estimar varianza de largo plazo
var_largo <- var(head(r, v))
omega <- (1 - ga - gb) * var_largo

# g2 es varianza del dia v+1; avanzar hasta el dia n+1
# con el retorno del dia anterior (misma recurrencia que D4).
g2 <- var_largo
for (i in (v + 2):(n + 1))
  g2 <- omega + ga * r[i - 1]^2 + gb * g2

# [D5-63] Pronostico para el siguiente dia
g2_sig <- g2

# [D5-64] Proyectar H dias de varianza GARCH
var_futuras <- numeric(H)
var_futuras[1] <- g2_sig

if (H > 1) {
  for (h in 2:H)
    var_futuras[h] <- omega + (ga + gb) * var_futuras[h - 1]
}

# [D5-65] Volatilidad anual equivalente del horizonte
SIGMA_GARCH_T <- sqrt(mean(var_futuras) * 252)

# [D5-66] Validaciones y trazabilidad
stopifnot(
  all(is.finite(c(SIGMA_HIST, SIGMA_EWMA, SIGMA_GARCH_T))),
  all(c(SIGMA_HIST, SIGMA_EWMA, SIGMA_GARCH_T) > 0)
)

VOL_RESULTADOS <- data.frame(
  modelo = c("Historica", "EWMA", "GARCH"),
  volatilidad_anual = c(SIGMA_HIST, SIGMA_EWMA, SIGMA_GARCH_T),
  volatilidad_porcentaje =
    100 * c(SIGMA_HIST, SIGMA_EWMA, SIGMA_GARCH_T)
)

cat("\n=== VOLATILIDADES ===\n")
print(VOL_RESULTADOS, row.names = FALSE)


# ============================================================
# SECCION 12B: RENDIMIENTO ANUAL POR DIVIDENDOS
# ============================================================

# [D5-67] Ultimos 252 dias de la cartera
dias_q <- min(252L, nrow(S))
div_252 <- tail(S$r_div, dias_q)

# [D5-68] Rendimiento anual por dividendos
# Se acumulan los dividendos y se anualiza el resultado
DIV_ACUM_252 <- sum(div_252)
# [D5-68] Dividendo continuo exigido por el profesor
Q_DIVIDENDOS <- log1p(DIV_ACUM_252)

# [D5-69] Validaciones
stopifnot(
  all(is.finite(div_252)),
  is.finite(Q_DIVIDENDOS),
  Q_DIVIDENDOS >= 0
)

# [D5-70] Resultados para el memo
cat("\n=== DIVIDENDOS DE LA CARTERA ===\n")
cat("Dias utilizados:", dias_q, "\n")
cat("Dividendos acumulados:", DIV_ACUM_252, "\n")
cat("Q anual decimal:", Q_DIVIDENDOS, "\n")
cat("Q anual porcentaje:", Q_DIVIDENDOS * 100, "%\n")

# ============================================================
# SECCION 13: VALORACION PUT BLACK-SCHOLES
# ============================================================

# [D5-71] Parametros de la opcion
S0 <- as.numeric(par$S0)
K <- S0 * as.numeric(par$k_put)
T_op <- as.numeric(par$T)
r_op <- as.numeric(R_T)
q_op <- as.numeric(Q_DIVIDENDOS)

stopifnot(
  length(K) == 1,
  is.finite(K),
  S0 > 0, K > 0, T_op > 0
)

# [D5-72] Funcion Black-Scholes con dividendos
put_bsm <- function(sigma) {
  d1 <- (log(S0 / K) + (r_op - q_op +
                          sigma^2 / 2) * T_op) / (sigma * sqrt(T_op))
  d2 <- d1 - sigma * sqrt(T_op)
  
  K * exp(-r_op * T_op) * pnorm(-d2) -
    S0 * exp(-q_op * T_op) * pnorm(-d1)
}

# [D5-73] Precio de la put para cada volatilidad
PUT_BSM_HIST <- put_bsm(SIGMA_HIST)
PUT_BSM_EWMA <- put_bsm(SIGMA_EWMA)
PUT_BSM_GARCH <- put_bsm(SIGMA_GARCH_T)

# [D5-74] Resultados para trazabilidad
PRECIOS_BSM <- data.frame(
  modelo = c("Historica", "EWMA", "GARCH"),
  volatilidad = c(SIGMA_HIST, SIGMA_EWMA, SIGMA_GARCH_T),
  precio_put = c(PUT_BSM_HIST, PUT_BSM_EWMA, PUT_BSM_GARCH)
)

stopifnot(all(is.finite(PRECIOS_BSM$precio_put)),
          all(PRECIOS_BSM$precio_put >= 0))

cat("\n=== PRECIOS PUT BLACK-SCHOLES ===\n")
cat("S0:", S0, "| K:", K, "| T:", T_op, "\n")
print(PRECIOS_BSM, row.names = FALSE)

# ============================================================
# SECCION 14: PUT EUROPEA - ARBOL BINOMIAL CRR
# ============================================================

# [D5-75] Funcion binomial con dividendos
put_binomial <- function(sigma) {
  N <- as.integer(par$N_binomial)
  dt <- T_op / N
  u <- exp(sigma * sqrt(dt))
  d <- 1 / u
  p <- (exp((r_op - q_op) * dt) - d) / (u - d)
  
  stopifnot(N > 0, p >= 0, p <= 1)
  
  # Precios finales de la cuota
  j <- 0:N
  ST <- S0 * u^j * d^(N - j)
  
  # Pago de la put al vencimiento
  V <- pmax(K - ST, 0)
  
  # Retroceder por el arbol
  for (i in N:1) {
    V <- exp(-r_op * dt) *
      (p * V[2:(i + 1)] + (1 - p) * V[1:i])
  }
  
  V[1]
}

# [D5-76] Precios binomiales
PUT_BIN_HIST <- put_binomial(SIGMA_HIST)
PUT_BIN_EWMA <- put_binomial(SIGMA_EWMA)
PUT_BIN_GARCH <- put_binomial(SIGMA_GARCH_T)

# [D5-77] Comparar con Black-Scholes
COMPARACION_BINOMIAL <- data.frame(
  modelo = c("Historica", "EWMA", "GARCH"),
  BSM = c(PUT_BSM_HIST, PUT_BSM_EWMA, PUT_BSM_GARCH),
  Binomial = c(PUT_BIN_HIST, PUT_BIN_EWMA, PUT_BIN_GARCH)
)

COMPARACION_BINOMIAL$diferencia <-
  COMPARACION_BINOMIAL$Binomial - COMPARACION_BINOMIAL$BSM

stopifnot(all(is.finite(COMPARACION_BINOMIAL$Binomial)))

cat("\n=== COMPARACION BSM VS BINOMIAL ===\n")
print(COMPARACION_BINOMIAL, row.names = FALSE)


# ============================================================
# SECCION 15: MONTE CARLO ANTITETICO
# ============================================================

# [D5-78] Simulacion antitetica de una put europea
put_mc <- function(sigma, Z) {
  base <- (r_op - q_op - sigma^2 / 2) * T_op
  shock <- sigma * sqrt(T_op) * Z
  
  ST_mas <- S0 * exp(base + shock)
  ST_menos <- S0 * exp(base - shock)
  
  pago_par <- (
    pmax(K - ST_mas, 0) +
      pmax(K - ST_menos, 0)
  ) / 2
  
  descuento <- exp(-r_op * T_op)
  
  c(
    precio = descuento * mean(pago_par),
    error = descuento * sd(pago_par) / sqrt(length(Z))
  )
}

# [D5-79] Mitad de normales, cada una con su opuesta
set.seed(as.integer(par$semilla_mc))
Z_mc <- rnorm(as.integer(par$n_mc) / 2)

# [D5-80] Valorar con las tres volatilidades
MC_HIST <- put_mc(SIGMA_HIST, Z_mc)
MC_EWMA <- put_mc(SIGMA_EWMA, Z_mc)
MC_GARCH <- put_mc(SIGMA_GARCH_T, Z_mc)

# [D5-81] Comparar con Black-Scholes
COMPARACION_OPCIONES <- data.frame(
  modelo = c("Historica", "EWMA", "GARCH"),
  BSM = c(PUT_BSM_HIST, PUT_BSM_EWMA, PUT_BSM_GARCH),
  Binomial = c(PUT_BIN_HIST, PUT_BIN_EWMA, PUT_BIN_GARCH),
  MonteCarlo = c(MC_HIST["precio"], MC_EWMA["precio"],
                 MC_GARCH["precio"]),
  ErrorMC = c(MC_HIST["error"], MC_EWMA["error"],
              MC_GARCH["error"])
)

COMPARACION_OPCIONES$Dif_MC_BSM <-
  COMPARACION_OPCIONES$MonteCarlo - COMPARACION_OPCIONES$BSM

# [D5-81B] Validar precision del metodo principal
stopifnot(
  as.integer(par$n_mc) %% 2 == 0,
  abs(MC_GARCH["precio"] - PUT_BSM_GARCH) <
    4 * MC_GARCH["error"]
)

cat("\n=== MONTE CARLO ANTITETICO ===\n")
print(COMPARACION_OPCIONES, row.names = FALSE)


# ============================================================
# SECCION 16: CALL Y COLLAR DE COSTO CERO
# ============================================================

# [D5-82] Volatilidad principal y precio de la put
sigma_op <- SIGMA_GARCH_T
BS_PUT <- put_bsm(sigma_op)

# [D5-83] Call Black-Scholes para cualquier strike
call_bsm <- function(Kc) {
  d1 <- (log(S0 / Kc) +
           (r_op - q_op + sigma_op^2 / 2) * T_op) /
    (sigma_op * sqrt(T_op))
  d2 <- d1 - sigma_op * sqrt(T_op)
  
  S0 * exp(-q_op * T_op) * pnorm(d1) -
    Kc * exp(-r_op * T_op) * pnorm(d2)
}

# [D5-84] Call con el mismo strike de la put
BS_CALL <- call_bsm(K)

# [D5-85] Comprobar paridad put-call
PARIDAD <- BS_CALL - BS_PUT -
  (S0 * exp(-q_op * T_op) - K * exp(-r_op * T_op))

# [D5-86] Buscar strike de la call que financia la put
COLLAR_K_CALL <- uniroot(
  function(Kc) call_bsm(Kc) - BS_PUT,
  interval = c(S0, S0 * 100), tol = 1e-12
)$root

# [D5-87] Verificar costo neto del collar
PRIMA_CALL_COLLAR <- call_bsm(COLLAR_K_CALL)
COSTO_COLLAR <- BS_PUT - PRIMA_CALL_COLLAR

# [D5-88] Perdida maxima cubierta con la put
PERDIDA_MAX_CUBIERTA <-
  (S0 - K + BS_PUT * exp(r_op * T_op)) / S0

# [D5-89] Validaciones
stopifnot(
  abs(PARIDAD) < 1e-8,
  COLLAR_K_CALL > S0,
  abs(COSTO_COLLAR) < 1e-6
)

# [D5-90] Resultados para el memo
cat("\n=== CALL Y COLLAR ===\n")
cat("Put GARCH:", BS_PUT, "\n")
cat("Call mismo strike:", BS_CALL, "\n")
cat("Error de paridad:", PARIDAD, "\n")
cat("Strike call collar:", COLLAR_K_CALL, "\n")
cat("Prima call collar:", PRIMA_CALL_COLLAR, "\n")
cat("Costo neto collar:", COSTO_COLLAR, "\n")
cat("Perdida maxima cubierta:",
    PERDIDA_MAX_CUBIERTA * 100, "%\n")

# ============================================================
# SECCION 17: GRIEGAS DE LA PUT
# ============================================================

# [D5-91] d1 y d2 con volatilidad GARCH
d1 <- (log(S0 / K) +
         (r_op - q_op + SIGMA_GARCH_T^2 / 2) * T_op) /
  (SIGMA_GARCH_T * sqrt(T_op))
d2 <- d1 - SIGMA_GARCH_T * sqrt(T_op)

# [D5-92] Delta de la put
PUT_DELTA <- exp(-q_op * T_op) * (pnorm(d1) - 1)

# [D5-93] Gamma de la put
PUT_GAMMA <- exp(-q_op * T_op) * dnorm(d1) /
  (S0 * SIGMA_GARCH_T * sqrt(T_op))

# [D5-94] Vega por 1 punto porcentual de volatilidad
PUT_VEGA <- S0 * exp(-q_op * T_op) * dnorm(d1) *
  sqrt(T_op) / 100

# [D5-95] Probabilidad neutral al riesgo de ejercicio
PROB_EJERCICIO <- pnorm(-d2)

# [D5-96] Validaciones
stopifnot(
  PUT_DELTA < 0, PUT_DELTA > -1,
  PUT_GAMMA > 0, PUT_VEGA > 0,
  PROB_EJERCICIO >= 0, PROB_EJERCICIO <= 1
)

cat("\n=== GRIEGAS DE LA PUT ===\n")
cat("Delta:", PUT_DELTA, "\n")
cat("Gamma:", PUT_GAMMA, "\n")
cat("Vega por 1 pp:", PUT_VEGA, "\n")
cat("Probabilidad de ejercicio:", PROB_EJERCICIO, "\n")

# ============================================================
# SECCION 18: BONOS VIGENTES
# ============================================================

# [D5-97] Convertir a data.table y filtrar bonos vigentes
bonos <- as.data.table(copy(bonos_original))
bonos[, vencimiento := as.Date(vencimiento)]

BONOS_VENCIDOS <- sum(bonos$vencimiento <= fecha_val)
bonos <- bonos[vencimiento > fecha_val]
N_BONOS_VIGENTES <- nrow(bonos)

# [D5-98] Validar datos necesarios
stopifnot(
  N_BONOS_VIGENTES > 0,
  all(bonos$vencimiento > fecha_val)
)

# [D5-99] Mostrar bonos vigentes
cat("\n=== BONOS VIGENTES ===\n")
cat("Bonos vencidos:", BONOS_VENCIDOS, "\n")
cat("Bonos vigentes:", N_BONOS_VIGENTES, "\n")
print(bonos)


# ============================================================
# SECCION 19: FLUJOS Y VALORACION DE BONOS CON CURVA NSS
# Regla: cupones hacia atras desde vencimiento, 12/f meses.
# ============================================================

# [D5-100] Construir fechas de pago sin depender de librerias extra
# seq.Date(..., by="-6 months") ancla las fechas al vencimiento.
flujos_bono <- function(b) {
  venc <- as.Date(b$vencimiento)
  f <- as.integer(b$frecuencia)
  meses <- 12L / f
  stopifnot(f > 0, 12L %% f == 0L)
  # Generar calendario hacia atras desde el vencimiento.
  fechas <- seq.Date(from = venc, by = paste0("-", meses, " months"),
                     length.out = 250L)
  fechas <- sort(fechas[fechas > as.Date(fecha_val)])
  if (!length(fechas)) stop("Bono vigente sin flujos futuros: ", b$bono)
  t <- as.numeric(fechas - as.Date(fecha_val)) / 365
  cupon <- as.numeric(b$nominal_usd_mm) * as.numeric(b$cupon_anual_pct) / (100 * f)
  cf <- rep(cupon, length(fechas))
  cf[length(cf)] <- cf[length(cf)] + as.numeric(b$nominal_usd_mm)
  data.frame(bono = b$bono, fecha = fechas, t = t, flujo = cf)
}

# [D5-101] Flujos de todos los bonos vigentes (millones de USD)
FLUJOS_BONOS <- do.call(rbind, lapply(seq_len(nrow(bonos)), function(i)
  flujos_bono(bonos[i, ])))
stopifnot(nrow(FLUJOS_BONOS) > 0, all(FLUJOS_BONOS$t > 0))

# [D5-102] Valor presente al desplazar toda la curva en 'desplazamiento'
valor_bonos_curva <- function(desplazamiento = 0) {
  sum(FLUJOS_BONOS$flujo * exp(-(z_nss(FLUJOS_BONOS$t) + desplazamiento) * FLUJOS_BONOS$t))
}

# [D5-103] Valor base y movimientos de un punto base
h <- 0.0001
VALOR_BONOS <- valor_bonos_curva(0)
VALOR_MENOS_1PB <- valor_bonos_curva(-h)
VALOR_MAS_1PB <- valor_bonos_curva(h)

# [D5-104] Duracion, convexidad y DV01 efectivos
DURACION_MOD <- (VALOR_MENOS_1PB - VALOR_MAS_1PB) / (2 * VALOR_BONOS * h)
CONVEXIDAD <- (VALOR_MAS_1PB + VALOR_MENOS_1PB - 2 * VALOR_BONOS) / (VALOR_BONOS * h^2)
DV01 <- (VALOR_MENOS_1PB - VALOR_MAS_1PB) / 2

# ============================================================
# SECCION 20: SHOCK PARALELO DE TASAS
# ============================================================

# [D5-105] Shock de la pauta, en puntos base convertidos a fraccion
SHOCK_TASAS <- as.numeric(par$shock_pb) / 10000
VALOR_BONOS_SHOCK <- valor_bonos_curva(SHOCK_TASAS)

# [D5-106] Cambios relativos, en fraccion y no porcentaje
CAMBIO_SHOCK_REAL <- VALOR_BONOS_SHOCK / VALOR_BONOS - 1
CAMBIO_SHOCK_DURACION <- -DURACION_MOD * SHOCK_TASAS
CAMBIO_SHOCK_DUR_CONV <- -DURACION_MOD * SHOCK_TASAS +
  0.5 * CONVEXIDAD * SHOCK_TASAS^2

# [D5-107] Validaciones de bonos y shock
stopifnot(all(is.finite(c(VALOR_BONOS, DURACION_MOD, CONVEXIDAD, DV01,
                          CAMBIO_SHOCK_REAL, CAMBIO_SHOCK_DURACION,
                          CAMBIO_SHOCK_DUR_CONV))),
          VALOR_BONOS > 0, DURACION_MOD > 0, CONVEXIDAD > 0, DV01 > 0,
          abs(DV01 - DURACION_MOD * VALOR_BONOS * h) < 1e-7)

cat("\n=== VALORACION Y RIESGO DE BONOS ===\n")
print(data.frame(
  metrica = c("BONOS_VENCIDOS", "N_BONOS_VIGENTES", "VALOR_BONOS",
              "DURACION_MOD", "CONVEXIDAD", "DV01",
              "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"),
  valor = c(BONOS_VENCIDOS, N_BONOS_VIGENTES, VALOR_BONOS,
            DURACION_MOD, CONVEXIDAD, DV01,
            CAMBIO_SHOCK_REAL, CAMBIO_SHOCK_DURACION, CAMBIO_SHOCK_DUR_CONV)
), row.names = FALSE)

# ============================================================
# SECCION 21: CONTRATO DE ENTREGA (35 METRICAS Y 11 INDICADORES)
# Cada variable se calcula en una linea identificable mas arriba.
# ============================================================

# [D5-108] 35 metricas en el orden exacto del verificador
METRICAS_D5 <- c(
  NSS_B0 = NSS_B0,
  NSS_B1 = NSS_B1,
  NSS_B2 = NSS_B2,
  NSS_B3 = NSS_B3,
  NSS_TAU1 = NSS_TAU1,
  NSS_TAU2 = NSS_TAU2,
  NSS_RMSE_PB = NSS_RMSE_PB,
  R_T = R_T,
  N_DIAS_HIST = n,
  Q_DIVIDENDOS = Q_DIVIDENDOS,
  SIGMA_HIST = SIGMA_HIST,
  SIGMA_EWMA = SIGMA_EWMA,
  SIGMA_GARCH_T = SIGMA_GARCH_T,
  BS_PUT = BS_PUT,
  BS_CALL = BS_CALL,
  PARIDAD = PARIDAD,
  BIN_PUT = PUT_BIN_GARCH,
  MC_PUT = unname(MC_GARCH["precio"]),
  MC_SE = unname(MC_GARCH["error"]),
  PUT_DELTA = PUT_DELTA,
  PUT_GAMMA = PUT_GAMMA,
  PUT_VEGA = PUT_VEGA,
  PROB_EJERCICIO = PROB_EJERCICIO,
  BS_PUT_SIGMA_HIST = PUT_BSM_HIST,
  BS_PUT_SIGMA_EWMA = PUT_BSM_EWMA,
  PERDIDA_MAX_CUBIERTA = PERDIDA_MAX_CUBIERTA,
  COLLAR_K_CALL = COLLAR_K_CALL,
  N_BONOS_VIGENTES = N_BONOS_VIGENTES,
  VALOR_BONOS = VALOR_BONOS,
  DURACION_MOD = DURACION_MOD,
  CONVEXIDAD = CONVEXIDAD,
  DV01 = DV01,
  CAMBIO_SHOCK_REAL = CAMBIO_SHOCK_REAL,
  CAMBIO_SHOCK_DURACION = CAMBIO_SHOCK_DURACION,
  CAMBIO_SHOCK_DUR_CONV = CAMBIO_SHOCK_DUR_CONV
)

# [D5-109] 11 indicadores de calidad (descartes y unidades)
CALIDAD_TASAS <- c(
  FILAS_TASAS = filas_tasas,
  FILAS_VERSION_ANTIGUA = filas_version_antigua,
  FILAS_STALE = filas_stale,
  TASAS_USADAS = tasas_usadas,
  TASAS_EN_PORCENTAJE = sum(tasas_limpias$en_porcentaje),
  PLAZOS_EN_DIAS = sum(tasas_limpias$unidad == "dias"),
  PLAZOS_EN_MESES = sum(tasas_limpias$unidad == "meses"),
  TASAS_CONTINUAS = sum(tasas_limpias$convencion == "continua"),
  TASAS_EFECTIVAS = sum(tasas_limpias$convencion == "efectiva_anual"),
  TASAS_NOMINAL_SEMESTRAL = sum(tasas_limpias$convencion == "nominal_semestral"),
  BONOS_VENCIDOS = BONOS_VENCIDOS
)

# [D5-110] Comprobaciones del contrato antes de escribir
stopifnot(length(METRICAS_D5) == 35L, length(CALIDAD_TASAS) == 11L,
          all(is.finite(METRICAS_D5)), all(is.finite(CALIDAD_TASAS)),
          tasas_usadas == filas_tasas - filas_version_antigua - filas_stale,
          N_BONOS_VIGENTES + BONOS_VENCIDOS == nrow(bonos_original))

# [D5-111] Exportar archivos con nombres y columnas exactos
write.csv(data.frame(metrica = names(METRICAS_D5), valor = unname(METRICAS_D5)),
          "resultados_D5.csv", row.names = FALSE, quote = FALSE)
write.csv(data.frame(indicador = names(CALIDAD_TASAS), valor = unname(CALIDAD_TASAS)),
          "calidad_tasas.csv", row.names = FALSE, quote = FALSE)

cat("\n=== ENTREGA D5 ===\n")
cat("resultados_D5.csv:", length(METRICAS_D5), "metricas\n")
cat("calidad_tasas.csv:", length(CALIDAD_TASAS), "indicadores\n")
cat("Archivos creados correctamente.\n")
