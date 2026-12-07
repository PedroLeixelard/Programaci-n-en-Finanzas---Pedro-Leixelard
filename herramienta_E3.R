# ============================================================
# EVALUACION 3 - PROGRAMACION EN FINANZAS
# Pedro Leixelard
# Herramienta integrada D4, D5 y D6
# ============================================================

main <- function() {
  
  library(data.table)
  
  # 1. Argumentos de entrada
  args <- commandArgs(trailingOnly = TRUE)
  
  if (length(args) != 3) {
    stop("Uso: Rscript herramienta_E3.R datos RUT salida")
  }
  
  datos <- normalizePath(args[1], mustWork = TRUE)
  rut <- args[2]
  
  dir.create(args[3], recursive = TRUE,
             showWarnings = FALSE)
  
  salida <- normalizePath(args[3], mustWork = TRUE)
  
  archivo <- grep("^--file=", commandArgs(),
                  value = TRUE)
  
  raiz <- dirname(normalizePath(
    sub("^--file=", "", archivo[1])
  ))
  
  # 2. Seleccionar cartera individual
  
  normalizar_rut <- function(x) {
    toupper(gsub("[^0-9kK]", "", x))
  }
  
  carteras <- fread(file.path(datos, "carteras_E3.csv"))
  
  cartera <- carteras[
    normalizar_rut(carteras$rut) ==
      normalizar_rut(args[2]),
    .(id, peso)
  ]
  
  stopifnot(
    nrow(cartera) == 20,
    !anyDuplicated(cartera$id),
    abs(sum(cartera$peso) - 1) < 1e-6
  )
  
  cat("RUT seleccionado:", rut, "\n")
  cat("Emisores:", nrow(cartera), "\n")
  cat("Suma de pesos:", sum(cartera$peso), "\n")
  
  # 3. Preparar carpeta temporal
  
  trabajo <- tempfile("E3_")
  dir.create(trabajo)
  
  on.exit(unlink(trabajo, recursive = TRUE),
          add = TRUE)
  
  bases <- list.files(
    datos, pattern = "\\.csv$",
    full.names = TRUE
  )
  
  stopifnot(all(file.copy(bases, trabajo)))
  
  fwrite(cartera,
         file.path(trabajo, "cartera.csv"))
  
  scripts <- c("desafio4.R",
               "desafio5.R",
               "desafio6.R")
  
  stopifnot(all(file.exists(
    file.path(raiz, scripts)
  )))
  
  stopifnot(all(file.copy(
    file.path(raiz, scripts), trabajo
  )))
  
  anterior <- getwd()
  on.exit(setwd(anterior), add = TRUE,
          after = FALSE)
  
  setwd(trabajo)
  
  # 4. Ejecutar los tres desafios
  
  ejecutable <- file.path(R.home("bin"), "Rscript")
  
  for (script in scripts) {
    
    cat("\nEjecutando:", script, "\n")
    
    estado <- system2(ejecutable, shQuote(script))
    
    if (estado != 0) {
      stop("Error al ejecutar ", script)
    }
    
    cat("Finalizado:", script, "\n")
  }
  
  # 5. Metricas exigidas por el profesor
  
  m4 <- c(
    "N_DIAS", "RET_ACUM",
    "VAR_HIST", "ES_HIST",
    "VAR_NORMAL", "ES_NORMAL",
    "BT_INCUMPL_HIST", "KUPIEC_PVALOR",
    "CHRIST_PVALOR_CC", "BETA_MERCADO"
  )
  
  m5 <- c(
    "R_T", "Q_DIVIDENDOS", "SIGMA_HIST",
    "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
    "VALOR_BONOS", "DURACION_MOD",
    "CONVEXIDAD", "CAMBIO_SHOCK_REAL"
  )
  
  m6 <- c(
    "T_CLASICO", "T_NW", "ALFA_ANUAL",
    "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA",
    "QLIKE_HIST", "QLIKE_EWMA",
    "QLIKE_GARCH", "MEJOR_MODELO"
  )
  
  # 6. Recuperar resultados
  
  extraer <- function(archivo, metricas) {
    
    x <- fread(archivo)
    
    stopifnot(all(c("metrica", "valor") %in% names(x)))
    
    posiciones <- match(metricas, x$metrica)
    
    if (anyNA(posiciones)) {
      stop("Metricas faltantes en ", archivo, ": ",
           paste(metricas[is.na(posiciones)],
                 collapse = ", "))
    }
    
    data.table(
      metrica = metricas,
      valor = as.numeric(x$valor[posiciones])
    )
  }
  
file.copy(list.files(pattern = "^(riesgo|backtest|resultados|calidad).*\\.csv$"), salida, overwrite = TRUE)
  r4 <- extraer("riesgo.csv", m4)
  r5 <- extraer("resultados_D5.csv", m5)
  r6 <- extraer("resultados_D6.csv", m6)
  
  resultados <- rbindlist(list(r4, r5, r6))
  
  # 7. Validaciones finales
  
  stopifnot(
    nrow(resultados) == 30,
    !anyDuplicated(resultados$metrica),
    all(is.finite(resultados$valor))
  )
  
  # 8. Guardar resultados
  
  fwrite(resultados,
         file.path(salida, "resultados_E3.csv"))
  
  adicionales <- list.files(
    pattern = "^(resultados|calidad|backtesting).*\\.csv$",
    full.names = TRUE
  )
  
  file.copy(adicionales, salida, overwrite = TRUE)
  
  print(resultados, nrows = 30)
  
  cat("\nFIN EVALUACION 3\n")
  cat("Resultados guardados en:", salida, "\n")
}

main()
