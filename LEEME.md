# Evaluación 3 -- Programación en Finanzas

**Autor:** Pedro Leixelard

## Objetivo

La herramienta integra los desafíos 4, 5 y 6 para medir el riesgo de
mercado, evaluar coberturas y riesgo de tasas, analizar el desempeño
ajustado por riesgo y comparar pronósticos de volatilidad.

## Requisitos

R (probado en R 4.6.0) y el paquete data.table. Instalar una vez desde
R:

``` r
install.packages("data.table")
```

Rscript debe estar disponible en la terminal (PATH).

## Ejecución

Mantener herramienta_E3.R, desafio4.R, desafio5.R y desafio6.R juntos en
la raíz del repositorio. Extraer la base oficial en la carpeta base_E3,
junto a los scripts. Los datos no se incluyen en el repositorio.

Desde una terminal ubicada en la raíz, ejecutar:

``` sh
Rscript herramienta_E3.R base_E3 21651131-K salida_E3
```

Se puede sustituir el RUT por otro presente en carteras_E3.csv. La
herramienta selecciona sus 20 emisores, verifica los pesos, copia los
datos a una carpeta temporal y ejecuta los tres módulos.

## Salidas

La carpeta salida_E3 contiene resultados_E3.csv, con las 30 métricas
oficiales en las columnas metrica y valor, y archivos auxiliares de
riesgo, backtesting, resultados y calidad de datos.

## Verificación

Se verificó la selección de 20 emisores y la suma de pesos igual a uno.
El validador oficial aprobó sus 15 comprobaciones tanto con mi RUT como
con otro RUT de la base; ambas ejecuciones tardaron 8 segundos. Se
comprobó el orden de las métricas, su formato numérico y las condiciones
financieras básicas. Esto no garantiza coincidencia numérica con la
pauta ni sustituye una auditoría independiente.

## Limitaciones

Los resultados dependen de la calidad de los datos, los supuestos de los
modelos y el período analizado. Los pronósticos históricos pueden fallar
ante cambios de régimen. No se ha comprobado la ejecución en otro
computador.

## Uso de IA

Utilicé ChatGPT para apoyar la adaptación e integración de los scripts,
diagnosticar errores, interpretar resultados y redactar la documentación
y el memo. Ejecuté las pruebas en RStudio y revisé las salidas. El
registro de prompts detalla las verificaciones realizadas.
