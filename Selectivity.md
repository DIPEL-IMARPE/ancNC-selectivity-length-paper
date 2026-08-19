Selectividad por Talla de Anchoveta — Paper
================
Andrea Gonzales
2026-08-19

Este documento resume, script por script, del repositorio
ancNC-selectivity-length-paper. Los códigos abarcan desde la estimación
de L50/SR, evolución temporal, puntos de quiebre y regímenes,
comparación por tipo de flota, y la correlación con el Índice Costero El
Niño (ICEN).

------------------------------------------------------------------------

## Índice

| Sección | Script(s) |
|----|----|
| [1. Ponderación de la captura](#1-ponderación-de-la-captura) | `1_catch_getdata_ponder.R` |
| [2. Enlace crucero–pesquería](#2-enlace-crucero–pesquería) | `2.1`, `2.2` |
| [3. Construcción de la base de selectividad](#3-construcción-de-la-base-de-selectividad) | `3.1`, `3.2` |
| [4. Estimación de L50 y SR](#4-estimación-de-l50-y-sr-por-crucero) | `4_selectivity_getpar_logistic.R` |
| [5. Series temporales y tendencia](#5-series-temporales-y-tendencia) | `5.1`, `5.2` |
| [6. Puntos de quiebre, regímenes y prueba de Chow](#6-puntos-de-quiebre-regímenes-y-prueba-de-chow) | `6.1`–`6.4` |
| [7. Variación intraanual](#7-variación-intraanual) | `7.1` |
| [8. Análisis por tipo de flota](#8-análisis-por-tipo-de-flota) | `8.1`, `8.2` |
| [9. Correlación con el ICEN](#9-correlación-con-el-icen) | `9_ICEN.R` |

------------------------------------------------------------------------

## 1. Ponderación de la captura

### `1_catch_getdata_ponder.R`

Expande la frecuencia por talla de la captura cruda a la captura real
reportada, fila por fila, usando la relación longitud-peso
(`W = a·talla^b`, función `weighing()` de `functions.R`).

**Entrada/Salida:** `input/raw-catch-length-2302.csv` (se lee y se
sobrescribe con las frecuencias ya ponderadas)

------------------------------------------------------------------------

## 2. Enlace crucero–pesquería

### `2.1_survey_proyec_to_catch.R`

Proyecta la abundancia por talla de un crucero hacia el mes de interés
(método POPE, paquete `popeProjection`) cuando el crucero no cae justo
en la fecha que se necesita comparar contra la captura.

- Para cada crucero en `tabla_proyecciones.csv`: extrae la captura por
  talla del mes objetivo (`CaL_calMonth_1964.25-2025.00.csv`) y la
  abundancia por talla del crucero
  (`anchovetaNC-baseTallas-Ver24-12-14.csv`).
- Proyecta con `k = 0.84`, `Linf = 20.59` y mortalidad natural
  escalonada por tramo de talla.

**Entradas:** `input/tabla_proyecciones.csv`,
`input/anchovetaNC-baseTallas-Ver24-12-14.csv`,
`input/CaL_calMonth_1964.25-2025.00.csv` **Salida:**
`output/data/R2_cruceros_proyecciones.csv`

### `2.2_Union_bases.R`

Construye una tabla única de abundancia-a-la-talla combinando cruceros
“reales” y “proyectados” (marcados con `*` en la tabla de match), según
`tabla_match_selectivity.xlsx` (`filtro == 1`).

**Entradas:** `input/tabla_match_selectivity.xlsx`,
`input/anchovetaNC-baseTallas-Ver24-12-14.csv`,
`output/data/R2_cruceros_proyecciones.csv` **Salida:**
`output/data/in2-AbundanceAtSize.xlsx`

------------------------------------------------------------------------

## 3. Construcción de la base de selectividad

### `3.1_selectivity_data.R`

Vincula, para cada crucero/temporada marcado como usable
(`USE == TRUE`), la abundancia del crucero con la composición de tallas
de la captura observada en el mismo periodo, en una tabla larga alineada
por talla. Marca con un flag `proyec` los cruceros que vinieron de una
proyección (Sección 2.1). Grafica la distribución suavizada de crucero
vs. captura como control visual.

**Entradas:** `input/tabla_match_selectivity.xlsx`,
`input/raw-catch-length-2302.xlsx`,
`output/data/in2-AbundanceAtSize.xlsx` **Salidas:**
`output/data/R3_data_selectivity.xlsx`,
`output/figures/R3_data_selectivity.png`

### `3.2_getpar_init_logistic.R`

Calcula, para cada crucero, valores iniciales de L50 y SR (mediana
ponderada del ratio captura/abundancia por talla, refinada con un
`nls()` preliminar), para que el optimizador de la Sección 4 arranque
cerca de la solución.

**Entrada:** `output/data/R3_data_selectivity.xlsx` **Salida:**
`output/data/par_init_logistic.csv`

------------------------------------------------------------------------

## 4. Estimación de L50 y SR por crucero

### `4_selectivity_getpar_logistic.R`

**El script central.** Ajusta, para cada crucero, la curva de
selectividad logística (L50, SR) por máxima verosimilitud multinomial,
con optimización en dos etapas (`nloptr` global + local, verificado con
`optim`), intervalos de confianza (Wald vía Hessiana, o perfil de
verosimilitud si la Hessiana falla), métricas de bondad de ajuste (AIC,
BIC, R², pseudo-R², RMSE), y una bandera de calidad (`fit_comment`/
`review_level`: `ok`/`review`/`critical`) que usan todos los scripts
posteriores para filtrar ajustes confiables.

**Entradas:** `output/data/R3_data_selectivity.xlsx`,
`output/data/par_init_logistic.csv` **Salidas:**
`output/data/R4_pars_selec_anc_temporada_logistic.xlsx`,
`output/figures/R4_nloptr/Result_*.rds`,
`output/figures/R4_nloptr/Convergence_*.png`,
`output/figures/Selectivity_par_final.png`

------------------------------------------------------------------------

## 5. Series temporales y tendencia

### `5.1_grafica_series_de_tiempo.R`

Grafica la evolución de L50 y SR en 3 series paralelas (completa, solo
temporada I, solo temporada II) con bandas de confianza al 95%, marcando
con asterisco los ajustes que no quedaron `"OK"`.

**Entrada:** `output/data/R4_pars_selec_anc_temporada_logistic.xlsx`
**Salida:** `output/figures/Evolución_parametros1.png`

### `5.2_tendencia.R`

Descompone L50 y SR como series bianuales (`decompose()`) y ajusta un
*smoothing spline* con banda de confianza por bootstrap de residuos a la
tendencia.

**Entrada:** `output/data/R4_pars_selec_anc_temporada_logistic.xlsx`
**Salida:** `output/figures/tendencia_param.png`

------------------------------------------------------------------------

## 6. Puntos de quiebre, regímenes y prueba de Chow

### `6.1_Final_changepoint_L50.R` / `6.2_Final_changepoint_SR.R`

Aplican 4 métodos independientes de detección de puntos de quiebre a la
serie de L50 (6.1) y de SR (6.2): `strucchange::breakpoints` (óptimo
BIC), `Rbeast::beast` (bayesiano de cambios abruptos), `mcp` (regresión
bayesiana multi-segmento) y `rpart`/`tree` (árbol de regresión).
Consolidan los años de quiebre detectados por cada método.

**Entrada:** `output/data/R4_pars_selec_anc_temporada_logistic.xlsx`
**Salidas:** `output/data/resultados_changepoints_L50.xlsx`,
`output/data/resultados_changepoints_SR.xlsx`

### `6.3_chow.R`

Corre la prueba de Chow (`strucchange::sctest`) en cada año de quiebre
detectado (más 2 años candidatos añadidos manualmente), para L50 y para
SR, confirmando estadísticamente si hay un cambio estructural real en
cada punto.

**Entradas:** `output/data/R4_pars_selec_anc_temporada_logistic.xlsx`,
`output/data/resultados_changepoints_L50.xlsx`,
`output/data/resultados_changepoints_SR.xlsx` **Salida:**
`output/data/chow_resultados.xlsx`

### `6.4_grafica_regimen.R`

Define manualmente 3 regímenes para L50 (1996-2001, 2002-2016.75,
2017-2024) y 3 para SR (1996-2003, 2004-2017.75, 2018-2024), y arma una
figura de 4 paneles (2×2):

- **A)** Serie temporal de L50 con líneas verticales en los años de
  quiebre y segmentos horizontales marcando los regímenes.
- **B)** Violín + boxplot de L50 por régimen.
- **C)** Lo mismo que A) pero para SR.
- **D)** Lo mismo que B) pero para SR.

**Entradas:** `output/data/resultados_changepoints_L50.xlsx`,
`output/data/resultados_changepoints_SR.xlsx`,
`output/data/R4_pars_selec_anc_temporada_logistic.xlsx` **Salida:**
`output/figures/Figura_combinada_AB.png`

------------------------------------------------------------------------

## 7. Variación intraanual

### `7.1_var_intraanual.R`

Analiza si hay diferencia sistemática entre temporada I (verano) y
temporada II (invierno) dentro de cada régimen de largo plazo,
estandarizando L50 y SR para remover el efecto del régimen. Pruebas de
Shapiro-Wilk, Levene y Wilcoxon pareado (global y por régimen).

**Entrada:** `output/data/R4_pars_selec_anc_temporada_logistic.xlsx`
**Salida:** `output/figures/Boxplot_temporadas.png`

------------------------------------------------------------------------

## 8. Análisis por tipo de flota

### `8.1_tipo_flota.R`

Compara la distribución de tallas del crucero contra la captura,
separando la captura por tipo de flota (acero vs. madera), para 5
cruceros recientes específicos (2023-II a 2025-II).

**Entradas:** `input/flota/data_pond_Flota_dia_*.csv` (5 archivos),
`input/flota/boot-*-N&B.csv` (2 archivos),
`output/data/in2-AbundanceAtSize.xlsx` **Salidas:**
`output/data/Data_flota.xlsx`, `output/figures/Tipo_flota.png`

### `8.2_par_flota.R`

Ajusta un par (L50, SR) **global por tipo de flota** (uno para acero,
uno para madera), combinando la verosimilitud de todos los cruceros de
`Data_flota.xlsx` en una sola optimización conjunta por flota (misma
lógica de dos etapas + Hessiana que el script 4). Simula 1000 valores
por flota para comparar ambas con violín + boxplot.

**Entrada:** `output/data/Data_flota.xlsx` **Salidas:**
`output/data/R5_pars_selec_anc_global.xlsx`,
`output/figures/Comp_flota.png`

------------------------------------------------------------------------

## 9. Correlación con el ICEN

### `9_ICEN.R`

Evalúa si el Índice Costero El Niño (ICEN) explica la variabilidad de
L50 y SR, estandarizados por régimen (igual que en la Sección 7),
incluyendo el efecto con distintos rezagos (*lags*) de 1 a 6 meses.

- Lee `input/ICEN.txt` (columnas `yy`, `mm`, `ICEN`) y genera 6 columnas
  rezagadas (`ICEN_lag1` a `ICEN_lag6`) con `dplyr::lag()`.
- Cruza cada registro de L50/SR (por año-mes) con el valor de ICEN de
  ese mes y de cada uno de sus rezagos.
- Clasifica el ICEN en **8 categorías** estándar (cálido extremo/fuerte/
  moderado/débil, neutro, frío débil/moderado/fuerte, según los umbrales
  oficiales) y también en una versión simplificada de **3 categorías**
  (cálido/neutro/frío), tanto para el valor contemporáneo como para cada
  rezago.
- Grafica violín + boxplot de L50 (y de SR) por categoría de ICEN,
  contemporáneo y por cada rezago de 1 a 6 meses.
- Pruebas estadísticas: ANOVA de `est_L50` contra cada variable
  categórica de ICEN (con ajuste de p-valor Benjamini-Hochberg);
  Kruskal-Wallis para `est_SR` (por no cumplir supuesto de normalidad);
  regresión lineal de `est_L50` contra el ICEN continuo (y cada rezago);
  correlación de Spearman de `est_SR` contra el ICEN continuo (y cada
  rezago).

**Entradas:** `output/data/R4_pars_selec_anc_temporada_logistic.xlsx`,
`input/ICEN.txt` **Salida:** `output/figures/ICEN_L50_SR.png`

------------------------------------------------------------------------

## Notas metodológicas clave

- **Curva logística:**
  `Selectividad(talla) = 1 / (1 + exp((L50·ln3/SR) − (talla·ln3/SR)))`.
- **Filtro de calidad universal:** todos los scripts posteriores a la
  Sección 4 filtran `fit_comment == "OK"` (o
  `review_level != "critical"`) antes de analizar.
- **Estandarización por régimen** (Secciones 7 y 9): L50 se estandariza
  como z-score respecto a la media del régimen; SR respecto a la mediana
  y rango intercuartílico del régimen — esto separa el efecto estacional
  (I vs. II) o ambiental (ICEN) del efecto del régimen de largo plazo,
  que ya se sabe que domina la variabilidad de ambos parámetros.
