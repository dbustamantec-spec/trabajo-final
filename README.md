https://github.com/dbustamantec-spec/trabajo-final.git

# README - Trabajo final - Series de Tiempo

**Pronóstico de casos confirmados de dengue en Colombia (2015-2025) con modelos SARIMA**

Series de Tiempos (3009297). 

Departamento de Estadística, Universidad Nacional de Colombia, sede Medellín. 

Docente: Juan Pablo Valencia Arango.

| Integrantes |
| --- |
| Andrés Felipe López Díaz |
| Viviana Astrid León Oróstegui |
| Daniel Bustamante Cortés |

**¿Qué hizo cada uno?**: De forma general, cada uno de nosotros tuvo participación en la mayoría de los puntos, intentando hacer un trabajo más en equipo que de repartición de trabajo, sin embargo algunos nos enfocamos más en algunos puntos que el resto de los integrantes. Viviana tuvó una mayor participación en el desarrollo del marco teórico, Andrés en algunas interpretaciones y construcciones de pruebas de hipótesis y Daniel también en algunas interpretaciones, creación de la base de datos y gestión bibliográfica fuera del marco teórico. 

## La pregunta y la respuesta del prbolema

**Pregunta:** ¿qué tanto mejora un modelo SARIMA el pronóstico mensual de casos confirmados de dengue en Colombia a seis meses, medido con MASE y RMSE, frente a medias estacionales, un referente ingenuo y suavizamiento exponencial, para la planificación de personal y recursos de la Dirección de Epidemiología y Demografía del Ministerio de Salud y Protección Social?

**Respuesta:** a seis meses no mejora. El SARIMA(1,1,0)(1,0,1)₁₂ solo es el mejor a un mes, sin diferencia distinguible del ruido muestral, y a seis meses es el de mayor error de los cuatro métodos. 

## Qué contiene el repositorio

| Archivo | Contenido |
| --- | --- |
| `README.md` | Descripción del repositorio, cómo se corre, resumen de resultados, tabla de herramientas y declaración de uso de IA |
| `.gitignore` | Excluye `.Rproj.user`, `.Rhistory`, `.RData`, `.Ruserdata`, `.Rprofile` y la carpeta `renv/` |
| `trabajo-final.Rproj` | Proyecto de RStudio (define la raíz del repositorio para `here()`) |
| `renv.lock` | Entorno declarado con `renv` |
| `datos/crudos/IMPORTANTE` | Nota que explica por qué no se incluyen las bases crudas de Sivigila y de dónde descargarlas |
| `datos/procesados/serie_dengue_2015_2025.csv` | Serie mensual de casos confirmados (132 observaciones, enero de 2015 a diciembre de 2025), producida por `R/01-limpieza.R` |
| `R/00-correr_todo.R` | Carga los paquetes y ejecuta en orden los demás scripts de `R/`. Usa rutas relativas a `informe/`, por lo que se invoca desde el informe |
| `R/01-limpieza.R` | Código (comentado, porque las bases crudas no están en el repositorio) que lee los archivos anuales de Sivigila, filtra los casos confirmados (por laboratorio o por nexo epidemiológico), cuenta por mes y guarda el CSV procesado |
| `R/02-tabla_comparativa_literatura.R` | `tabla_comp_lit()`: tabla comparativa de las fuentes de la revisión de literatura |
| `R/03-graficas.R` | `graficas()` y `graficas_dif()`: serie, ACF y PACF |
| `R/04-transformacion.R` | `bc_trans()`: perfil de Box y Cox con intervalo de confianza para λ |
| `R/05-diferenciacion.R` | `diferenciar()` y `bc_dif()`: diferencias regular y estacional y sugerencia de d y D con `ndiffs()` y `nsdiffs()` |
| `R/06-intercepto.R` | `constante()`: decisión sobre incluir o no constante en el modelo diferenciado |
| `R/07-candidatos.R` | `grid_candidatos()`, `tabla_candidatos()` y `comparar_candidatos()`: rejilla declarada de 24 especificaciones y sus criterios de información (AIC, BIC, SBC) sobre una muestra común |
| `R/08-diagnosticos.R` | `validar_sarima()`: estimación por máxima verosimilitud, tabla de coeficientes, prueba de Ljung-Box, normalidad y sobreajuste |
| `R/09-origen_movil.R` | `validacion_origen_movil()` y `dm_origen_movil()`: origen móvil con ventana creciente o deslizante, MASE y RMSE por horizonte, cobertura empírica al 80 y 95 % y prueba de Diebold y Mariano |
| `R/10-entrenamiento.R` | `n_inicio_origen_movil()` y `elegir_modelo()`: tamaño del primer entrenamiento y regla de selección con compuerta de estabilidad |
| `informe/trabajo-final.qmd` | Documento fuente en Quarto |
| `informe/trabajo-final.html` | Documento renderizado |
| `informe/referencias.bib` | Bibliografía |

## Cómo se corre

**Paquetes** (los que carga `R/00-correr_todo.R` y los scripts de `R/`):

| Paquete | Uso |
| --- | --- |
| forecast | `ndiffs()`, `nsdiffs()`, `ggAcf()`, `ggPacf()` y `dm.test()` |
| fable, fabletools, tsibble, feasts | Modelos del origen móvil (`ARIMA`, `ETS`, `TSLM`, `NAIVE`), cortes con `stretch_tsibble()` y `slide_tsibble()` |
| tseries | `adf.test()`, `pp.test()`, `kpss.test()` y `jarque.bera.test()` |
| TSA | Tabla EACF |
| urca | Pruebas de raíz unitaria |
| tidyverse, lubridate, tibble, readxl | Manejo de datos y lectura de las bases de Sivigila |
| ggfortify, patchwork | Gráficos |
| kableExtra, knitr, rmarkdown | Tablas e informe |
| here | Rutas relativas a la raíz del proyecto |


Instalación y ejecución, desde la raíz del repositorio, abriendo antes `trabajo-final.Rproj`:

```r
install.packages(c("forecast", "tidyverse", "readxl", "ggfortify", "patchwork",
                   "urca", "TSA", "tseries", "here", "lubridate", "kableExtra",
                   "fable", "fabletools", "tsibble", "feasts", "knitr", "rmarkdown"))
```

```bash
quarto render informe/trabajo-final.qmd
```



**Datos.** El CSV procesado está en `datos/procesados/` y es lo único que necesita el informe. Las bases crudas de Sivigila (un archivo por año) no se incluyen porque una de ellas supera el tamaño máximo que admite GitHub; se descargan de <https://portalsivigila.ins.gov.co/Paginas/Buscador.aspx> y el código de `R/01-limpieza.R` las lee y las convierte en el CSV.

**Tiempo de ejecución observado:** 2:30.66

**Aleatoriedad.** El código entregado no usa procesos aleatorios (no hay simulación ni remuestreo), por lo que no requiere fijar semilla.


## Resumen de resultados

**Protocolo de especificación.** λ, los órdenes de diferenciación, la constante y la selección del modelo se determinaron solo con los primeros 96 meses (enero de 2015 a diciembre de 2022), que son la muestra de entrenamiento del primer origen de la validación. Se compararon 24 especificaciones (6 estructuras regulares por 4 estacionales). Entre las que pasan una compuerta de estabilidad (convergencia, |coeficiente| < 0,95 y raíces fuera del círculo unitario) se eligió el menor SBC, con empate técnico a 2 puntos resuelto por parsimonia.

| λ | d | D | Constante | Modelo elegido | SBC (entrenamiento) |
| --- | --- | --- | --- | --- | --- |
| 0 (logaritmo; λ̂ = 0,03 con IC al 95 % de −0,12 a 0,19) | 1 | 0 | No | SARIMA(1,1,0)(1,0,1)₁₂ | −234,11 |

**Validación de origen móvil.** K = 31 orígenes (primer entrenamiento de 96 meses, objetivos de enero de 2023 a diciembre de 2025), ventana creciente. Cada celda es MASE / RMSE.

| h | SARIMA | SES | Ingenuo | Medias estacionales |
| --- | --- | --- | --- | --- |
| 1 | 0,389 / 1998 | 0,410 / 2107 | 0,498 / 2299 | 2,557 / 11435 |
| 2 | 0,839 / 4233 | 0,777 / 4016 | 0,897 / 4066 | 2,597 / 11428 |
| 3 | 1,395 / 6872 | 1,216 / 6268 | 1,277 / 5698 | 2,646 / 11425 |
| 4 | 1,909 / 9843 | 1,680 / 8621 | 1,634 / 7073 | 2,685 / 11419 |
| 5 | 2,464 / 12815 | 2,149 / 11124 | 1,969 / 8216 | 2,713 / 11411 |
| 6 | 3,056 / 15808 | 2,636 / 13487 | 2,269 / 9088 | 2,719 / 11386 |

**Prueba de Diebold y Mariano** (pérdida absoluta escalada, corregida por horizonte, 18 contrastes por alternativa): el SARIMA supera a las medias estacionales a uno y dos meses (p < 0,001 y p = 0,002; ambas resisten la corrección de Bonferroni, umbral 0,0028). Frente a SES y al ingenuo no hay diferencia distinguible del ruido muestral en ningún horizonte.

**Cobertura empírica** de los intervalos del SARIMA: entre 0,81 y 0,97 al 80 % y entre 0,97 y 1,00 al 95 %. Los intervalos del ingenuo subcubren (entre 0,16 y 0,48 al 80 %).

**Sensibilidad.** Con ventana deslizante de 96 meses el orden de los métodos y las conclusiones de Diebold y Mariano no cambian. Al excluir los objetivos de 2024 (n = 19 orígenes por horizonte) los errores se reducen casi a la mitad (RMSE del SARIMA a seis meses de 15808 a 7831), pero el SARIMA sigue por detrás del ingenuo a seis meses (MASE 1,50 frente a 1,27).

## Tabla de herramientas

Una fila por cada función de paquete que interviene en una decisión del análisis.

| Función | Qué calcula | Argumentos fijados | Decisión que informa |
| --- | --- | --- | --- |
| `forecast::ndiffs()` y `forecast::nsdiffs()` (en `bc_dif()`) | Número de diferencias regulares y estacionales sugerido, con la prueba KPSS | `D` limitado a 1 y `d` limitado a 2 − D; `ndiffs()` se aplica después de la diferencia estacional | Punto de partida para d y D. Sobre el entrenamiento sugirieron d = 0 y D = 0, y la decisión final (d = 1, D = 0) se tomó con la ACF, ADF y PP, y se explica en el informe |
| `tseries::adf.test()`, `pp.test()` y `kpss.test()` | Pruebas de raíz unitaria y de estacionariedad | `alternative = "stationary"` en ADF y PP; `null = "Level"` en KPSS | Orden de integración |
| `TSA::eacf()` | Tabla EACF de la serie diferenciada | Valores por defecto de la función | Candidatos para la parte regular |
| `stats::arima()` con `method = "CSS"` (en `tabla_candidatos()`) | Estimación por mínimos cuadrados condicionales de cada candidato sobre la serie diferenciada | `order = c(p, 0, q)`, `include.mean = FALSE`, `n.cond` común a todos los candidatos | AIC, BIC y SBC sobre una muestra efectiva común, que es lo que permite compararlos |
| `stats::arima()` con `method = "ML"` (en `elegir_modelo()` y `validar_sarima()`) | Máxima verosimilitud exacta del SARIMA sobre la serie transformada | `order = c(p, d, q)`, `seasonal` con `period = 12`, `include.mean = FALSE`, `maxit = 1000` | Compuerta de estabilidad (convergencia, coeficientes y raíces), tabla de coeficientes y residuos del diagnóstico |
| `stats::Box.test()` y `tseries::jarque.bera.test()` | Prueba de Ljung y Box y prueba de normalidad de los residuos | Ljung-Box con rezagos K = 12, 24 y 36 y `fitdf = p + q + P + Q` | Diagnóstico del modelo elegido |
| `tsibble::stretch_tsibble()` y `tsibble::slide_tsibble()` | Cortes de entrenamiento del origen móvil | `.init` = 96 meses, `.step = 1`; creciente con `stretch`, deslizante con `slide` | Ventana creciente y análisis de sensibilidad |
| `fable::ARIMA()`, `fable::ETS()`, `fable::TSLM()` y `fable::NAIVE()` (vía `fabletools::model()`) | Los cuatro métodos que se comparan en cada corte | SARIMA con la especificación elegida sobre `log(value)` y sin constante; suavizamiento exponencial sobre `log(value)`; medias estacionales con `value ~ season()`; ingenuo sobre `value` | Pronósticos puntuales e intervalos de los cuatro métodos |
| `forecast::dm.test()` (en `dm_origen_movil()`) | Prueba de Diebold y Mariano | `power = 1` sobre los errores divididos por el escalador del MASE de cada corte; `h` igual al horizonte; `alternative = "less"` y `"greater"` | Si la diferencia de precisión se distingue del ruido muestral |

## Declaración de uso de IA

Se usó Claude (Anthropic) como asistente durante el trabajo.

| Herramienta | Tarea | Alcance |
| --- | --- | --- |
| Claude | Código | Protocolo de selección con la muestra de entrenamiento (`grid_candidatos()`, `tabla_candidatos()`, `elegir_modelo()` y `n_inicio_origen_movil()`), cambios a `validacion_origen_movil()` (λ como argumento y sin especificación por defecto) y a `dm_origen_movil()` (pérdida absoluta escalada) y orientación para sustituir el referente de suavizamiento exponencial y correr la ventana deslizante |
| Claude | Redacción | Borradores de párrafos de la sección de Validación |
| Claude | Revisión | Lectura de la sección de Validación contra la guía del trabajo, detectando cifras desactualizadas y descripciones que no correspondían al código |
| Claude | Documentación | Este README |


- **Lo que se recibió:** código en R, textos de interpretación y tablas de resultados.
- **Lo que no hizo la herramienta:** ejecutar el código. Todas las salidas (tablas, gráficos y valores p) provienen de ejecuciones del equipo en R.
- **Lo que se verificó por cuenta propia:** el código se ejecutó completo en una instalación limpia de R 4.3.3, y las salidas se contrastaron con `arima()` . Las interpretaciones se revisaron contra los gráficos y las tablas del informe. Si se pedía algún tipo de conclusión no se copió y pego, se entendió y se complemento con lo analizado en el punto.

