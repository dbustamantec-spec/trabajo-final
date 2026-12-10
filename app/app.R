library(shiny)
library(ggplot2)
library(here)

source(here("R", "04-transformacion.R"))   # bc_trans()
source(here("R", "07-candidatos.R"))       # grid_candidatos(), tabla_candidatos()
source(here("R", "10-entrenamiento.R"))    # elegir_modelo()

# --- Constantes (cambiar aquí si cambia la especificación del informe) --------
ESPEC_INFORME <- list(lambda = 0, orden = c(1, 1, 0), estacional = c(1, 0, 1))
D_DIF       <- 1    # d usado en el modo "seleccion" (decisión del informe)
D_EST       <- 0    # D usado en el modo "seleccion" (decisión del informe)
H_VALIDADO  <- 6    # horizonte máximo validado en el informe
N_MIN       <- 96   # mínimo de meses para estimar (tamaño del primer entrenamiento)
MESES <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
           "agosto", "septiembre", "octubre", "noviembre", "diciembre")

# --- Datos ---------------------------------------------------------------------
datos <- read.csv(here("datos", "procesados", "serie_dengue_2015_2025.csv"))
datos$mes <- as.Date(datos$mes)

# Errores fuera de muestra del informe (se guardan desde el .qmd con
# write.csv(om$metricas, ...); ver el README). Si no existe, la app funciona
# igual, pero sin la referencia de error.
ruta_metricas <- here("datos", "procesados", "metricas_origen_movil.csv")
metricas_ref  <- if (file.exists(ruta_metricas)) read.csv(ruta_metricas) else NULL

# --- Funciones auxiliares ---------------------------------------------------------
fmt_mes <- function(d) paste(MESES[as.integer(format(d, "%m"))], format(d, "%Y"))
fmt_num <- function(x) formatC(round(x), format = "d", big.mark = " ")

transformar <- function(x, lambda) {
  if (lambda == 0) log(x) else (x^lambda - 1) / lambda
}

# Media a la escala original con ajuste por sesgo (como el .mean de fable)
destransformar <- function(mu, se, lambda) {
  if (lambda == 0) return(exp(mu + se^2 / 2))
  f   <- pmax(lambda * mu + 1, 0)^(1 / lambda)
  f2  <- (1 - lambda) * pmax(lambda * mu + 1, 0)^(1 / lambda - 2)
  f + 0.5 * f2 * se^2
}

# Cuantil a la escala original (transformación monótona creciente)
cuantil_orig <- function(mu, se, lambda, z) {
  y <- mu + z * se
  if (lambda == 0) exp(y) else pmax(lambda * y + 1, 0)^(1 / lambda)
}

estimar_pronostico <- function(corte, h, modo = c("fijo", "seleccion")) {
  modo <- match.arg(modo)
  n <- which(datos$mes == corte)
  stopifnot(length(n) == 1, n >= N_MIN)
  y <- ts(datos$casos_confirmados[seq_len(n)], start = c(2015, 1), frequency = 12)

  sel <- NULL
  if (modo == "fijo") {
    lambda     <- ESPEC_INFORME$lambda
    orden      <- ESPEC_INFORME$orden
    estacional <- ESPEC_INFORME$estacional
  } else {
    bc     <- bc_trans(y)
    lambda <- if (bc$G0 <= qchisq(0.95, 1)) 0 else bc$lambda
    z      <- transformar(y, lambda)
    w      <- diff(z, differences = D_DIF)
    tab    <- suppressWarnings(
      tabla_candidatos(w, d = D_DIF, D = D_EST, candidatos = grid_candidatos()))
    sel        <- suppressWarnings(elegir_modelo(tab, z = z, d = D_DIF, D = D_EST))
    orden      <- sel$orden
    estacional <- sel$estacional
  }

  z   <- transformar(y, lambda)
  fit <- suppressWarnings(
    arima(z, order = orden, seasonal = list(order = estacional, period = 12),
          include.mean = FALSE, method = "ML", optim.control = list(maxit = 1000)))
  pr  <- predict(fit, n.ahead = h)
  mu  <- as.numeric(pr$pred)
  se  <- as.numeric(pr$se)

  fechas <- seq(corte, by = "month", length.out = h + 1)[-1]
  z80 <- qnorm(0.90); z95 <- qnorm(0.975)
  pron <- data.frame(
    horizonte  = seq_len(h),
    fecha      = fechas,
    pronostico = destransformar(mu, se, lambda),
    lo80 = cuantil_orig(mu, se, lambda, -z80), hi80 = cuantil_orig(mu, se, lambda, z80),
    lo95 = cuantil_orig(mu, se, lambda, -z95), hi95 = cuantil_orig(mu, se, lambda, z95),
    observado  = datos$casos_confirmados[match(fechas, datos$mes)]
  )

  list(pron = pron, n = n, corte = corte, h = h, modo = modo, lambda = lambda,
       orden = orden, estacional = estacional, converge = fit$code == 0, sel = sel)
}

nombre_modelo <- function(r) {
  sprintf("SARIMA(%d,%d,%d)(%d,%d,%d)[12]", r$orden[1], r$orden[2], r$orden[3],
          r$estacional[1], r$estacional[2], r$estacional[3])
}

grafico_pronostico <- function(r, ventana_meses = 60) {
  desde <- max(1, r$n - ventana_meses + 1)
  hist  <- data.frame(fecha = datos$mes[desde:r$n],
                      casos = datos$casos_confirmados[desde:r$n])
  p     <- r$pron
  obs   <- p[!is.na(p$observado), ]
  p_lin <- rbind(data.frame(fecha = hist$fecha[nrow(hist)], pronostico = hist$casos[nrow(hist)]),
                 p[, c("fecha", "pronostico")])
  ggplot() +
    geom_ribbon(data = p, aes(fecha, ymin = lo95, ymax = hi95), fill = "steelblue", alpha = 0.20) +
    geom_ribbon(data = p, aes(fecha, ymin = lo80, ymax = hi80), fill = "steelblue", alpha = 0.35) +
    geom_line(data = hist, aes(fecha, casos), color = "grey30", linewidth = 0.9) +
    geom_line(data = p_lin, aes(fecha, pronostico), color = "steelblue4", linewidth = 1) +
    geom_point(data = p, aes(fecha, pronostico), color = "steelblue4", size = 2) +
    geom_point(data = obs, aes(fecha, observado), color = "firebrick", shape = 4, size = 3, stroke = 1.2) +
    geom_vline(xintercept = as.numeric(r$corte), linetype = "dotted", color = "grey50") +
    scale_y_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE),
                       limits = c(0, NA)) +
    labs(title = "Casos confirmados de dengue en Colombia: serie observada y pronóstico",
         subtitle = sprintf("%s, datos hasta %s", nombre_modelo(r), fmt_mes(r$corte)),
         caption = "Bandas: 80 % (oscura) y 95 % (clara). Cruces rojas: valores observados después del corte.",
         x = "Mes", y = "Casos confirmados por mes") +
    theme_minimal(base_size = 12)
}

tabla_salida <- function(r) {
  p <- r$pron
  out <- data.frame(
    Horizonte  = p$horizonte,
    Mes        = vapply(p$fecha, fmt_mes, character(1)),
    Pronóstico = fmt_num(p$pronostico),
    `IC 80 %`  = paste(fmt_num(p$lo80), "a", fmt_num(p$hi80)),
    `IC 95 %`  = paste(fmt_num(p$lo95), "a", fmt_num(p$hi95)),
    Observado  = ifelse(is.na(p$observado), "-", fmt_num(p$observado)),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  out
}

lectura <- function(r, ref = metricas_ref) {
  p <- r$pron[r$h, ]
  txt <- sprintf(
    "Con datos hasta %s, el modelo %s pronostica %s casos confirmados para %s (intervalo al 95 %%: %s a %s).",
    fmt_mes(r$corte), nombre_modelo(r), fmt_num(p$pronostico), fmt_mes(p$fecha),
    fmt_num(p$lo95), fmt_num(p$hi95))

  if (r$h > H_VALIDADO) {
    txt <- c(txt, sprintf(
      "Este horizonte supera los %d meses validados en el informe, por lo que no hay una medición de su error fuera de muestra.",
      H_VALIDADO))
  } else if (!is.null(ref)) {
    s <- ref[ref$modelo == "SARIMA" & ref$horizonte == r$h, ]
    v <- ref[ref$modelo == "Naive"  & ref$horizonte == r$h, ]
    if (nrow(s) == 1 && nrow(v) == 1) {
      txt <- c(txt, sprintf(
        "Referencia fuera de muestra del informe (31 orígenes, objetivos de enero de 2023 a diciembre de 2025): a %d mes(es) el error típico del SARIMA fue de unos %s casos (RMSE) y su MASE de %.2f; el del referente ingenuo, %s casos y %.2f.",
        r$h, fmt_num(s$RMSE), s$MASE, fmt_num(v$RMSE), v$MASE))
      if (v$RMSE < s$RMSE && v$MASE < s$MASE)
        txt <- c(txt, "A este horizonte el referente ingenuo tuvo menor error que el SARIMA en la validación.")
      if (s$MASE > 1)
        txt <- c(txt, "Como el MASE es mayor que 1, el error típico supera la variación interanual del entrenamiento: conviene leer el pronóstico como un escenario con su intervalo y no como una cifra de planificación.")
    }
  } else {
    txt <- c(txt, "No se encontró el archivo con los errores fuera de muestra del informe (datos/procesados/metricas_origen_movil.csv).")
  }

  if (!is.na(p$observado))
    txt <- c(txt, sprintf("El valor observado en ese mes fue %s (diferencia con el pronóstico: %s casos).",
                          fmt_num(p$observado), fmt_num(p$observado - p$pronostico)))
  if (r$modo == "seleccion")
    txt <- c(txt, sprintf("Se repitió la selección con los datos hasta el corte: %d candidatos, %d descartados por la compuerta de estabilidad; λ = %g.",
                          r$sel$n_candidatos, r$sel$n_descartados, r$lambda))
  if (!r$converge)
    txt <- c(txt, "Advertencia: el optimizador no reportó convergencia plena en esta estimación.")
  txt
}

# --- Interfaz ----------------------------------------------------------------------
fechas_corte <- datos$mes[N_MIN:nrow(datos)]
opciones_corte <- setNames(as.character(fechas_corte), vapply(fechas_corte, fmt_mes, character(1)))

ui <- fluidPage(
  titlePanel("Pronóstico de casos confirmados de dengue en Colombia"),
  sidebarLayout(
    sidebarPanel(
      selectInput("corte", "Fecha de corte (último mes con datos)",
                  choices = opciones_corte, selected = tail(unname(opciones_corte), 1)),
      sliderInput("h", "Horizonte (meses)", min = 1, max = 12, value = 6, step = 1),
      radioButtons("modo", "Modelo",
                   choices = c("Especificación del informe" = "fijo",
                               "Repetir la selección con los datos hasta el corte" = "seleccion")),
      actionButton("ir", "Pronosticar", class = "btn-primary"),
      hr(),
      helpText("El modelo se reestima con los datos hasta la fecha de corte. ",
               "El informe validó horizontes de 1 a 6 meses; los mayores se muestran sin medición de error.")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Pronóstico",
                 br(), uiOutput("lectura"),
                 plotOutput("grafico", height = "380px"),
                 tableOutput("tabla")),
        tabPanel("Error fuera de muestra del informe",
                 br(), p("MASE y RMSE por horizonte y método, con 31 orígenes móviles (ventana creciente)."),
                 tableOutput("tabla_ref"))
      )
    )
  )
)

# --- Servidor ------------------------------------------------------------------------
server <- function(input, output, session) {
  r <- eventReactive(input$ir, {
    withProgress(message = "Reestimando el modelo...", value = 0.5, {
      estimar_pronostico(as.Date(input$corte), input$h, input$modo)
    })
  }, ignoreNULL = FALSE)

  output$lectura <- renderUI(tagList(lapply(lectura(r()), tags$p)))
  output$grafico <- renderPlot(grafico_pronostico(r()))
  output$tabla   <- renderTable(tabla_salida(r()), striped = TRUE, align = "rrrrrr")
  output$tabla_ref <- renderTable({
    if (is.null(metricas_ref)) return(data.frame(Aviso = "No se encontró metricas_origen_movil.csv"))
    ref <- metricas_ref[order(metricas_ref$horizonte, metricas_ref$modelo), ]
    data.frame(Horizonte = ref$horizonte, Modelo = ref$modelo,
               MASE = sprintf("%.2f", ref$MASE), RMSE = fmt_num(ref$RMSE))
  }, striped = TRUE)
}

shinyApp(ui, server)
