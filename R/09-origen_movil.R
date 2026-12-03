# =============================================================================
# 09-origen_movil.R
# Validación de origen móvil con:
#   - MASE escalado con el entrenamiento de CADA corte (sin fuga)
#   - Referentes: Naive (ingenuo), Medias estacionales y ETS (suavizamiento exponencial)
#   - Cobertura empírica al 80 y 95 %
#   - Prueba de Diebold-Mariano corregida por horizonte
#   - Ventana creciente o deslizante (para el análisis de sensibilidad)
#
# Requiere: tidyverse, tsibble, fable, feasts, fabletools, forecast, kableExtra
# Recibe la serie ORIGINAL (ts mensual, sin transformar ni diferenciar).
# =============================================================================

validacion_origen_movil <- function(serie,
                                    h_max     = 6,
                                    n_orig    = 31,
                                    orden     = c(1, 1, 0),   # (p, d, q)
                                    estacional = c(2, 0, 0),  # (P, D, Q)
                                    ventana   = c("creciente", "deslizante"),
                                    niveles   = c(80, 95)) {
  ventana <- match.arg(ventana)
  s <- stats::frequency(serie)
  y_num <- as.numeric(serie)
  
  if (any(y_num <= 0, na.rm = TRUE)) {
    stop("La serie debe ser estrictamente positiva para aplicar log().")
  }
  if (n_orig < 25) {
    warning("El enunciado exige al menos n_orig = 25 orígenes.")
  }
  
  serie_tsb <- tsibble::as_tsibble(serie)
  idx       <- tsibble::index_var(serie_tsb)
  n_total   <- nrow(serie_tsb)
  n_inicio  <- n_total - n_orig - h_max + 1   # tamaño del primer entrenamiento
  
  if (n_inicio < 2 * s) {
    stop("Ventana inicial insuficiente; reduzca n_orig o h_max.")
  }
  
  # --- 1. Cortes -------------------------------------------------------------
  cortes <- if (ventana == "creciente") {
    tsibble::stretch_tsibble(serie_tsb, .init = n_inicio, .step = 1)
  } else {
    tsibble::slide_tsibble(serie_tsb, .size = n_inicio, .step = 1)
  }
  cortes <- dplyr::filter(cortes, .id <= n_orig)
  
  # --- 2. Ajuste en cada corte -----------------------------------------------
  f_sarima <- eval(bquote(
    log(value) ~ 0 + pdq(.(orden[1]), .(orden[2]), .(orden[3])) +
      PDQ(.(estacional[1]), .(estacional[2]), .(estacional[3]))
  ))
  
  ajustes <- fabletools::model(
    cortes,
    SARIMA     = fable::ARIMA(f_sarima),
    ETS        = fable::ETS(log(value)),
    MediasEst  = fable::TSLM(value ~ season()),
    Naive      = fable::NAIVE(value)
  )
  
  # --- 3. Pronósticos (como tibble: evita perder la clase fbl_ts) ------------
  pr <- fabletools::forecast(ajustes, h = h_max) |>
    tibble::as_tibble() |>
    dplyr::rename(dist = value) |>
    dplyr::arrange(.id, .model, .data[[idx]]) |>
    dplyr::group_by(.id, .model) |>
    dplyr::mutate(horizonte = dplyr::row_number()) |>
    dplyr::ungroup()
  
  # --- 4. Escalador del MASE: SOLO con el entrenamiento de cada corte --------
  escala_corte <- function(id) {
    ini <- if (ventana == "creciente") 1 else id
    fin <- n_inicio + id - 1
    x   <- y_num[ini:fin]
    mean(abs(x[(s + 1):length(x)] - x[1:(length(x) - s)]))
  }
  esc <- tibble::tibble(
    .id    = seq_len(n_orig),
    escala = vapply(seq_len(n_orig), escala_corte, numeric(1))
  )
  
  # --- 5. Tabla de errores y cuantiles de los intervalos ---------------------
  obs <- serie_tsb |>
    tibble::as_tibble() |>
    dplyr::select(dplyr::all_of(c(idx, "value"))) |>
    dplyr::rename(y = value)
  
  q_inf <- function(nivel) (1 - nivel / 100) / 2
  q_sup <- function(nivel) 1 - (1 - nivel / 100) / 2
  
  err <- pr |>
    dplyr::left_join(obs, by = idx) |>
    dplyr::left_join(esc, by = ".id") |>
    dplyr::mutate(
      fecha  = .data[[idx]],
      modelo = .model,
      e      = y - .mean,
      e_esc  = abs(e) / escala
    )
  
  for (nv in niveles) {
    err[[paste0("lo", nv)]] <- as.numeric(stats::quantile(err$dist, q_inf(nv)))
    err[[paste0("hi", nv)]] <- as.numeric(stats::quantile(err$dist, q_sup(nv)))
    err[[paste0("dentro", nv)]] <-
      err$y >= err[[paste0("lo", nv)]] & err$y <= err[[paste0("hi", nv)]]
  }
  
  errores <- err |>
    dplyr::select(.id, modelo, horizonte, fecha, y, .mean, e, e_esc, escala,
                  dplyr::starts_with("lo"), dplyr::starts_with("hi"),
                  dplyr::starts_with("dentro"))
  
  # --- 6. Métricas y cobertura por horizonte ---------------------------------
  metricas <- errores |>
    dplyr::group_by(horizonte, modelo) |>
    dplyr::summarise(RMSE = sqrt(mean(e^2)), MASE = mean(e_esc),
                     n = dplyr::n(), .groups = "drop") |>
    dplyr::arrange(horizonte, modelo)
  
  cobertura <- errores |>
    dplyr::group_by(horizonte, modelo) |>
    dplyr::summarise(
      dplyr::across(dplyr::starts_with("dentro"), mean,
                    .names = "cob_{sub('dentro', '', .col)}"),
      n = dplyr::n(), .groups = "drop"
    )
  
  # --- 7. Tablas -------------------------------------------------------------
  ancho <- function(df, v, digitos) {
    df |>
      dplyr::select(horizonte, modelo, dplyr::all_of(v)) |>
      dplyr::mutate(dplyr::across(dplyr::all_of(v), ~ round(.x, digitos))) |>
      tidyr::pivot_wider(names_from = modelo, values_from = dplyr::all_of(v)) |>
      dplyr::rename(Horizonte = horizonte)
  }
  tabla <- function(df, cap) {
    kableExtra::kbl(df, row.names = FALSE, caption = cap) |>
      kableExtra::kable_styling(full_width = FALSE, position = "center")
  }
  etiqueta <- sprintf("K = %d orígenes, ventana %s", n_orig, ventana)
  
  tabla_rmse <- tabla(ancho(metricas, "RMSE", 0),
                      paste("RMSE fuera de muestra por horizonte (", etiqueta, ")"))
  tabla_mase <- tabla(ancho(metricas, "MASE", 3),
                      paste("MASE fuera de muestra por horizonte (", etiqueta, ")"))
  tablas_cob <- lapply(niveles, function(nv) {
    v <- paste0("cob_", nv)
    tabla(ancho(cobertura, v, 2),
          sprintf("Cobertura empírica del %d %% por horizonte (%s)", nv, etiqueta))
  })
  names(tablas_cob) <- paste0("nivel_", niveles)
  
  # --- 8. Curva de error -----------------------------------------------------
  df_plot <- metricas |>
    tidyr::pivot_longer(c(RMSE, MASE), names_to = "Metrica", values_to = "Valor")
  
  p_curva <- ggplot2::ggplot(df_plot,
                             ggplot2::aes(horizonte, Valor, color = modelo)) +
    ggplot2::geom_line(linewidth = 0.85) +
    ggplot2::geom_point(size = 2) +
    ggplot2::facet_wrap(~ Metrica, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq_len(h_max)) +
    ggplot2::labs(
      title    = "Curva de error de pronóstico por horizonte (origen móvil)",
      subtitle = sprintf("Ventana inicial: %d meses | %s", n_inicio, etiqueta),
      x = "Horizonte de pronóstico h (meses)",
      y = "Error fuera de muestra", color = "Modelo"
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
  
  # --- 9. Diagnóstico de λ con SOLO el entrenamiento inicial (opcional) ------
  lambda_inicial <- NULL
  if (exists("bc_trans", mode = "function")) {
    lambda_inicial <- tryCatch({
      z0 <- stats::ts(y_num[seq_len(n_inicio)], start = stats::start(serie),
                      frequency = s)
      b <- bc_trans(z0)
      list(lambda = b$lambda, ic = b$ic)
    }, error = function(e) NULL)
  }
  
  list(
    n_inicio = n_inicio, n_orig = n_orig, h_max = h_max, ventana = ventana,
    especificacion = sprintf("SARIMA(%s)(%s)[%d] sobre log(y), sin constante",
                             paste(orden, collapse = ","),
                             paste(estacional, collapse = ","), s),
    lambda_inicial = lambda_inicial,
    escaladores    = esc,
    errores        = errores,     # un renglón por origen, modelo y horizonte
    metricas       = metricas,
    cobertura      = cobertura,
    tabla_rmse     = tabla_rmse,
    tabla_mase     = tabla_mase,
    tablas_cobertura = tablas_cob,
    grafico_curva  = p_curva
  )
}


# =============================================================================
# Diebold-Mariano corregido por horizonte, SARIMA vs cada referente
#   H0: igual precisión; H1: el SARIMA tiene menor pérdida ("less").
#   Con K = 31 orígenes la potencia es baja: no rechazar NO prueba igualdad.
# =============================================================================
dm_origen_movil <- function(om,
                            modelo = "SARIMA",
                            referentes = c("ETS", "MediasEst", "Naive"),
                            alternative = "less",
                            power = 2) {
  errs <- om$errores
  filas <- lapply(seq_len(om$h_max), function(h) {
    e1 <- errs |>
      dplyr::filter(modelo == !!modelo, horizonte == h) |>
      dplyr::arrange(.id) |> dplyr::pull(e)
    lapply(referentes, function(ref) {
      e2 <- errs |>
        dplyr::filter(modelo == ref, horizonte == h) |>
        dplyr::arrange(.id) |> dplyr::pull(e)
      res <- tryCatch(
        forecast::dm.test(e1, e2, alternative = alternative, h = h, power = power),
        error = function(err) NULL
      )
      tibble::tibble(
        horizonte  = h,
        referente  = ref,
        estadistico = if (is.null(res)) NA_real_ else unname(res$statistic),
        p_valor     = if (is.null(res)) NA_real_ else res$p.value
      )
    }) |> dplyr::bind_rows()
  }) |> dplyr::bind_rows()
  filas
}
