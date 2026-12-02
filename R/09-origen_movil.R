# Importante: Recibe la serie sin transformar ni diferenciar (original):
validacion_origen_movil <- function(serie,
                                    h_max = 6,
                                    n_orig = 31) {
  # Requiere: tidyverse, tsibble, fable, feasts, kableExtra
  if (any(serie <= 0, na.rm = TRUE)) {
    stop("La serie debe ser estrictamente positiva para aplicar log().")
  }
  
  serie_tsb <- tsibble::as_tsibble(serie)
  n_total   <- nrow(serie_tsb)
  n_inicio  <- n_total - n_orig - h_max + 1
  
  if (n_orig < 25) {
    warning("La guía exige al menos n_orig = 25 orígenes para la validación.")
  }
  if (n_inicio < 2 * frequency(serie)) {
    stop("Ventana inicial insuficiente; reduzca n_orig o h_max.")
  }
  
  # 1. Partición en K orígenes móviles con ventana creciente
  cortes <- serie_tsb |>
    tsibble::stretch_tsibble(.init = n_inicio, .step = 1) |>
    dplyr::filter(.id <= n_orig)
  
  # 2. Estimación de modelos en cada corte (sin constante en SARIMA)
  ajustes <- cortes |>
    fabletools::model(
      SARIMA = fable::ARIMA(log(value) ~ 0 + pdq(1, 1, 0) + PDQ(2, 0, 0)),
      ETS    = fable::ETS(log(value)),
      SNaive = fable::SNAIVE(value),
      Naive  = fable::NAIVE(value)
    )
  
  # 3. Pronóstico a h = 1, ..., h_max pasos (retransformado a escala original)
  pronos_raw <- ajustes |>
    fabletools::forecast(h = h_max)
  
  pronos <- pronos_raw |>
    dplyr::group_by(.id, .model) |>
    dplyr::mutate(horizonte = dplyr::row_number()) |>
    dplyr::ungroup()
  
  if (!inherits(pronos, "fbl_ts")) {
    attr(pronos, "response") <- attr(pronos_raw, "response")
    attr(pronos, "dist")     <- attr(pronos_raw, "dist")
    class(pronos)            <- class(pronos_raw)
  }
  
  # 4. Métricas por horizonte (MASE toma el escalador del entrenamiento de cada corte)
  metricas <- pronos |>
    fabletools::accuracy(serie_tsb, by = c("horizonte", ".model")) |>
    dplyr::select(horizonte, modelo = .model, RMSE, MASE) |>
    dplyr::arrange(horizonte, modelo)
  
  # 5. Tablas comparativas por horizonte y modelo
  df_rmse <- metricas |>
    dplyr::select(horizonte, modelo, RMSE) |>
    dplyr::mutate(RMSE = round(RMSE, 1)) |>
    tidyr::pivot_wider(names_from = modelo, values_from = RMSE) |>
    dplyr::rename(Horizonte = horizonte)
  
  df_mase <- metricas |>
    dplyr::select(horizonte, modelo, MASE) |>
    dplyr::mutate(MASE = round(MASE, 3)) |>
    tidyr::pivot_wider(names_from = modelo, values_from = MASE) |>
    dplyr::rename(Horizonte = horizonte)
  
  tabla_rmse <- kableExtra::kbl(
    df_rmse,
    row.names = FALSE,
    caption = sprintf("RMSE fuera de muestra por horizonte (K = %d orígenes)", n_orig)
  ) |>
    kableExtra::kable_styling(full_width = FALSE, position = "center")
  
  tabla_mase <- kableExtra::kbl(
    df_mase,
    row.names = FALSE,
    caption = sprintf("MASE fuera de muestra por horizonte (K = %d orígenes)", n_orig)
  ) |>
    kableExtra::kable_styling(full_width = FALSE, position = "center")
  
  # 6. Curva de error por horizonte (obligatoria según sección 8.2 de la guía)
  df_plot <- metricas |>
    tidyr::pivot_longer(cols = c(RMSE, MASE), names_to = "Metrica", values_to = "Valor")
  
  p_curva <- ggplot2::ggplot(df_plot, ggplot2::aes(x = horizonte, y = Valor, color = modelo)) +
    ggplot2::geom_line(linewidth = 0.85) +
    ggplot2::geom_point(size = 2) +
    ggplot2::geom_hline(
      data = data.frame(Metrica = "MASE", yint = 1),
      ggplot2::aes(yintercept = yint),
      linetype = "dashed", color = "gray40"
    ) +
    ggplot2::facet_wrap(~ Metrica, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = 1:h_max) +
    ggplot2::scale_color_manual(
      values = c(
        "SARIMA" = "darkslategray",
        "ETS"    = "steelblue4",
        "SNaive" = "firebrick",
        "Naive"  = "darkorange3"
      )
    ) +
    ggplot2::labs(
      title = "Curva de error de pronóstico por horizonte (origen móvil)",
      subtitle = sprintf("Ventana inicial: %d meses | Orígenes evaluados: K = %d", n_inicio, n_orig),
      x = "Horizonte de pronóstico h (meses)",
      y = "Error fuera de muestra",
      color = "Modelo"
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
  
  list(
    n_inicio     = n_inicio,
    n_orig       = n_orig,
    serie_tsb    = serie_tsb,
    pronos       = pronos,
    metricas     = metricas,
    tabla_rmse   = tabla_rmse,
    tabla_mase   = tabla_mase,
    grafico_curva = p_curva
  )
}

