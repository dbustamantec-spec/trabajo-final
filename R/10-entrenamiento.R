n_inicio_origen_movil <- function(n_total, n_orig = 31, h_max = 6) {
  n_total - n_orig - h_max + 1
}

recortar <- function(x) { while (length(x) && x[length(x)] == 0) x <- x[-length(x)]; x }

elegir_modelo <- function(tab, z, d, D, s = frequency(z),
                          umbral_coef = 0.95, delta_sbc = 2) {
  tab <- tab[order(tab$SBC), ]
  
  info <- lapply(seq_len(nrow(tab)), function(i) {
    fit <- tryCatch(
      arima(z, order = c(tab$p[i], d, tab$q[i]),
            seasonal = list(order = c(tab$P[i], D, tab$Q[i]), period = s),
            include.mean = FALSE, method = "ML",
            optim.control = list(maxit = 1000)),
      error = function(e) NULL)
    if (is.null(fit))
      return(data.frame(coef_max = NA_real_, raiz_min = NA_real_, pasa = FALSE))
    
    raiz <- function(x, signo) {
      x <- recortar(x)
      if (!length(x)) Inf else min(Mod(polyroot(c(1, signo * x))))
    }
    r_min <- min(raiz(fit$model$phi, -1), raiz(fit$model$theta, +1))
    c_max <- max(abs(coef(fit)))
    data.frame(coef_max = round(c_max, 3), raiz_min = round(r_min, 4),
               pasa = fit$code == 0 && c_max < umbral_coef && r_min > 1)
  })
  tab <- cbind(tab, do.call(rbind, info))
  
  ok <- tab[tab$pasa, ]
  if (!nrow(ok)) stop("Ningún candidato pasa la compuerta; revisar la rejilla.")
  cerca   <- ok[ok$SBC <= min(ok$SBC) + delta_sbc, ]          # empate técnico en SBC
  ganador <- cerca[order(cerca$M, cerca$SBC), ][1, ]           # el más parsimonioso
  
  list(
    tabla = tab, ganador = ganador,
    orden = c(ganador$p, d, ganador$q),
    estacional = c(ganador$P, D, ganador$Q),
    n_candidatos = nrow(tab), n_descartados = sum(!tab$pasa),
    regla = sprintf(paste("SBC mínimo en el entrenamiento (n = %d) entre los candidatos que",
                          "convergen, tienen |coef| < %.2f y raíces fuera del círculo unitario;",
                          "si hay candidatos a menos de %g puntos de SBC del mejor, se elige el de",
                          "menos parámetros."),
                    length(z), umbral_coef, delta_sbc)
  )
}