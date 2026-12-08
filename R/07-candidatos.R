library(kableExtra)

# Rejilla DECLARADA: 6 estructuras regulares (p,q) x 4 estacionales (P,Q) = 24
grid_candidatos <- function(
    regular    = list(c(0,1), c(0,2), c(1,0), c(1,1), c(1,2), c(2,1)),
    estacional = list(c(0,1), c(1,0), c(1,1), c(2,0))) {
  out <- list()
  for (r in regular) for (e in estacional) out[[length(out) + 1]] <- c(r[1], r[2], e[1], e[2])
  out
}

tabla_candidatos <- function(w, d = 1, D = 0, s = frequency(w),
                             candidatos, incluir_constante = FALSE) {
  w_num <- as.numeric(w)
  nc <- max(vapply(candidatos, function(o) o[1] + s * o[3], numeric(1)))
  w_comun  <- w_num[-(1:nc)]
  sigma2_Z <- mean((w_comun - mean(w_comun))^2)
  
  filas <- lapply(candidatos, function(o) {
    p <- o[1]; q <- o[2]; P <- o[3]; Q <- o[4]
    fit <- tryCatch(
      arima(w_num, order = c(p, 0, q),
            seasonal = list(order = c(P, 0, Q), period = s),
            include.mean = incluir_constante, method = "CSS", n.cond = nc),
      error = function(e) NULL)
    if (is.null(fit)) return(NULL)
    
    a <- residuals(fit)[-(1:nc)]
    N <- length(a); M <- p + q + P + Q + as.integer(incluir_constante)
    sigma2 <- mean(a^2)
    aic <- N * log(sigma2) + 2 * M
    sbc <- N * log(sigma2) + M * log(N)
    bic <- if (M > 0 && sigma2 < sigma2_Z && M < N)
      N * log(sigma2) - (N - M) * log(1 - M / N) + M * log(N) +
      M * log(((sigma2_Z / sigma2) - 1) / M) else NA_real_
    
    data.frame(p = p, q = q, P = P, Q = Q, M = M,
               AIC = round(aic, 2), BIC = round(bic, 2), SBC = round(sbc, 2),
               Modelo = sprintf("$\\text{SARIMA}(%d,%d,%d)(%d,%d,%d)_{%d}$", p, d, q, P, D, Q, s),
               stringsAsFactors = FALSE)
  })
  tabla <- do.call(rbind, filas)
  tabla[order(tabla$SBC, tabla$AIC, tabla$BIC), , drop = FALSE]
}

comparar_candidatos <- function(tab, caption = "Criterios de información (muestra de entrenamiento)") {
  kbl(tab[, c("Modelo", "M", "AIC", "BIC", "SBC")], row.names = FALSE,
      escape = FALSE, caption = caption) |>
    kable_styling(full_width = FALSE, position = "center")
}