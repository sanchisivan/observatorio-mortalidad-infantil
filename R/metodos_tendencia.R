# =============================================================================
#  Métodos de análisis de tendencia y puntos de quiebre
#  Observatorio de Mortalidad Infantil
#
#  Todas las funciones m_*() reciben años (x) y tasas (y) y devuelven un objeto
#  con la misma estructura:
#    $metodo    nombre del método
#    $tramos    data.frame: desde, hasta, n, VAP, LI, LS, p, tendencia, etiqueta
#    $quiebres  años de quiebre (vector, puede ser vacío)
#    $lineas    data.frame: tramo, anio, ajustado (línea ajustada de cada tramo)
#    $notas     aclaraciones para mostrar junto al resultado
#
#  VAP = variación anual porcentual = 100 * (exp(beta) - 1), con beta la
#  pendiente de log(tasa) sobre el año.
# =============================================================================

# ---- utilidades --------------------------------------------------------------
.piso <- function(y) {
  if (any(y <= 0, na.rm = TRUE)) y[!is.na(y) & y <= 0] <- min(y[!is.na(y) & y > 0]) / 10
  y
}

clasificar <- function(p, vap, alpha = 0.05) {
  ifelse(is.na(p), "SIN DATOS", ifelse(p >= alpha, "ESTABLE", ifelse(vap > 0, "AUMENTO", "DESCENSO")))
}

# Regresión log-lineal (MCO) en el tramo [a, b]; IC con t de Student.
vap_tramo <- function(x, y, a, b, alpha = 0.05) {
  i <- which(x >= a & x <= b & !is.na(y))
  if (length(i) < 3) {
    return(data.frame(desde = a, hasta = b, n = length(i), VAP = NA_real_, LI = NA_real_,
                      LS = NA_real_, p = NA_real_, tendencia = "SIN DATOS", beta = NA_real_,
                      ee = NA_real_, a0 = NA_real_))
  }
  xx <- x[i]; yy <- .piso(y[i])
  s <- summary(stats::lm(log(yy) ~ xx))$coefficients
  be <- s[2, 1]; ee <- s[2, 2]; pv <- s[2, 4]
  tc <- stats::qt(1 - alpha / 2, length(i) - 2)
  vap <- 100 * (exp(be) - 1)
  data.frame(desde = a, hasta = b, n = length(i), VAP = vap,
             LI = 100 * (exp(be - tc * ee) - 1), LS = 100 * (exp(be + tc * ee) - 1),
             p = pv, tendencia = clasificar(pv, vap, alpha), beta = be, ee = ee, a0 = s[1, 1])
}

# Cada tramo se ajusta por separado. Por defecto los tramos comparten el año
# de corte (procedimiento de Bossio et al. 2020).
.tramos_por_cortes <- function(x, y, cortes, alpha = 0.05, compartir_corte = TRUE) {
  lim <- sort(unique(c(min(x), cortes, max(x))))
  desde <- head(lim, -1L)
  hasta <- tail(lim, -1L)
  if (!compartir_corte) hasta[seq_along(cortes)] <- cortes - 1L
  tr <- do.call(rbind, Map(function(a, b) vap_tramo(x, y, a, b, alpha), desde, hasta))
  lin <- do.call(rbind, lapply(seq_len(nrow(tr)), function(k) {
    if (is.na(tr$beta[k])) return(NULL)
    aa <- seq(tr$desde[k], tr$hasta[k])
    data.frame(tramo = k, anio = aa, ajustado = exp(tr$a0[k] + tr$beta[k] * aa))
  }))
  list(tramos = tr, lineas = lin)
}

.resultado <- function(metodo, tramos, quiebres, lineas, notas = character(0), extra = list()) {
  if (is.null(tramos$etiqueta)) tramos$etiqueta <- tramos$tendencia
  tramos <- tramos[, intersect(c("desde", "hasta", "n", "VAP", "LI", "LS", "p", "tendencia", "etiqueta"), names(tramos))]
  rownames(tramos) <- NULL
  c(list(metodo = metodo, tramos = tramos, quiebres = sort(quiebres), lineas = lineas, notas = notas), extra)
}

# ---- 1. Un solo período -------------------------------------------------------
m_loglineal <- function(x, y, alpha = 0.05) {
  r <- .tramos_por_cortes(x, y, numeric(0), alpha)
  .resultado("Regresión log-lineal de todo el período", r$tramos, numeric(0), r$lineas)
}

# ---- 2. Cortes elegidos por el usuario ----------------------------------------
m_manual <- function(x, y, cortes, alpha = 0.05) {
  cortes <- sort(unique(cortes[cortes > min(x) & cortes < max(x)]))
  r <- .tramos_por_cortes(x, y, cortes, alpha)
  .resultado("Períodos definidos por el usuario", r$tramos, cortes, r$lineas)
}

# ---- 3. Bai–Perron ------------------------------------
# strucchange::breakpoints sobre log(tasa), recorriendo la serie desde el último
# año hacia atrás; número de quiebres por BIC; h = mínimo de observaciones por
# tramo. Luego, VAP de cada período por regresión log-lineal.
m_baiperron <- function(x, y, h = 5, n_quiebres = NULL, alpha = 0.05) {
  ok <- !is.na(y); x <- x[ok]; y <- .piso(y[ok])
  o <- order(x, decreasing = TRUE)
  d <- data.frame(xr = x[o], ly = log(y[o]))
  notas <- character(0)
  q <- numeric(0)
  if (nrow(d) >= 2 * h + 1) {
    bp <- tryCatch(strucchange::breakpoints(ly ~ xr, data = d, h = h), error = function(e) NULL)
    if (!is.null(bp)) {
      b <- if (is.null(n_quiebres)) strucchange::breakpoints(bp)$breakpoints
           else tryCatch(strucchange::breakpoints(bp, breaks = n_quiebres)$breakpoints, error = function(e) NA)
      if (!all(is.na(b))) q <- sort(d$xr[b])
    }
  } else {
    notas <- sprintf("La serie tiene %d años: no alcanza para buscar quiebres con tramos de al menos %d.", nrow(d), h)
  }
  r <- .tramos_por_cortes(x, y, q, alpha)
  .resultado("Bai–Perron + VAP por período", r$tramos, q, r$lineas, notas)
}

# ---- 4. Joinpoint (regresión segmentada continua sobre log(tasa)) --------------
# Búsqueda en grilla con quiebres en años observados. Selección del número de
# quiebres por BIC o por test de permutaciones secuencial (Kim et al., 2000).
.cache_jp <- new.env(parent = emptyenv())

.jp_modelos <- function(x, max_jp, min_seg) {
  clave <- paste(c(max_jp, min_seg, x), collapse = "_")
  if (!is.null(.cache_jp[[clave]])) return(.cache_jp[[clave]])
  n <- length(x)
  cand <- if (n > 2 * min_seg) x[(min_seg + 1):(n - min_seg)] else numeric(0)
  base <- cbind(1, x - min(x))
  mods <- vector("list", max_jp + 1)
  mods[[1]] <- list(taus = matrix(numeric(0), 1, 0), Q = qr.Q(qr(base)))
  for (k in seq_len(max_jp)) {
    if (length(cand) < k) { mods <- mods[seq_len(k)]; break }
    cb <- utils::combn(length(cand), k)
    taus <- matrix(cand[cb], ncol = k, byrow = TRUE)
    if (k > 1) {
      val <- apply(taus, 1, function(t) all(diff(match(t, x)) >= min_seg))
      taus <- taus[val, , drop = FALSE]
    }
    if (nrow(taus) == 0) { mods <- mods[seq_len(k)]; break }
    Q <- matrix(0, n, (k + 2) * nrow(taus))
    for (m in seq_len(nrow(taus))) {
      X <- cbind(base, outer(x, taus[m, ], function(a, b) pmax(0, a - b)))
      Q[, (m - 1) * (k + 2) + seq_len(k + 2)] <- qr.Q(qr(X))
    }
    mods[[k + 1]] <- list(taus = taus, Q = Q)
  }
  .cache_jp[[clave]] <- mods
  mods
}

# Suma de cuadrados residual mínima (y modelo que la alcanza) para k quiebres.
# Y: matriz n x B (una serie por columna).
.jp_mejor <- function(mod, Y, k) {
  p <- k + 2
  tot <- colSums(Y^2)
  M <- ncol(mod$Q) / p
  mejor <- rep(-Inf, ncol(Y)); cual <- rep(1L, ncol(Y))
  bloque <- max(1L, floor(4e6 / (p * ncol(Y))))
  for (ini in seq(1L, M, by = bloque)) {
    idx <- ini:min(M, ini + bloque - 1L)
    cols <- as.vector(outer(seq_len(p), (idx - 1L) * p, "+"))
    Z <- crossprod(mod$Q[, cols, drop = FALSE], Y)
    E <- matrix(colSums(matrix(Z^2, nrow = p)), nrow = length(idx))
    wm <- max.col(t(E), ties.method = "first")
    em <- E[cbind(wm, seq_len(ncol(Y)))]
    mej <- em > mejor
    mejor[mej] <- em[mej]; cual[mej] <- idx[wm[mej]]
  }
  list(rss = pmax(tot - mejor, 0), cual = cual)
}

.jp_grilla <- function(x, y, max_jp, min_seg) {
  y <- matrix(as.numeric(y) - mean(y), ncol = 1)
  mods <- .jp_modelos(x, max_jp, min_seg)
  k <- seq_along(mods) - 1
  aj <- lapply(k, function(j) .jp_mejor(mods[[j + 1]], y, j))
  list(mods = mods, aj = aj, y = y, rss = vapply(aj, function(a) a$rss, 0.0))
}

.bic_quiebres <- function(rss, n, penalizacion) {
  # Un ajuste numéricamente exacto no debe favorecer cortes superfluos.
  rss <- pmax(rss, .Machine$double.eps * max(rss, .Machine$double.xmin))
  n * log(rss / n) + (2 + penalizacion * (seq_along(rss) - 1)) * log(n)
}

quiebres_bic <- function(x, y, max_jp = 3, min_seg = 4, penalizacion = 2) {
  g <- .jp_grilla(x, y, max_jp, min_seg)
  bic <- .bic_quiebres(g$rss, length(x), penalizacion)
  j <- which.min(bic)
  list(quiebres = g$mods[[j]]$taus[g$aj[[j]]$cual, ], BIC = bic)
}

.ajustar_quiebres <- function(x, y, cortes, alpha = 0.05, log_tasa = TRUE) {
  X <- cbind(1, x - min(x), outer(x, cortes, function(a, b) pmax(0, a - b)))
  ajuste <- stats::lm.fit(X, y)
  beta <- ajuste$coefficients
  gl <- length(x) - ajuste$rank
  V <- sum(ajuste$residuals^2) / gl * chol2inv(qr.R(ajuste$qr))
  lim <- c(min(x), cortes, max(x))
  tc <- stats::qt(1 - alpha / 2, gl)
  transformar <- if (log_tasa) function(z) 100 * expm1(z) else identity
  ajustado <- as.vector(X %*% beta)
  if (log_tasa) ajustado <- exp(ajustado)
  tr <- lin <- vector("list", length(lim) - 1)
  for (j in seq_along(tr)) {
    ck <- as.numeric(seq_along(beta) %in% (2:(j + 1)))
    be <- sum(ck * beta)
    ee <- sqrt(as.numeric(crossprod(ck, V %*% ck)))
    pv <- if (ee > 0) 2 * stats::pt(-abs(be / ee), gl) else if (be == 0) 1 else 0
    i <- x >= lim[j] & x <= lim[j + 1]
    tr[[j]] <- data.frame(desde = lim[j], hasta = lim[j + 1], n = sum(i),
      VAP = transformar(be), LI = transformar(be - tc * ee), LS = transformar(be + tc * ee),
      p = pv, tendencia = clasificar(pv, be, alpha), beta = be)
    lin[[j]] <- data.frame(tramo = j, anio = x[i], ajustado = ajustado[i])
  }
  list(tramos = do.call(rbind, tr), lineas = do.call(rbind, lin))
}

m_joinpoint <- function(x, y, max_jp = 3, min_seg = 4,
                        seleccion = c("bic_nci", "bic_simple", "permutaciones"),
                        nperm = 999, alpha = 0.05, vap = c("modelo", "tramo"), semilla = 1980,
                        max_bonferroni = NULL) {
  seleccion <- match.arg(seleccion); vap <- match.arg(vap)
  ok <- !is.na(y); x <- x[ok]; y <- .piso(y[ok])
  o <- order(x); x <- x[o]; y <- y[o]
  n <- length(x)
  ly <- matrix(log(y), ncol = 1)
  grilla <- .jp_grilla(x, ly, max_jp, min_seg)
  mods <- grilla$mods; kmax <- length(mods) - 1
  aj <- grilla$aj; rss <- grilla$rss
  ly <- grilla$y
  notas <- character(0); detalle <- NULL

  if (seleccion == "permutaciones") {
    set.seed(semilla)
    k0 <- 0; k1 <- kmax; pasos <- list()
    while (k0 < k1) {
      a0 <- aj[[k0 + 1]]
      Q0 <- mods[[k0 + 1]]$Q[, (a0$cual - 1) * (k0 + 2) + seq_len(k0 + 2), drop = FALSE]
      f0 <- Q0 %*% crossprod(Q0, ly); e0 <- as.vector(ly - f0)
      Yp <- as.vector(f0) + replicate(nperm, sample(e0))
      r0 <- .jp_mejor(mods[[k0 + 1]], Yp, k0)$rss
      r1 <- .jp_mejor(mods[[k1 + 1]], Yp, k1)$rss
      t_obs <- rss[k0 + 1] / rss[k1 + 1]
      pv <- mean(r0 / r1 >= t_obs - 1e-12)
      a_corr <- alpha / (max(kmax, max_bonferroni) - k0)
      rechaza <- pv < a_corr
      pasos[[length(pasos) + 1]] <- data.frame(H0 = k0, H1 = k1, p = pv, alfa_corregido = a_corr,
                                               decision = if (rechaza) "rechaza H0" else "no rechaza H0")
      if (rechaza) k0 <- k0 + 1 else k1 <- k1 - 1
    }
    k <- k0
    detalle <- do.call(rbind, pasos)
    notas <- c(notas, sprintf("Test de permutaciones secuencial con %s permutaciones, α global %s; corrección de Bonferroni calculada para un máximo de %d quiebres.",
                              format(nperm, big.mark = ".", decimal.mark = ","), format(alpha, decimal.mark = ","),
                              max(kmax, max_bonferroni)),
               "Implementación propia del procedimiento de Kim et al. (2000); los resultados pueden diferir levemente del programa Joinpoint del NCI.")
  } else {
    bic <- .bic_quiebres(rss, n, if (seleccion == "bic_nci") 2 else 1)
    k <- which.min(bic) - 1
    detalle <- data.frame(quiebres = 0:kmax, SCR = rss, BIC = bic)
    notas <- c(notas, if (seleccion == "bic_nci")
      "El BIC penaliza dos parámetros por quiebre (cambio de pendiente y ubicación)."
      else "BIC que penaliza 1 parámetro por quiebre (no cuenta la ubicación): tiende a aceptar más quiebres.")
  }

  taus <- mods[[k + 1]]$taus[aj[[k + 1]]$cual, ]
  lim <- c(min(x), taus, max(x))
  if (vap == "modelo") {
    r <- .ajustar_quiebres(x, log(y), taus, alpha)
    notas <- c(notas, "VAP e IC de cada tramo: pendientes del modelo continuo, condicionales a la ubicación de los quiebres.")
  } else {
    r <- .tramos_por_cortes(x, y, taus, alpha)
    notas <- c(notas, "VAP de cada tramo: regresión log-lineal separada por período (segundo paso de Bossio et al. 2020).")
  }
  tr <- r$tramos; lin <- r$lineas
  dur <- diff(lim)
  aapc <- 100 * (exp(sum(tr$beta * dur) / sum(dur)) - 1)
  nombre <- switch(seleccion, bic_nci = "Regresión segmentada por BIC",
                   bic_simple = "Regresión segmentada por BIC simple",
                   permutaciones = "Regresión segmentada por permutaciones")
  .resultado(nombre, tr, taus, lin, notas, list(detalle = detalle, vapm = aapc))
}

# ---- 5. Quiebres recientes ponderados y Joinpoint histórico ---------------------
# Adaptado de funcion 90 beta1.R de appProyeccion_v3 (rama de tasas).
.quiebre_reciente <- function(x, log_tasa, ventana = 12, minimo = 3, lambda = 0.40,
                             alfa = 0.05, mejora_min = 0.02) {
  if (length(x) < 2 * minimo + 1) return(integer(0))
  i <- x >= max(x) - ventana + 1
  x <- x[i]; log_tasa <- log_tasa[i]
  n <- length(x)
  if (n < 2 * minimo + 1) return(integer(0))
  t <- x - max(x)
  w <- exp(lambda * t)
  rss0 <- sum(w * stats::residuals(stats::lm(log_tasa ~ t, weights = w))^2)
  if (rss0 <= .Machine$double.eps) return(integer(0))
  candidatos <- t[(minimo + 1L):(n - minimo)]
  rss <- vapply(candidatos, function(corte) {
    bisagra <- pmax(0, t - corte)
    m <- stats::lm(log_tasa ~ t + bisagra, weights = w)
    p <- summary(m)$coefficients["bisagra", 4]
    if (is.na(p) || p >= alfa) return(Inf)
    sum(w * stats::residuals(m)^2)
  }, 0.0)
  i <- which.min(rss)
  if (rss[i] >= (1 - mejora_min) * rss0) return(integer(0))
  as.integer(candidatos[i] + max(x))
}

.suavizar_local <- function(x, y) {
  dx <- stats::median(diff(x))
  h <- tryCatch(KernSmooth::dpill(x, y), error = function(e) NA_real_)
  h <- min(h, stats::bw.nrd0(y), na.rm = TRUE)
  h <- max(h, 1, 2 * dx)
  tryCatch({
    f <- KernSmooth::locpoly(x, y, bandwidth = h, gridsize = max(401, 50 * length(x)), degree = 1)
    stats::approx(f$x, f$y, xout = x, rule = 2)$y
  }, error = function(e) {
    f <- as.numeric(stats::filter(y, rep(1/3, 3), sides = 2))
    f[is.na(f)] <- y[is.na(f)]
    f
  })
}

.confirmar_quiebre <- function(x, tasa, corte, alfa = 0.05, lambda = .40) {
  t <- x - max(x)
  bisagra <- pmax(0, x - corte)
  ajuste <- stats::lm(log(tasa) ~ t + bisagra, weights = exp(lambda * t))
  p <- suppressWarnings(summary(ajuste))$coefficients["bisagra", 4]
  is.finite(p) && p < alfa
}

.suavizar_busqueda <- function(x, tasa, suavizar_en_log = FALSE) {
  if (suavizar_en_log) return(.suavizar_local(x, log(tasa)))
  log(pmax(.suavizar_local(x, tasa), 1e-6))
}

# Confirma un cambio reciente que el suavizado pudo atenuar. Solo usa la
# cobertura de las dos primeras ventanas ponderadas (12 años y un paso de 6).
.quiebre_final_bic <- function(x, y, ventana, paso, alpha) {
  fin <- max(x)
  i <- x > fin - ventana - paso
  if (sum(i) <= ventana) return(numeric(0))
  x <- x[i]; y <- y[i]
  corte <- quiebres_bic(x, log(y), max_jp = 1L, min_seg = 4L, penalizacion = 2)$quiebres
  if (!length(corte) || corte <= fin - ventana) return(numeric(0))
  previo <- vap_tramo(x, y, min(x), corte - 1L, alpha)
  reciente <- vap_tramo(x, y, corte, fin, alpha)
  if (!previo$tendencia %in% c("DESCENSO", "AUMENTO") ||
      !reciente$tendencia %in% c("DESCENSO", "AUMENTO", "ESTABLE") ||
      previo$tendencia == reciente$tendencia) return(numeric(0))
  corte
}

.seleccionar_quiebres_recientes <- function(x, tasa, suavizar_en_log = FALSE, alpha = 0.05) {
  ventana <- 12L
  bloque <- ventana %/% 2L
  minimo <- 3L
  cursor <- fin_historico <- max(x)
  recientes <- integer(0)
  sin_quiebre <- 0L
  if (suavizar_en_log) tasa <- pmax(tasa, 1e-6)
  lambda <- 0.40
  motivo <- "alcance de la serie disponible"
  repeat {
    i <- x > cursor - ventana & x <= cursor
    if (sum(i) < 2L * minimo + 1L) break
    corte <- .quiebre_reciente(x[i], .suavizar_busqueda(x[i], tasa[i], suavizar_en_log),
                              ventana = ventana, minimo = minimo, lambda = lambda, alfa = alpha)
    if (length(corte) && .confirmar_quiebre(x[i], tasa[i], corte, alfa = alpha, lambda = lambda)) {
      recientes <- c(recientes, corte)
      cursor <- fin_historico <- corte - 1L
      sin_quiebre <- 0L
      next
    }
    # Los dos bloques ocupan mitades disjuntas de la misma ventana.
    medio <- cursor - bloque
    a <- vap_tramo(x, tasa, cursor - ventana + 1L, medio, alpha)
    b <- vap_tramo(x, tasa, medio + 1L, cursor, alpha)
    misma_direccion <- a$tendencia %in% c("DESCENSO", "AUMENTO") && a$tendencia == b$tendencia
    if (misma_direccion && max(a$LI, b$LI) <= min(a$LS, b$LS)) {
      fin_historico <- cursor
      motivo <- "dos bloques consecutivos en la misma dirección"
      break
    }
    sin_quiebre <- sin_quiebre + 1L
    # Una segunda ventana sin señal evita seguir buscando cortes por azar.
    if (sin_quiebre == 2L) {
      motivo <- "dos ventanas consecutivas sin un quiebre confirmado"
      break
    }
    cursor <- cursor - bloque
  }
  final_bic <- if (!length(recientes)) .quiebre_final_bic(x, tasa, ventana, bloque, alpha) else numeric(0)
  if (length(final_bic)) fin_historico <- final_bic - 1L
  i <- x <= fin_historico
  n <- sum(i)
  max_jp <- if (n <= 6) 0 else if (n <= 11) 1 else 2
  historicos <- if (max_jp > 0)
    quiebres_bic(x[i], .suavizar_busqueda(x[i], tasa[i], suavizar_en_log), max_jp, minimo,
                 penalizacion = 1)$quiebres else numeric(0)
  list(recientes = sort(recientes), final_bic = final_bic, historicos = historicos,
       fin_historico = fin_historico, motivo = motivo)
}

# Busca intervalos de cuatro tasas consecutivas dentro de descensos largos.
# El recorrido observado propone una pausa y el BIC evalúa sus dos cortes juntos.
.pausas_en_descensos <- function(x, y, tramos, alpha) {
  anios <- 4L
  margen <- 3L
  candidatos <- which(tramos$tendencia == "DESCENSO" & tramos$n >= anios + 2L * margen)
  pausas <- lapply(candidatos, function(k) {
    tr <- tramos[k, ]
    i <- x >= tr$desde & x <= tr$hasta
    x_tramo <- x[i]
    y_tramo <- y[i]
    ultimo_inicio <- length(x_tramo) - anios - margen + 1L
    caida <- 1 - (1 + tr$VAP / 100)^(anios - 1L)
    posibles <- lapply(seq.int(margen + 1L, ultimo_inicio), function(j) {
      ind <- seq.int(j, length.out = anios)
      x_periodo <- x_tramo[ind]
      if (any(diff(x_periodo) != 1)) return(NULL)
      tasas <- y_tramo[ind]
      recorrido <- 1 - min(tasas) / max(tasas)
      if (recorrido > caida / 2) return(NULL)
      vap <- vap_tramo(x_periodo, tasas, x_periodo[1], tail(x_periodo, 1L), alpha)
      if (vap$tendencia == tr$tendencia) return(NULL)
      data.frame(desde = vap$desde, hasta = vap$hasta, amplitud = recorrido)
    })
    posibles <- do.call(rbind, posibles)
    if (is.null(posibles)) return(NULL)
    # El BIC usa las mismas rectas log-lineales separadas que se van a mostrar.
    # Por corte se cuentan dos coeficientes nuevos y la ubicación del corte.
    datos <- data.frame(log_tasa = log(y_tramo), tiempo = x_tramo - x_tramo[1])
    bic <- function(cortes) {
      datos$tramo <- factor(findInterval(x_tramo, cortes))
      ajuste <- if (length(cortes)) stats::lm(log_tasa ~ 0 + tramo + tramo:tiempo, data = datos) else
        stats::lm(log_tasa ~ tiempo, data = datos)
      stats::BIC(ajuste) + length(cortes) * log(nrow(datos))
    }
    # Se prueban primero las ventanas de menor recorrido y se dejan tres tasas entre pausas.
    elegidos <- integer(0)
    cortes <- numeric(0)
    bic_actual <- bic(cortes)
    for (j in order(posibles$amplitud, posibles$desde)) {
      a <- match(posibles$desde[j], x_tramo)
      b <- match(posibles$hasta[j], x_tramo)
      desde_elegidos <- match(posibles$desde[elegidos], x_tramo)
      hasta_elegidos <- match(posibles$hasta[elegidos], x_tramo)
      cerca <- a <= hasta_elegidos + margen & b >= desde_elegidos - margen
      if (any(cerca)) next
      cortes_propuestos <- sort(c(cortes, posibles$desde[j], posibles$hasta[j] + 1L))
      bic_propuesto <- bic(cortes_propuestos)
      if (bic_propuesto < bic_actual) {
        elegidos <- c(elegidos, j)
        cortes <- cortes_propuestos
        bic_actual <- bic_propuesto
      }
    }
    posibles[sort(elegidos), , drop = FALSE]
  })
  do.call(rbind, pausas)
}

.ajustes_quiebres_recientes <- function(x, y, alpha = 0.05, suavizar_en_log = FALSE) {
  q <- .seleccionar_quiebres_recientes(x, y, suavizar_en_log, alpha)
  cortes <- sort(c(q$historicos, q$recientes, q$final_bic))
  r <- .tramos_por_cortes(x, y, cortes, alpha, compartir_corte = FALSE)
  pausas <- .pausas_en_descensos(x, y, r$tramos, alpha)
  if (NROW(pausas)) {
    cortes <- sort(c(cortes, pausas$desde, pausas$hasta + 1L))
    r <- .tramos_por_cortes(x, y, cortes, alpha, compartir_corte = FALSE)
    # Una pausa puede dejar un resto corto del descenso entre ella y un corte. Con tan pocas
    # tasas ese resto saldría sin cambio significativo aunque siga bajando: se une al tramo
    # vecino del otro lado si también es de descenso. No se quitan los cortes recientes.
    protegidos <- c(q$recientes, q$final_bic, pausas$desde, pausas$hasta + 1L)
    repeat {
      tr <- r$tramos
      pausa <- paste(tr$desde, tr$hasta) %in% paste(pausas$desde, pausas$hasta)
      quitar <- NA_real_
      for (k in which(!pausa & tr$n < 5L)) {
        if (k > 1L && k < nrow(tr) && pausa[k - 1L] && !pausa[k + 1L] &&
            tr$tendencia[k + 1L] == "DESCENSO" && !(tr$desde[k + 1L] %in% protegidos)) {
          quitar <- tr$desde[k + 1L]; break
        }
        if (k > 1L && k < nrow(tr) && pausa[k + 1L] && !pausa[k - 1L] &&
            tr$tendencia[k - 1L] == "DESCENSO" && !(tr$desde[k] %in% protegidos)) {
          quitar <- tr$desde[k]; break
        }
      }
      if (is.na(quitar)) break
      cortes <- setdiff(cortes, quitar)
      r <- .tramos_por_cortes(x, y, cortes, alpha, compartir_corte = FALSE)
    }
  }
  c(r, list(quiebres = cortes, seleccion = q, pausas = pausas))
}

m_quiebres_recientes <- function(x, y, alpha = 0.05) {
  i <- which(is.finite(x) & is.finite(y) & y > 0)
  i <- i[order(x[i])]
  x <- x[i]; y <- y[i]
  nombre <- "Quiebres recientes ponderados"
  if (length(x) < 6) {
    tr <- vap_tramo(x, y, 0, 1)[0, ]
    return(.resultado(nombre, tr, numeric(0), NULL, "Se necesitan al menos seis tasas positivas.",
                      list(ajuste_por_tramo = TRUE)))
  }
  r <- .ajustes_quiebres_recientes(x, y, alpha)
  q <- r$seleccion
  mostrar <- function(a) if (length(a)) paste(a, collapse = ", ") else "ninguno"
  .resultado(nombre, r$tramos, r$quiebres, r$lineas,
    c("La búsqueda ponderada empieza en los últimos 12 años. En cada ventana se suavizan sus propias tasas y se les da más peso a los años más cercanos al final.",
      "Cada corte requiere p < 0,05 para el cambio de pendiente en el ajuste ponderado sobre la tasa suavizada, una mejora del error superior al 2 % y p < 0,05 en el contraste del mismo corte en las tasas observadas. Estos umbrales son exploratorios.",
      sprintf("Fin de la búsqueda ponderada por %s. Período evaluado por BIC simple hasta %d.", q$motivo, q$fin_historico),
      sprintf("Quiebres por búsqueda reciente: %s. Quiebres históricos por BIC: %s.", mostrar(q$recientes), mostrar(q$historicos)),
      "Si la búsqueda ponderada no fija un corte, el BIC revisa sobre las tasas observadas los años que cubren las dos primeras ventanas, hasta 18. Se fija un corte dentro de los últimos 12 años si separa una tendencia significativa previa de un tramo con distinta clasificación.",
      if (length(q$final_bic)) sprintf("Corte incorporado en la revisión del tramo final: %d.", q$final_bic),
      "Las pausas candidatas de cuatro años dentro de descensos se incorporan si ambos cortes juntos mejoran el BIC de las rectas separadas sobre las tasas observadas.",
      "Si una pausa deja entre ella y un corte un resto de menos de cinco años, ese resto se une al tramo de descenso vecino.",
      if (NROW(r$pausas)) sprintf("Pausas incorporadas: %s.",
        paste(sprintf("%d–%d", r$pausas$desde, r$pausas$hasta), collapse = ", ")),
      "La línea y la VAP se ajustan con las tasas observadas positivas de cada tramo. Los intervalos y valores p son exploratorios y están condicionados a los cortes elegidos."),
    list(quiebres_recientes = sort(c(q$recientes, q$final_bic)), quiebres_historicos = q$historicos,
         fin_historico = q$fin_historico, motivo_bic = q$motivo,
         ajuste_por_tramo = TRUE,
         suavizada = data.frame(anio = x, tasa_suavizada = .suavizar_local(x, y))))
}

# ---- 6. Serie temporal interrumpida (corte fijado a priori) --------------------
# Regresión cuasi-Poisson de las defunciones con offset log(nacidos vivos):
# tendencia previa, cambio de nivel y cambio de pendiente en el año de corte.
m_its <- function(x, def, nv, corte = 2020, alpha = 0.05) {
  ok <- !is.na(def) & !is.na(nv); x <- x[ok]; def <- def[ok]; nv <- nv[ok]
  if (corte - min(x) < 4 || max(x) - corte < 2)
    return(.resultado("Serie temporal interrumpida", vap_tramo(x, def / nv * 1000, min(x), max(x), alpha)[0, ],
                      numeric(0), NULL, "Se necesitan al menos 4 años antes del corte y 3 desde el corte."))
  d <- data.frame(def = def, nv = nv, t = x - corte, post = as.integer(x >= corte))
  d$tpost <- d$t * d$post
  m <- stats::glm(def ~ t + post + tpost + offset(log(nv)), family = stats::quasipoisson, data = d)
  b <- stats::coef(m); V <- stats::vcov(m); gl <- m$df.residual
  tc <- stats::qt(1 - alpha / 2, gl)
  uno <- function(ck) {
    be <- sum(ck * b); ee <- sqrt(as.numeric(t(ck) %*% V %*% ck))
    c(be = be, ee = ee, p = 2 * stats::pt(-abs(be / ee), gl))
  }
  pre <- uno(c(0, 1, 0, 0)); pos <- uno(c(0, 1, 0, 1)); niv <- uno(c(0, 0, 1, 0)); cam <- uno(c(0, 0, 0, 1))
  fila <- function(a, bb, r) data.frame(desde = a, hasta = bb, n = sum(x >= a & x <= bb),
    VAP = 100 * (exp(r["be"]) - 1), LI = 100 * (exp(r["be"] - tc * r["ee"]) - 1),
    LS = 100 * (exp(r["be"] + tc * r["ee"]) - 1), p = r["p"],
    tendencia = clasificar(r["p"], r["be"], alpha))
  tr <- rbind(fila(min(x), corte - 1, pre), fila(corte, max(x), pos))
  aj <- as.vector(stats::fitted(m)) / nv * 1000
  lin <- rbind(data.frame(tramo = 1, anio = x[x < corte], ajustado = aj[x < corte]),
               data.frame(tramo = 2, anio = x[x >= corte], ajustado = aj[x >= corte]))
  fmt <- function(v, d = 2) format(round(v, d), decimal.mark = ",", nsmall = d)
  notas <- c(
    sprintf("Cambio de pendiente en %d: p = %s. Cambio de nivel: razón de tasas %s (IC95%% %s a %s).",
            corte, fmt(cam["p"], 3), fmt(exp(niv["be"])), fmt(exp(niv["be"] - tc * niv["ee"])), fmt(exp(niv["be"] + tc * niv["ee"]))),
    "El año de corte se fija de antemano (por defecto 2020, inicio de la pandemia); el método no lo estima.")
  .resultado("Serie temporal interrumpida", tr, corte, lin, notas,
             list(p_pendiente = unname(cam["p"]), rr_nivel = unname(exp(niv["be"]))))
}

# ---- comparación de métodos ----------------------------------------------------
resumen_metodo <- function(r) {
  t <- r$tramos; u <- tail(t, 1L)
  if (!nrow(u)) u <- t[NA_integer_, ]
  data.frame(metodo = r$metodo, n_quiebres = length(r$quiebres),
             quiebres = if (length(r$quiebres) > 8) sprintf("%d cortes", length(r$quiebres))
                        else if (length(r$quiebres)) paste(r$quiebres, collapse = ", ") else "ninguno",
             ultimo_desde = u$desde, ultimo_hasta = u$hasta, VAP = u$VAP, LI = u$LI, LS = u$LS,
             p = u$p, tendencia = u$etiqueta, stringsAsFactors = FALSE)
}

comparar_metodos <- function(x, y, def = NULL, nv = NULL, h = 5, min_seg = 4, max_jp = 3,
                             nperm = 999, corte_its = 2020, alpha = 0.05, max_bonferroni = 5) {
  l <- list(
    m_quiebres_recientes(x, y, alpha = alpha),
    m_joinpoint(x, y, max_jp, min_seg, "bic_nci", alpha = alpha),
    m_baiperron(x, y, h = h, alpha = alpha),
    m_joinpoint(x, y, max_jp, min_seg, "permutaciones", nperm = nperm, alpha = alpha, vap = "tramo",
                max_bonferroni = max_bonferroni),
    m_joinpoint(x, y, max_jp, min_seg, "bic_simple", alpha = alpha)
  )
  if (!is.null(def) && min(x) <= corte_its - 4 && max(x) >= corte_its + 2) {
    desde <- max(min(x), 2005)
    i <- x >= desde
    l[[length(l) + 1]] <- m_its(x[i], def[i], nv[i], corte = corte_its, alpha = alpha)
  }
  l
}
