# =============================================================================
#  Métodos de análisis de tendencia y puntos de quiebre
#  Observatorio de Mortalidad Infantil (prototipo)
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

# Tramos definidos por años de corte; cada tramo se ajusta por separado y los
# tramos contiguos comparten el año de corte (procedimiento de Bossio et al. 2020).
.tramos_por_cortes <- function(x, y, cortes, alpha = 0.05) {
  lim <- sort(unique(c(min(x), cortes, max(x))))
  tr <- do.call(rbind, lapply(seq_len(length(lim) - 1), function(k) vap_tramo(x, y, lim[k], lim[k + 1], alpha)))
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

# ---- 3. Bai–Perron (método del manuscrito) ------------------------------------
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
  clave <- paste(c(length(x), min(x), max(x), max_jp, min_seg), collapse = "_")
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
      val <- apply(taus, 1, function(t) all(diff(t) >= min_seg))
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

m_joinpoint <- function(x, y, max_jp = 3, min_seg = 4,
                        seleccion = c("bic_nci", "bic_simple", "permutaciones"),
                        nperm = 999, alpha = 0.05, vap = c("modelo", "tramo"), semilla = 1980,
                        max_bonferroni = NULL) {
  seleccion <- match.arg(seleccion); vap <- match.arg(vap)
  ok <- !is.na(y); x <- x[ok]; y <- .piso(y[ok])
  o <- order(x); x <- x[o]; y <- y[o]
  n <- length(x); ly <- matrix(log(y), ncol = 1)
  mods <- .jp_modelos(x, max_jp, min_seg)
  kmax <- length(mods) - 1
  aj <- lapply(0:kmax, function(k) .jp_mejor(mods[[k + 1]], ly, k))
  rss <- sapply(aj, function(a) a$rss)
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
    npar <- if (seleccion == "bic_nci") 2 * (0:kmax) + 2 else (0:kmax) + 2
    bic <- n * log(rss / n) + npar * log(n)
    k <- which.min(bic) - 1
    detalle <- data.frame(quiebres = 0:kmax, SCR = rss, BIC = bic)
    notas <- c(notas, if (seleccion == "bic_nci")
      "BIC que penaliza 2 parámetros por cada quiebre (pendiente y ubicación), como el programa Joinpoint."
      else "BIC que penaliza 1 parámetro por quiebre (no cuenta la ubicación): tiende a aceptar más quiebres.")
  }

  taus <- mods[[k + 1]]$taus[aj[[k + 1]]$cual, ]
  X <- cbind(1, x, if (k > 0) outer(x, taus, function(a, b) pmax(0, a - b)))
  fit <- stats::lm.fit(X, as.vector(ly))
  beta <- fit$coefficients
  gl <- n - ncol(X)
  V <- sum(fit$residuals^2) / gl * solve(crossprod(X))
  lim <- c(min(x), taus, max(x))
  tc <- stats::qt(1 - alpha / 2, gl)
  ajustado <- exp(as.vector(X %*% beta))

  if (vap == "modelo") {
    tr <- do.call(rbind, lapply(seq_len(k + 1), function(j) {
      ck <- rep(0, k + 2); ck[2] <- 1; if (j >= 2) ck[2 + seq_len(j - 1)] <- 1
      be <- sum(ck * beta); ee <- sqrt(as.numeric(t(ck) %*% V %*% ck))
      pv <- 2 * stats::pt(-abs(be / ee), gl); v <- 100 * (exp(be) - 1)
      data.frame(desde = lim[j], hasta = lim[j + 1], n = sum(x >= lim[j] & x <= lim[j + 1]),
                 VAP = v, LI = 100 * (exp(be - tc * ee) - 1), LS = 100 * (exp(be + tc * ee) - 1),
                 p = pv, tendencia = clasificar(pv, v, alpha), beta = be)
    }))
    lin <- do.call(rbind, lapply(seq_len(k + 1), function(j) {
      i <- x >= lim[j] & x <= lim[j + 1]
      data.frame(tramo = j, anio = x[i], ajustado = ajustado[i])
    }))
    notas <- c(notas, "VAP e IC de cada tramo: pendientes del modelo continuo, condicionales a la ubicación de los quiebres.")
  } else {
    r <- .tramos_por_cortes(x, y, taus, alpha); tr <- r$tramos; lin <- r$lineas
    notas <- c(notas, "VAP de cada tramo: regresión log-lineal separada por período (segundo paso de Bossio et al. 2020).")
  }
  dur <- diff(lim)
  aapc <- 100 * (exp(sum(tr$beta * dur) / sum(dur)) - 1)
  nombre <- switch(seleccion, bic_nci = "Joinpoint + BIC", bic_simple = "Joinpoint + BIC sin ubicación",
                   permutaciones = "Joinpoint + test de permutaciones")
  .resultado(nombre, tr, taus, lin, notas, list(detalle = detalle, vapm = aapc))
}

# ---- 5. Segmentación retrospectiva (J. C. Bossio, en desarrollo) ---------------
# Desde el último año hacia atrás, con ventanas crecientes y pruebas t sobre la
# pendiente log-lineal; fusión de tramos contiguos que no difieren.
m_retrospectiva <- function(x, y, alpha = 0.05, ventanas = c(3, 4, 5), alpha_fusion = 0.05) {
  ok <- !is.na(y); x <- x[ok]; y <- y[ok]
  o <- order(x); x <- x[o]; y <- y[o]
  miny <- min(x)
  pt <- function(a, b) vap_tramo(x, y, a, b, alpha)
  como <- function(r, tend = NULL) { if (!is.null(tend)) r$tendencia <- tend; r }

  buscar <- function(L) {
    if (L - 2 >= miny) for (s in (L - 2):miny) {
      r <- pt(s, L)
      if (is.na(r$p)) next
      if (r$p < alpha) return(r)
      for (b in s - (ventanas - 1)) {
        if (b < miny) next
        rb <- pt(b, s)
        if (!is.na(rb$p) && rb$p < alpha) return(como(r, "ESTABLE"))
      }
    }
    r <- pt(miny, L)
    if (!is.na(r$p)) r else NULL
  }

  segs <- list(); L <- max(x)
  while (L >= miny + 2) {
    s <- buscar(L); if (is.null(s)) break
    segs[[length(segs) + 1]] <- s; L <- s$desde
    if (length(segs) >= 50) break
  }
  if (length(segs) > 0 && segs[[length(segs)]]$desde > miny)
    segs[[length(segs)]] <- pt(miny, segs[[length(segs)]]$hasta)

  dif_pend <- function(s1, s2) {
    ee <- sqrt(s1$ee^2 + s2$ee^2)
    gl <- (s1$ee^2 + s2$ee^2)^2 / (s1$ee^4 / (s1$n - 2) + s2$ee^4 / (s2$n - 2))
    2 * stats::pt(-abs((s1$beta - s2$beta) / ee), gl)
  }
  fusionar <- function(s1, s2) {
    if (s1$tendencia == "ESTABLE" && s2$tendencia == "ESTABLE") return(TRUE)
    if (s1$tendencia == s2$tendencia && s1$tendencia %in% c("DESCENSO", "AUMENTO")) {
      p <- dif_pend(pt(s1$desde, s1$hasta), pt(s2$desde, s2$hasta))
      return(!is.na(p) && p > alpha_fusion)
    }
    FALSE
  }
  repeat {
    cambio <- FALSE; out <- list(); i <- 1
    while (i <= length(segs)) {
      if (i < length(segs) && fusionar(segs[[i]], segs[[i + 1]])) {
        out[[length(out) + 1]] <- pt(segs[[i + 1]]$desde, segs[[i]]$hasta); i <- i + 2; cambio <- TRUE
      } else { out[[length(out) + 1]] <- segs[[i]]; i <- i + 1 }
    }
    segs <- out
    if (!cambio) break
  }
  tr <- do.call(rbind, rev(segs))
  lin <- do.call(rbind, lapply(seq_len(nrow(tr)), function(k) {
    aa <- seq(tr$desde[k], tr$hasta[k])
    data.frame(tramo = k, anio = aa, ajustado = exp(tr$a0[k] + tr$beta[k] * aa))
  }))
  .resultado("Segmentación retrospectiva (en desarrollo)", tr, tr$desde[-1], lin,
             c("Método en desarrollo (J. C. Bossio). Los tramos se construyen desde el último año hacia atrás.",
               "Usa muchas pruebas t sin corrección por comparaciones múltiples: los valores p son orientativos."))
}

# ---- 6. Segmentación descriptiva por signos (J. C. Bossio, en desarrollo) ------
# Regla de tres signos (sube, baja, igual) aplicada de atrás hacia adelante.
m_signos <- function(x, y, alpha = 0.05, decimales = 2) {
  ok <- !is.na(y); x <- x[ok]; y <- y[ok]
  o <- order(x); x <- x[o]; y <- y[o]
  n <- length(y)
  yr <- round(y, decimales)               # los empates dependen del redondeo de la tasa
  s <- sign(yr[-1] - yr[-n])
  segs <- list(); fin <- n
  while (fin >= 3) {
    d1 <- s[fin - 1]; d2 <- s[fin - 2]
    if (d1 == 1 && d2 == 1) { dir <- "subiendo"; ds <- 1 }
    else if (d1 == -1 && d2 == -1) { dir <- "bajando"; ds <- -1 }
    else { dir <- "estable"; ds <- 0 }
    corte <- NA
    if (dir == "estable") {
      prev <- d1; j <- fin - 2
      while (j >= 1) { g <- s[j]; if (g != 0 && g == prev) { corte <- j; break }; prev <- g; j <- j - 1 }
    } else {
      consec <- 0; j <- fin - 3
      while (j >= 1) {
        g <- s[j]
        if (g == ds) consec <- 0 else { consec <- consec + 1; if (consec >= 2) { corte <- j; break } }
        j <- j - 1
      }
    }
    ini <- if (is.na(corte)) 1 else corte + 2
    ini <- min(ini, fin - 2)
    segs[[length(segs) + 1]] <- data.frame(desde = x[ini], hasta = x[fin], etiqueta = dir)
    fin <- ini
  }
  sg <- do.call(rbind, rev(segs))
  tr <- do.call(rbind, lapply(seq_len(nrow(sg)), function(k) vap_tramo(x, y, sg$desde[k], sg$hasta[k], alpha)))
  tr$etiqueta <- sg$etiqueta
  tr$tendencia <- c(subiendo = "AUMENTO", bajando = "DESCENSO", estable = "ESTABLE")[sg$etiqueta]
  lin <- do.call(rbind, lapply(seq_len(nrow(tr)), function(k) {
    aa <- seq(tr$desde[k], tr$hasta[k])
    data.frame(tramo = k, anio = aa, ajustado = exp(tr$a0[k] + tr$beta[k] * aa))
  }))
  .resultado("Segmentación descriptiva por signos (en desarrollo)", tr, tr$desde[-1], lin,
             c("Método en desarrollo (J. C. Bossio). La clasificación es descriptiva: depende solo de si cada valor sube o baja respecto del anterior.",
               sprintf("Los signos se calculan con la tasa redondeada a %d decimales; cambiar el redondeo puede cambiar los tramos.", decimales),
               "La VAP y el valor p de cada tramo se muestran como referencia; no intervienen en la segmentación."))
}

# Comportamiento actual descriptivo (regla de los últimos 3 valores, confirmada con un 4.º año).
comportamiento_actual <- function(x, y) {
  ok <- !is.na(y); x <- x[ok]; y <- y[ok]; n <- length(y)
  if (n < 3) return(list(direccion = NA_character_, desde = NA, hasta = NA))
  sube <- y[n - 2] < y[n - 1] && y[n - 1] < y[n]
  baja <- y[n - 2] > y[n - 1] && y[n - 1] > y[n]
  if (sube || baja) {
    i <- n
    while (i > 1 && ((sube && y[i - 1] < y[i]) || (baja && y[i - 1] > y[i]))) i <- i - 1
    if (n - i + 1 >= 4) return(list(direccion = if (sube) "subiendo" else "bajando", desde = x[i], hasta = x[n]))
  }
  list(direccion = "estable", desde = x[n - 2], hasta = x[n])
}

# ---- 7. Serie temporal interrumpida (corte fijado a priori) --------------------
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
  t <- r$tramos; u <- t[nrow(t), ]
  data.frame(metodo = r$metodo, n_quiebres = length(r$quiebres),
             quiebres = if (length(r$quiebres)) paste(r$quiebres, collapse = ", ") else "ninguno",
             ultimo_desde = u$desde, ultimo_hasta = u$hasta, VAP = u$VAP, LI = u$LI, LS = u$LS,
             p = u$p, tendencia = u$etiqueta, stringsAsFactors = FALSE)
}

comparar_metodos <- function(x, y, def = NULL, nv = NULL, h = 5, min_seg = 4, max_jp = 3,
                             nperm = 999, corte_its = 2020, alpha = 0.05, max_bonferroni = 5) {
  l <- list(
    m_baiperron(x, y, h = h, alpha = alpha),
    m_joinpoint(x, y, max_jp, min_seg, "permutaciones", nperm = nperm, alpha = alpha, vap = "tramo",
                max_bonferroni = max_bonferroni),
    m_joinpoint(x, y, max_jp, min_seg, "bic_nci", alpha = alpha),
    m_joinpoint(x, y, max_jp, min_seg, "bic_simple", alpha = alpha),
    m_retrospectiva(x, y, alpha = alpha),
    m_signos(x, y, alpha = alpha)
  )
  if (!is.null(def) && min(x) <= corte_its - 4 && max(x) >= corte_its + 2) {
    desde <- max(min(x), 2005)
    i <- x >= desde
    l[[length(l) + 1]] <- m_its(x[i], def[i], nv[i], corte = corte_its, alpha = alpha)
  }
  l
}
