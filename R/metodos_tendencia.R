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

# ---- 5. Segmentación por rachas de signo (J. C. Bossio, 2026) -------------------
# La «pregunta recursiva»: ¿qué está pasando ahora?, ¿es lo mismo que el año
# anterior?, ¿y que el anterior? Se toma el signo de cada cambio anual y se
# recorre la serie desde el último año hacia atrás:
#   - los signos iguales consecutivos forman rachas: 2 o más bajas = descenso,
#     2 o más subas = aumento, un cambio aislado = tramo breve de 2 años;
#   - si los cambios más recientes alternan (2 o más signos aislados seguidos),
#     esos años forman un único tramo «estable».
# Los tramos no se fusionan. Ritmo: VAP log-lineal (tramos de 3 años o más) o
# cambio porcentual con prueba z de dos proporciones (tramos de 2 años).
CLASES_RACHAS <- c(DESCENSO = "DESCENSO", DESCENSO_NS = "Descenso n.s.", DESCENSO_BREVE = "Descenso breve",
                   ESTABLE = "Estable", AUMENTO_NS = "Aumento n.s.", AUMENTO_BREVE = "Aumento breve",
                   AUMENTO = "AUMENTO")

m_rachas <- function(x, y, def = NULL, nv = NULL, alpha = 0.05) {
  ok <- !is.na(y); o <- order(x[ok])
  x <- x[ok][o]; y <- y[ok][o]
  conteos <- !is.null(def) && !is.null(nv)
  if (conteos) { def <- def[ok][o]; nv <- nv[ok][o] }
  n <- length(y)
  if (n < 3) return(.resultado("Rachas de signo", vap_tramo(x, y, min(x), max(x), alpha)[0, ], numeric(0), NULL,
                               "Se necesitan al menos 3 años."))
  s <- sign(y[-1] - y[-n])
  r <- rle(s)
  fin <- cumsum(r$lengths); ini <- fin - r$lengths + 1
  k <- rev(seq_along(fin))                          # rachas, de la más reciente a la más antigua
  ini <- ini[k]; fin <- fin[k]; sg <- r$values[k]; largo <- r$lengths[k]
  m <- match(TRUE, largo >= 2, nomatch = length(largo) + 1) - 1   # signos aislados al final de la serie
  segs <- list()
  if (m >= 2) {
    segs[[1]] <- data.frame(i = ini[m], j = n, dir = "estable")
    resto <- if (m < length(largo)) (m + 1):length(largo) else integer(0)
  } else resto <- seq_along(largo)
  for (q in resto) segs[[length(segs) + 1]] <-
    data.frame(i = ini[q], j = fin[q] + 1, dir = if (sg[q] == -1) "descenso" else "aumento")
  segs <- do.call(rbind, rev(segs))                 # del tramo más antiguo al más reciente

  tr <- do.call(rbind, lapply(seq_len(nrow(segs)), function(q) {
    i <- segs$i[q]; j <- segs$j[q]; dir <- segs$dir[q]
    if (j - i >= 2) {
      f <- vap_tramo(x, y, x[i], x[j], alpha)
      f$tendencia <- if (dir == "estable") "ESTABLE"
                     else paste0(toupper(dir), if (!is.na(f$p) && f$p < alpha) "" else "_NS")
    } else {
      p <- NA_real_; cambio <- (y[j] / y[i] - 1) * 100
      if (conteos) {
        p1 <- def[i] / nv[i]; p2 <- def[j] / nv[j]; pc <- (def[i] + def[j]) / (nv[i] + nv[j])
        cambio <- (p2 / p1 - 1) * 100
        p <- 2 * stats::pnorm(-abs((p1 - p2) / sqrt(pc * (1 - pc) * (1 / nv[i] + 1 / nv[j]))))
      }
      f <- data.frame(desde = x[i], hasta = x[j], n = 2L, VAP = cambio, LI = NA_real_, LS = NA_real_, p = p,
                      tendencia = paste0(toupper(dir), "_BREVE"), beta = NA_real_, ee = NA_real_, a0 = NA_real_)
    }
    f
  }))
  tr$etiqueta <- unname(CLASES_RACHAS[tr$tendencia])
  lin <- do.call(rbind, lapply(seq_len(nrow(tr)), function(q) {
    aa <- x[x >= tr$desde[q] & x <= tr$hasta[q]]
    data.frame(tramo = q, anio = aa,
               ajustado = if (is.na(tr$beta[q])) y[match(aa, x)] else exp(tr$a0[q] + tr$beta[q] * aa))
  }))
  .resultado("Rachas de signo", tr, tr$desde[-1], lin,
             c("Los tramos surgen del signo de cada cambio anual, leídos desde el último año hacia atrás, y no se fusionan.",
               "Tramos de 3 años o más: VAP de una regresión log-lineal y prueba t. Tramos breves (2 años): cambio porcentual entre los dos años y prueba z de diferencia de proporciones (defunciones sobre nacidos vivos), sin intervalo de confianza.",
               "«Estable»: en los últimos años la tasa alterna subas y bajas. «n.s.»: la tasa se mueve en una sola dirección, pero sin significación estadística (p ≥ 0,05)."))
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
  t <- r$tramos; u <- t[nrow(t), ]
  data.frame(metodo = r$metodo, n_quiebres = length(r$quiebres),
             quiebres = if (length(r$quiebres) > 8) sprintf("%d cortes", length(r$quiebres))
                        else if (length(r$quiebres)) paste(r$quiebres, collapse = ", ") else "ninguno",
             ultimo_desde = u$desde, ultimo_hasta = u$hasta, VAP = u$VAP, LI = u$LI, LS = u$LS,
             p = u$p, tendencia = u$etiqueta, stringsAsFactors = FALSE)
}

comparar_metodos <- function(x, y, def = NULL, nv = NULL, h = 5, min_seg = 4, max_jp = 3,
                             nperm = 999, corte_its = 2020, alpha = 0.05, max_bonferroni = 5) {
  l <- list(
    m_baiperron(x, y, h = h, alpha = alpha),
    m_rachas(x, y, def, nv, alpha = alpha),
    m_joinpoint(x, y, max_jp, min_seg, "permutaciones", nperm = nperm, alpha = alpha, vap = "tramo",
                max_bonferroni = max_bonferroni),
    m_joinpoint(x, y, max_jp, min_seg, "bic_nci", alpha = alpha),
    m_joinpoint(x, y, max_jp, min_seg, "bic_simple", alpha = alpha)
  )
  if (!is.null(def) && min(x) <= corte_its - 4 && max(x) >= corte_its + 2) {
    desde <- max(min(x), 2005)
    i <- x >= desde
    l[[length(l) + 1]] <- m_its(x[i], def[i], nv[i], corte = corte_its, alpha = alpha)
  }
  l
}
