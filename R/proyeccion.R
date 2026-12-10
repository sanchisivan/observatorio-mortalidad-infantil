# Adaptación de la app de proyección de tuberculosis a nacidos vivos y defunciones.
.ajustar_conteos <- function(d) {
  formula <- def ~ t + offset(log(nv))
  nb <- tryCatch(suppressWarnings(MASS::glm.nb(formula, data = d)), error = function(e) NULL)
  if (!is.null(nb) && isTRUE(nb$converged) && is.null(nb$th.warn) && all(is.finite(stats::coef(nb)))) return(nb)
  stats::glm(formula, data = d, family = stats::poisson())
}

proyectar_mortalidad <- function(anio, def, nv, horizonte, cambio_nv) {
  stopifnot(length(anio) == length(def), length(anio) == length(nv))
  i <- order(anio)
  anio <- anio[i]; def <- def[i]; nv <- nv[i]
  if (length(anio) < 8L || any(!is.finite(anio)) || any(diff(anio) != 1) ||
      any(!is.finite(def) | def < 0 | !is.finite(nv) | nv <= 0)) {
    stop("Elegí al menos ocho años consecutivos con nacimientos y defunciones registrados.")
  }
  if (!is.finite(horizonte) || horizonte != round(horizonte) || horizonte < 1 || horizonte > 10 ||
      !is.finite(cambio_nv) || cambio_nv <= -100) stop("Revisá el horizonte y el cambio anual de nacimientos.")
  fin <- tail(anio, 1)
  pasos <- seq_len(horizonte)
  futuros <- round(tail(nv, 1) * (1 + cambio_nv / 100)^pasos)
  if (any(!is.finite(futuros) | futuros < 1)) stop("El escenario debe producir al menos un nacido vivo en cada año.")
  d <- data.frame(anio, t = anio - fin, def, nv, tasa = def / nv * 1000)
  destino <- data.frame(anio = fin + pasos, t = pasos, nv = futuros)

  if (any(def < 20)) {
    # El modo de conteos de la app original admite años con cero defunciones.
    r <- .ajustes_quiebres_recientes(anio, pmax(d$tasa, 1e-6), suavizar_en_log = TRUE)
    inicio <- tail(r$tramos$desde, 1L)
    ultimo <- d[d$anio >= inicio, ]
    if (nrow(ultimo) < 3L || sum(ultimo$def) == 0) stop("El último tramo tiene pocos datos para ajustar la proyección de defunciones.")
    m <- .ajustar_conteos(ultimo)
    if (!isTRUE(m$converged) || any(!is.finite(stats::coef(m)))) stop("No se pudo estimar el modelo de defunciones para el último tramo.")
    modelo <- if (inherits(m, "negbin")) "Regresión binomial negativa" else "Regresión de Poisson"
    # Media del último tramo, con incertidumbre de la media tomada del ajuste global.
    media <- as.numeric(stats::predict(m, newdata = destino, type = "link"))
    global <- .ajustar_conteos(d)
    ee <- as.numeric(stats::predict(global, newdata = destino, type = "link", se.fit = TRUE)$se.fit)
    delta <- stats::qnorm(.975) * ee
    pred <- exp(cbind(media, media - delta, media + delta)) / futuros * 1000
    tipo_intervalo <- "Intervalo orientativo del 95 % para la media"
    regla <- "Hubo al menos un año con menos de 20 defunciones. En este caso se estima el número medio de defunciones a partir de la tendencia del último tramo y de los nacimientos supuestos. La franja refleja la incertidumbre sobre ese promedio, calculada con la serie completa."
  } else {
    r <- m_quiebres_recientes(anio, d$tasa, def = d$def)
    tr <- tail(r$tramos, 1L)
    inicio <- tr$desde
    ultimo <- d[d$anio >= inicio, ]
    z <- log(pmax(.suavizar_local(ultimo$anio, ultimo$tasa), 1e-6))
    con_tendencia <- is.finite(tr$p) && tr$p < 0.05
    modelo <- if (con_tendencia) "Holt con tendencia amortiguada" else "Suavizado exponencial simple"
    regla <- if (con_tendencia)
      "El análisis detectó una tendencia en el último tramo. La proyección prolonga esa dirección, con cambios cada vez menores a medida que pasan los años."
    else "Los datos del último tramo no permiten distinguir con claridad un aumento o un descenso. Por eso se proyecta el mismo nivel de mortalidad para cada año, dando más peso a las tasas recientes al estimarlo."
    if (diff(range(z)) <= sqrt(.Machine$double.eps)) {
      pred <- matrix(exp(tail(z, 1)), nrow = horizonte, ncol = 3)
      modelo <- "Nivel constante"
      regla <- "La tasa suavizada del último tramo es constante. El modelo estima el mismo nivel para todos los años proyectados."
    } else {
      fit <- if (con_tendencia) {
        withCallingHandlers(forecast::holt(z, h = horizonte, level = 95, damped = TRUE),
          warning = function(w) {
            if (grepl("Not enough data to use damping", conditionMessage(w), fixed = TRUE))
              invokeRestart("muffleWarning")
          })
      } else forecast::ses(z, h = horizonte, level = 95)
      if (con_tendencia && !identical(fit$model$components[4], "TRUE")) {
        modelo <- "Holt con tendencia lineal"
        regla <- "El análisis detectó una tendencia en el último tramo. Como hay pocos años para estimar cuánto podría moderarse, la proyección mantiene el ritmo reciente."
      }
      pred <- exp(cbind(as.numeric(fit$mean), as.numeric(fit$lower), as.numeric(fit$upper)))
    }
    tipo_intervalo <- "Intervalo de predicción del 95 % para la tasa suavizada"
  }
  if (any(!is.finite(pred) | pred < 0) || any(pred[, 1] > 1000)) {
    stop("El modelo o el escenario arroja valores fuera del rango de la tasa.")
  }
  tabla <- data.frame(anio = destino$anio, nacidos_vivos_supuesto = futuros,
                      tasa_proyectada = pred[, 1], tasa_li = pred[, 2], tasa_ls = pred[, 3],
                      defunciones_proyectadas = pred[, 1] * futuros / 1000,
                      defunciones_li = pred[, 2] * futuros / 1000,
                      defunciones_ls = pred[, 3] * futuros / 1000)
  list(tabla = tabla, historico = d, inicio = inicio, fin = fin, modelo = modelo, regla = regla,
       tipo_intervalo = tipo_intervalo, cambio_nv = cambio_nv)
}
