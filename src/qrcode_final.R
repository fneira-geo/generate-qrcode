library(qrcode)
library(ggplot2)
library(png)
library(grid)

#' Cuadrado centrado en (cx, cy) con semilado `medio`.
PoligonoCuadrado <- function(cx, cy, medio, id) {
  data.frame(
    x = cx + c(-medio, medio, medio, -medio),
    y = cy + c(-medio, -medio, medio, medio),
    id = id
  )
}

#' Rectangulo definido por sus extremos.
PoligonoRect <- function(xmin, xmax, ymin, ymax, id) {
  data.frame(
    x = c(xmin, xmax, xmax, xmin),
    y = c(ymin, ymin, ymax, ymax),
    id = id
  )
}

#' Circulo centrado en (cx, cy) con radio `medio`.
PoligonoCirculo <- function(cx, cy, medio, id, n_puntos = 48) {
  angulos <- seq(0, 2 * pi, length.out = n_puntos + 1)[-1]
  data.frame(
    x = cx + medio * cos(angulos),
    y = cy + medio * sin(angulos),
    id = id
  )
}

#' Cuadrado con esquinas mixtas: algunas redondeadas, otras rectas.
PoligonoEsquinasMixtas <- function(cx, cy, medio, radio, esquinas_redondeadas, id, n_arco = 10) {
  radio <- min(radio, medio)
  centros_x <- cx + c(medio - radio, -(medio - radio), -(medio - radio), medio - radio)
  centros_y <- cy + c(medio - radio, medio - radio, -(medio - radio), -(medio - radio))
  angulos_ini <- c(0, pi / 2, pi, 3 * pi / 2)
  vx_esquina <- c(1, -1, -1, 1) * medio
  vy_esquina <- c(1, 1, -1, -1) * medio

  esquinas <- lapply(1:4, function(i) {
    if (esquinas_redondeadas[i]) {
      ang <- seq(angulos_ini[i], angulos_ini[i] + pi / 2, length.out = n_arco)
      data.frame(x = centros_x[i] + radio * cos(ang), y = centros_y[i] + radio * sin(ang))
    } else {
      data.frame(x = cx + vx_esquina[i], y = cy + vy_esquina[i])
    }
  })
  puntos <- do.call(rbind, esquinas)
  puntos$id <- id
  puntos
}

PoligonoRedondeado <- function(cx, cy, medio, radio, id, n_arco = 10) {
  PoligonoEsquinasMixtas(cx, cy, medio, radio, rep(TRUE, 4), id, n_arco)
}

PoligonoOjoGato <- function(cx, cy, medio, radio, id, n_arco = 10) {
  PoligonoEsquinasMixtas(cx, cy, medio, radio, c(TRUE, FALSE, TRUE, FALSE), id, n_arco)
}

PoligonoForma <- function(forma, cx, cy, medio, id, radio_rel = 0.35, radio_rel_cateye = 1) {
  switch(
    forma,
    cuadrado = PoligonoCuadrado(cx, cy, medio, id),
    circulo = PoligonoCirculo(cx, cy, medio, id),
    redondeado = PoligonoRedondeado(cx, cy, medio, medio * radio_rel, id),
    cateye = PoligonoOjoGato(cx, cy, medio, medio * radio_rel_cateye, id)
  )
}

RecortarMargenesPng <- function(img, tol = 0.98) {
  dims <- dim(img)
  if (length(dims) == 2) { visible <- img < tol } else {
    canales <- dims[3]
    if (canales >= 3) { visible <- img[,, 1] < tol | img[,, 2] < tol | img[,, 3] < tol } else { visible <- img[,, 1] < tol }
    if (canales %in% c(2, 4)) { visible <- visible & img[,, canales] > 0.02 }
  }
  if (!any(visible)) { return(img) }
  filas <- range(which(rowSums(visible) > 0))
  columnas <- range(which(colSums(visible) > 0))
  if (length(dims) == 2) { img[filas[1]:filas[2], columnas[1]:columnas[2]] } else {
    img[filas[1]:filas[2], columnas[1]:columnas[2], , drop = FALSE]
  }
}

RecortarLogoCirculo <- function(img, feather_px = 2) {
  dims <- dim(img)
  alto <- dims[1]
  ancho <- dims[2]
  canales <- dims[3]
  if (canales == 3) {
    img_rgba <- array(NA, dim = c(alto, ancho, 4))
    img_rgba[,,1:3] <- img
    img_rgba[,,4] <- 1
    img <- img_rgba
  }
  cy <- (alto + 1) / 2
  cx <- (ancho + 1) / 2
  radio <- min(alto, ancho) / 2
  fila_idx <- matrix(1:alto, nrow = alto, ncol = ancho)
  col_idx <- matrix(1:ancho, nrow = alto, ncol = ancho, byrow = TRUE)
  dist <- sqrt((fila_idx - cy)^2 + (col_idx - cx)^2)
  mascara <- pmin(1, pmax(0, (radio - dist) / feather_px + 0.5))
  img[,,4] <- img[,,4] * mascara
  img
}

ConstruirPoligonos <- function(datos, forma, medio, id_inicio = 1) {
  if (nrow(datos) == 0) return(data.frame(x = numeric(0), y = numeric(0), id = integer(0)))
  do.call(rbind, lapply(seq_len(nrow(datos)), function(i) {
    PoligonoForma(forma, datos$x[i], datos$y[i], medio, id = id_inicio + i - 1)
  }))
}

#' Genera un QR Unificado (R) garantizando su legibilidad.
#'
#' @param url Texto o URL a codificar.
#' @param ruta_salida Ruta del PNG de salida.
#' @param ruta_logo Ruta a un PNG para incrustar al centro, o NULL.
#' @param texto_borde Texto para mostrar alrededor del QR, o NULL.
#' @param forma_general "cuadrado", "circulo" o "leaf".
#' @param color_principal Color de modulos, ojos y texto.
#' @param color_fondo Color de fondo del QR.
#' @return La ruta del archivo generado (invisible).
GenerarQr <- function(
  url,
  ruta_salida = "out/qr_final.png",
  ruta_logo = NULL,
  texto_borde = NULL,
  forma_general = c("cuadrado", "circulo", "leaf"),
  color_principal = "#000000",
  color_fondo = "#FFFFFF"
) {
  forma_general <- match.arg(forma_general)
  
  if (forma_general == "cuadrado") {
    estilo_modulos <- "cuadrado"
    forma_ojo <- "cuadrado"
    forma_pupila <- "cuadrado"
    tamano_modulo <- 1
  } else if (forma_general == "circulo") {
    estilo_modulos <- "punto"
    forma_ojo <- "redondeado"
    forma_pupila <- "circulo"
    tamano_modulo <- 0.85
  } else { # leaf
    estilo_modulos <- "continuo"
    forma_ojo <- "cateye"
    forma_pupila <- "redondeado"
    tamano_modulo <- 0.9
  }
  forma_modulo <- switch(estilo_modulos, cuadrado = "cuadrado", punto = "circulo", continuo = "circulo")
  medio_modulo <- tamano_modulo / 2

  matriz <- as.matrix(qr_code(url, ecl = "H"))
  filas_activas <- range(which(rowSums(matriz) > 0))
  cols_activas <- range(which(colSums(matriz) > 0))
  matriz <- matriz[filas_activas[1]:filas_activas[2], cols_activas[1]:cols_activas[2]]
  n <- nrow(matriz)
  
  activos <- which(matriz == 1, arr.ind = TRUE)
  datos_qr <- data.frame(fila = activos[, "row"], col = activos[, "col"])
  
  en_ojo <- (datos_qr$fila <= 7 & datos_qr$col <= 7) |
            (datos_qr$fila <= 7 & datos_qr$col >= n - 6) |
            (datos_qr$fila >= n - 6 & datos_qr$col <= 7)
  datos_qr <- datos_qr[!en_ojo, ]

  frac_logo <- 1 / 7
  modulos_logo <- 0
  if (!is.null(ruta_logo) && file.exists(ruta_logo)) {
    modulos_logo <- min(max(ceiling(n * frac_logo), 9), floor(n / 3))
    modulos_mask <- modulos_logo + 2
    inicio_mask <- (n - modulos_mask) %/% 2 + 1
    fin_mask <- inicio_mask + modulos_mask - 1
    en_mascara <- datos_qr$col >= inicio_mask & datos_qr$col <= fin_mask &
                  datos_qr$fila >= inicio_mask & datos_qr$fila <= fin_mask
    datos_qr <- datos_qr[!en_mascara, ]
  }
  
  datos_qr <- data.frame(x = datos_qr$col, y = n - datos_qr$fila + 1)
  
  poligonos_modulos <- ConstruirPoligonos(datos_qr, forma_modulo, medio_modulo)
  
  if (estilo_modulos == "continuo" && nrow(datos_qr) > 0) {
    claves <- paste(datos_qr$x, datos_qr$y)
    con_der <- datos_qr[paste(datos_qr$x + 1, datos_qr$y) %in% claves, ]
    con_arr <- datos_qr[paste(datos_qr$x, datos_qr$y + 1) %in% claves, ]
    id_sig <- if(nrow(poligonos_modulos)>0) max(poligonos_modulos$id) + 1 else 1
    puentes <- list()
    if (nrow(con_der) > 0) {
      puentes <- c(puentes, lapply(seq_len(nrow(con_der)), function(i) {
        PoligonoRect(con_der$x[i], con_der$x[i] + 1, con_der$y[i] - medio_modulo, con_der$y[i] + medio_modulo, id = id_sig + i - 1)
      }))
      id_sig <- id_sig + nrow(con_der)
    }
    if (nrow(con_arr) > 0) {
      puentes <- c(puentes, lapply(seq_len(nrow(con_arr)), function(i) {
        PoligonoRect(con_arr$x[i] - medio_modulo, con_arr$x[i] + medio_modulo, con_arr$y[i], con_arr$y[i] + 1, id = id_sig + i - 1)
      }))
    }
    poligonos_modulos <- rbind(poligonos_modulos, do.call(rbind, puentes))
  }
  
  centros_ojos <- data.frame(x = c(4, n - 3, 4), y = c(n - 3, n - 3, 4))
  marcos_ext <- ConstruirPoligonos(centros_ojos, forma_ojo, medio = 3.5)
  marcos_int <- ConstruirPoligonos(centros_ojos, forma_ojo, medio = 2.5, id_inicio = 4)
  pupilas <- ConstruirPoligonos(centros_ojos, forma_pupila, medio = 1.5, id_inicio = 7)

  quiet_zone <- 4
  margen_texto <- if (!is.null(texto_borde)) 3 else 0
  
  lim_min <- 0.5 - quiet_zone - margen_texto
  lim_max <- n + 0.5 + quiet_zone + margen_texto
  limites <- c(lim_min, lim_max)
  
  grafico <- ggplot() +
    geom_polygon(data = poligonos_modulos, aes(x = x, y = y, group = id), fill = color_principal) +
    geom_polygon(data = marcos_ext, aes(x = x, y = y, group = id), fill = color_principal) +
    geom_polygon(data = marcos_int, aes(x = x, y = y, group = id), fill = color_fondo) +
    geom_polygon(data = pupilas, aes(x = x, y = y, group = id), fill = color_principal)
    
  if (!is.null(texto_borde)) {
    texto_df <- data.frame(
      x = c(n/2, n/2, lim_min + 1.5, lim_max - 1.5),
      y = c(lim_max - 1.5, lim_min + 1.5, n/2, n/2),
      label = texto_borde,
      angle = c(0, 0, 90, 270)
    )
    grafico <- grafico + geom_text(
      data = texto_df, 
      aes(x = x, y = y, label = label, angle = angle), 
      color = color_principal, 
      size = 14, 
      fontface = "bold"
    )
  }

  grafico <- grafico +
    theme_void() +
    theme(
      panel.background = element_rect(fill = color_fondo, color = NA),
      plot.margin = margin(0, 0, 0, 0)
    ) +
    coord_fixed(xlim = limites, ylim = limites, expand = FALSE)
  
  if (!is.null(ruta_logo) && file.exists(ruta_logo)) {
    logo_img <- readPNG(ruta_logo)
    logo_img <- RecortarMargenesPng(logo_img)
    if (forma_general == "circulo") { logo_img <- RecortarLogoCirculo(logo_img) }
    logo <- rasterGrob(logo_img, interpolate = TRUE)
    centro <- (n + 1) / 2
    medio_logo <- modulos_logo / 2
    grafico <- grafico +
      annotation_custom(logo, xmin = centro - medio_logo, xmax = centro + medio_logo, ymin = centro - medio_logo, ymax = centro + medio_logo)
  }
  
  dir.create(dirname(ruta_salida), showWarnings = FALSE, recursive = TRUE)
  ggsave(ruta_salida, plot = grafico, width = 3000, height = 3000, units = "px", dpi = 300, bg = color_fondo)
  message("QR generado: ", ruta_salida)
  return(invisible(ruta_salida))
}

# --- Bloque de ejecución por defecto ---
if (sys.nframe() == 0 && !interactive()) {
  url_base <- "https://www.google.cl"
  logo_base <- "logo/ML.png"
  
  GenerarQr(url_base, "out/qr_final_basico_R.png", NULL, NULL, "cuadrado")
  GenerarQr(url_base, "out/qr_final_cuadrado_R.png", logo_base, "SMART", "cuadrado", "#046942")
  GenerarQr(url_base, "out/qr_final_leaf_R.png", logo_base, "ESCANEA AQUI", "leaf", "#0F4D44")
}
