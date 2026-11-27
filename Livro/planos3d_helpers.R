# ---------------------------------------------------------------------------
# Planos fatoriais em 3D interativo (girar, aproximar, passar o mouse) — MATD48
# ---------------------------------------------------------------------------
# Compartilhado entre Livro/ (bookdown) e Aulas2026/ (xaringan), como os outros
# *_helpers.R: no livro, source("planos3d_helpers.R") no setup do capítulo; nos
# slides, source("../Livro/planos3d_helpers.R").
#
# Usa plotly (htmlwidget): no HTML o leitor gira o cubo com o mouse, aproxima
# com a roda e vê o valor de cada ponto ao passar o mouse. No PDF do livro
# (knitr::is_latex_output()) não há widget: cada função desenha a mesma figura
# estática com scatterplot3d, para o PDF não perder a figura.
#
# Todas as funções trabalham em unidades CODIFICADAS (-1, 0, +1, ±alpha).
#
# Funções:
#   plano3d(pontos, ...)            pontos genéricos coloridos por grupo, com o
#                                   cubo [-1,1]^3 de referência (fração, blocos,
#                                   3^k, CCD...)
#   cubo_fatorial(dados, ...)       o 2^3 clássico: vértices com a média da
#                                   resposta (cor + rótulo em notação de Yates)
#   superficie3d(f, ...)            superfície de resposta z = f(x1, x2), com os
#                                   pontos do delineamento por cima
#   grade_fatorial(niveis, ...)     todas as combinações de k = 3 fatores (útil
#                                   para 3^3, ou para destacar uma fração)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages(library(plotly))

# Cores por grupo (mesma família de tons dos diagramas de Hasse).
.p3d_cores <- c("#1f6fb2", "#c46a00", "#2e8b57", "#b03030", "#6a3fa0",
                "#5b6b7f", "#b8860b", "#0f8b8d")

# Arestas do cubo [-1,1]^3 como uma única linha com quebras (NA).
.p3d_arestas_cubo <- function(lim = 1) {
  v <- expand.grid(x = c(-lim, lim), y = c(-lim, lim), z = c(-lim, lim))
  segs <- list()
  for (i in 1:7) for (j in (i + 1):8) {
    if (sum(v[i, ] != v[j, ]) == 1) segs[[length(segs) + 1]] <- rbind(v[i, ], v[j, ], NA)
  }
  do.call(rbind, segs)
}

# Notação de Yates de um vértice codificado: letras minúsculas dos fatores em +1.
yates_rotulo <- function(x1, x2, x3, letras = c("a", "b", "c")) {
  vapply(seq_along(x1), function(i) {
    s <- paste0(letras[c(x1[i], x2[i], x3[i]) > 0], collapse = "")
    if (s == "") "(1)" else s
  }, character(1))
}

.p3d_cena <- function(nomes, lim) {
  eixo <- function(t) list(title = t, range = c(-lim, lim) * 1.15, zeroline = FALSE,
                           tickvals = if (lim <= 1.05) c(-1, 0, 1) else NULL,
                           backgroundcolor = "#fafbfc", showbackground = TRUE,
                           gridcolor = "#e3e6ea")
  list(xaxis = eixo(nomes[1]), yaxis = eixo(nomes[2]), zaxis = eixo(nomes[3]),
       aspectmode = "cube",
       camera = list(eye = list(x = 1.75, y = -1.2, z = 0.85)))
}

.p3d_estatico <- function(pontos, nomes, titulo, cubo = TRUE, lim = 1) {
  grupos <- factor(pontos$grupo)
  s3d <- scatterplot3d::scatterplot3d(
    pontos$x1, pontos$x2, pontos$x3, color = .p3d_cores[as.integer(grupos)],
    pch = 19, cex.symbols = 1.6, xlab = nomes[1], ylab = nomes[2], zlab = nomes[3],
    xlim = c(-lim, lim) * 1.15, ylim = c(-lim, lim) * 1.15, zlim = c(-lim, lim) * 1.15,
    main = titulo, angle = 40, box = FALSE, grid = FALSE)
  if (cubo) {
    a <- .p3d_arestas_cubo()
    for (k in seq(1, nrow(a), by = 3))
      s3d$points3d(a$x[k:(k + 1)], a$y[k:(k + 1)], a$z[k:(k + 1)], type = "l", col = "grey55")
  }
  if (!is.null(pontos$rotulo)) {
    xy <- s3d$xyz.convert(pontos$x1, pontos$x2, pontos$x3)
    text(xy$x, xy$y, pontos$rotulo, pos = 3, cex = 0.8)
  }
  if (nlevels(grupos) > 1)
    legend("topleft", legend = levels(grupos), col = .p3d_cores[seq_len(nlevels(grupos))],
           pch = 19, bty = "n", cex = 0.85)
  invisible(NULL)
}

#' Pontos de um delineamento em 3 fatores (codificados), coloridos por grupo
#'
#' @param pontos data.frame com x1, x2, x3 e, opcionalmente, `grupo` (fração,
#'   bloco, tipo de ponto do CCD...), `rotulo` (texto ao lado do ponto) e `info`
#'   (texto extra mostrado ao passar o mouse)
#' @param nomes  nomes dos três eixos
#' @param cubo   desenhar as arestas do cubo [-1, 1]^3
#' @param conectar lista opcional de pares de índices de linha a ligar por
#'   segmentos (p.ex. os braços axiais do CCD)
#' @param altura altura do widget em px (no slide, ~430 cabe com título)
plano3d <- function(pontos, nomes = c("A", "B", "C"), titulo = NULL, cubo = TRUE,
                    conectar = NULL, tamanho_ponto = 9, altura = 430, largura = NULL) {
  if (is.null(pontos$grupo)) pontos$grupo <- "Pontos"
  pontos$grupo <- factor(pontos$grupo, levels = unique(pontos$grupo))
  lim <- max(1, max(abs(c(pontos$x1, pontos$x2, pontos$x3))))
  if (isTRUE(knitr::is_latex_output())) return(.p3d_estatico(pontos, nomes, titulo, cubo, lim))

  hover <- sprintf("%s = %s<br>%s = %s<br>%s = %s%s%s",
                   nomes[1], signif(pontos$x1, 3), nomes[2], signif(pontos$x2, 3),
                   nomes[3], signif(pontos$x3, 3),
                   if (!is.null(pontos$rotulo)) paste0("<br><b>", pontos$rotulo, "</b>") else "",
                   if (!is.null(pontos$info)) paste0("<br>", pontos$info) else "")
  p <- plot_ly(height = altura, width = largura)
  if (cubo) {
    a <- .p3d_arestas_cubo()
    p <- add_trace(p, x = a$x, y = a$y, z = a$z, type = "scatter3d", mode = "lines",
                   line = list(color = "#9aa3ad", width = 3), hoverinfo = "skip",
                   showlegend = FALSE)
  }
  if (!is.null(conectar)) for (par in conectar) {
    p <- add_trace(p, x = pontos$x1[par], y = pontos$x2[par], z = pontos$x3[par],
                   type = "scatter3d", mode = "lines", hoverinfo = "skip", showlegend = FALSE,
                   line = list(color = "#c46a00", width = 4, dash = "dash"))
  }
  for (g in seq_along(levels(pontos$grupo))) {
    sel <- pontos$grupo == levels(pontos$grupo)[g]
    p <- add_trace(p, x = pontos$x1[sel], y = pontos$x2[sel], z = pontos$x3[sel],
                   type = "scatter3d", mode = if (!is.null(pontos$rotulo)) "markers+text" else "markers",
                   name = levels(pontos$grupo)[g],
                   text = if (!is.null(pontos$rotulo)) pontos$rotulo[sel] else NULL,
                   textposition = if (!is.null(pontos$rotulo)) "top center" else NULL,
                   textfont = if (!is.null(pontos$rotulo)) list(size = 13) else NULL,
                   hovertext = hover[sel], hoverinfo = "text",
                   marker = list(size = tamanho_ponto, color = .p3d_cores[(g - 1) %% 8 + 1],
                                 line = list(color = "white", width = 1)))
  }
  layout(p, title = if (!is.null(titulo)) list(text = titulo, font = list(size = 15)) else NULL,
         scene = .p3d_cena(nomes, lim), margin = list(l = 0, r = 0, b = 0, t = if (is.null(titulo)) 0 else 35),
         legend = list(orientation = "h", y = -0.02)) |>
    config(displaylogo = FALSE, modeBarButtonsToRemove = list("toImage"))
}

#' O cubo do 2^3 com a resposta média em cada vértice
#'
#' @param dados    data.frame com três colunas de fatores em -1/+1 (ou fatores
#'   de dois níveis, recodificados na ordem dos níveis) e a resposta
#' @param fatores  nomes das três colunas de fatores
#' @param resposta nome da coluna de resposta (NULL desenha só o plano)
#' @param letras   letras da notação de Yates
cubo_fatorial <- function(dados, fatores, resposta = NULL, nomes = fatores,
                          letras = tolower(substr(fatores, 1, 1)), titulo = NULL,
                          altura = 430, digitos = 1) {
  cod <- function(v) if (is.numeric(v)) sign(v) else ifelse(as.integer(factor(v)) == 1, -1, 1)
  d <- data.frame(x1 = cod(dados[[fatores[1]]]), x2 = cod(dados[[fatores[2]]]),
                  x3 = cod(dados[[fatores[3]]]))
  if (!is.null(resposta)) d$y <- dados[[resposta]] else d$y <- NA_real_
  m <- aggregate(y ~ x1 + x2 + x3, data = transform(d, y = ifelse(is.na(y), 0, y)),
                 FUN = mean, na.action = na.pass)
  n <- aggregate(y ~ x1 + x2 + x3, data = transform(d, y = 1), FUN = length)
  m$n <- n$y
  m$yates <- yates_rotulo(m$x1, m$x2, m$x3, letras)
  tem_y <- !is.null(resposta)
  m$rotulo <- if (tem_y) sprintf("%s: %s", m$yates, format(round(m$y, digitos), nsmall = digitos)) else m$yates
  m$info <- if (tem_y) sprintf("média de %d obs.", m$n) else NULL

  if (isTRUE(knitr::is_latex_output())) {
    m$grupo <- "Tratamentos"
    return(.p3d_estatico(m, nomes, titulo))
  }
  a <- .p3d_arestas_cubo()
  hover <- sprintf("<b>%s</b><br>%s = %+d, %s = %+d, %s = %+d%s",
                   m$yates, nomes[1], m$x1, nomes[2], m$x2, nomes[3], m$x3,
                   if (tem_y) sprintf("<br>média = %s (n = %d)", round(m$y, 3), m$n) else "")
  plot_ly(height = altura) |>
    add_trace(x = a$x, y = a$y, z = a$z, type = "scatter3d", mode = "lines",
              line = list(color = "#9aa3ad", width = 4), hoverinfo = "skip", showlegend = FALSE) |>
    add_trace(x = m$x1, y = m$x2, z = m$x3, type = "scatter3d", mode = "markers+text",
              text = m$rotulo, textposition = "top center", textfont = list(size = 13),
              hovertext = hover, hoverinfo = "text", showlegend = FALSE,
              marker = if (tem_y)
                list(size = 11, color = m$y, colorscale = "Viridis", showscale = TRUE,
                     colorbar = list(title = resposta, len = 0.6), line = list(color = "white", width = 1))
              else list(size = 10, color = "#1f6fb2")) |>
    layout(title = if (!is.null(titulo)) list(text = titulo, font = list(size = 15)) else NULL,
           scene = .p3d_cena(nomes, 1),
           margin = list(l = 0, r = 0, b = 0, t = if (is.null(titulo)) 0 else 35)) |>
    config(displaylogo = FALSE)
}

#' Superfície de resposta z = f(x1, x2) com os pontos do delineamento
#'
#' @param f       função vetorizada f(x1, x2) (p.ex. a partir de predict() de
#'   um lm de segunda ordem)
#' @param faixa   limites dos dois eixos (codificados)
#' @param pontos  data.frame opcional com x1, x2, y (observações) e `grupo`
superficie3d <- function(f, faixa = c(-1.5, 1.5), nomes = c("x1", "x2", "ŷ"),
                         pontos = NULL, titulo = NULL, n = 40, altura = 450) {
  g1 <- seq(faixa[1], faixa[2], length.out = n)
  g2 <- seq(faixa[1], faixa[2], length.out = n)
  z <- outer(g1, g2, f)
  if (isTRUE(knitr::is_latex_output())) {
    print(lattice::wireframe(z ~ rep(g1, n) * rep(g2, each = n), drape = TRUE,
                             xlab = nomes[1], ylab = nomes[2], zlab = nomes[3], main = titulo,
                             screen = list(z = 40, x = -60), colorkey = FALSE))
    return(invisible(NULL))
  }
  p <- plot_ly(height = altura) |>
    add_surface(x = g1, y = g2, z = t(z), colorscale = "Viridis", opacity = 0.9,
                contours = list(z = list(show = TRUE, usecolormap = TRUE, project = list(z = TRUE))),
                colorbar = list(title = nomes[3], len = 0.6),
                hovertemplate = paste0(nomes[1], " = %{x:.2f}<br>", nomes[2], " = %{y:.2f}<br>",
                                       nomes[3], " = %{z:.2f}<extra></extra>"))
  if (!is.null(pontos)) {
    if (is.null(pontos$grupo)) pontos$grupo <- "Observações"
    pontos$grupo <- factor(pontos$grupo, levels = unique(pontos$grupo))
    for (g in seq_along(levels(pontos$grupo))) {
      sel <- pontos$grupo == levels(pontos$grupo)[g]
      p <- add_trace(p, x = pontos$x1[sel], y = pontos$x2[sel], z = pontos$y[sel],
                     type = "scatter3d", mode = "markers", name = levels(pontos$grupo)[g],
                     marker = list(size = 5, color = .p3d_cores[(g - 1) %% 8 + 1],
                                   line = list(color = "white", width = 1)))
    }
  }
  layout(p, title = if (!is.null(titulo)) list(text = titulo, font = list(size = 15)) else NULL,
         scene = list(xaxis = list(title = nomes[1]), yaxis = list(title = nomes[2]),
                      zaxis = list(title = nomes[3]),
                      camera = list(eye = list(x = 1.6, y = -1.6, z = 1.0))),
         margin = list(l = 0, r = 0, b = 0, t = if (is.null(titulo)) 0 else 35),
         legend = list(orientation = "h", y = -0.02)) |>
    config(displaylogo = FALSE)
}

#' Todas as combinações de três fatores com os níveis dados (codificados)
#'
#' @param niveis vetor de níveis codificados, p.ex. c(-1, 0, 1) para o 3^3
#' @param grupo  função opcional (x1, x2, x3) -> rótulo de grupo, p.ex. para
#'   pintar a fração (ABC = +1 vs -1) ou os blocos de um 3^3 confundido
grade_fatorial <- function(niveis = c(-1, 1), grupo = NULL) {
  g <- expand.grid(x1 = niveis, x2 = niveis, x3 = niveis)
  if (!is.null(grupo)) g$grupo <- grupo(g$x1, g$x2, g$x3)
  g
}
