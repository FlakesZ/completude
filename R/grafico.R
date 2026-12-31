#' Gráfico da incompletude
#'
#' Desenha o resultado de [completude()]. Sem grupos, faz barras, do pior para o
#' melhor campo. Com grupos, faz um mapa de calor de campo por grupo, bom para
#' ver a evolução por ano. As cores seguem as classes de
#' [classificar_completude()]; cinza quer dizer que o campo não se aplicou a
#' ninguém do grupo. Só usa gráficos do R base.
#'
#' @param x Resultado de [completude()].
#' @param titulo Título do gráfico.
#' @return A matriz desenhada (campos nas linhas, grupos nas colunas), de forma
#'   invisível.
#' @export
#' @examples
#' grafico_completude(completude(sim_exemplo))
#'
#' sim_exemplo$ano <- ano_obito(sim_exemplo$DTOBITO)
#' grafico_completude(completude(sim_exemplo, por = "ano"))
grafico_completude <- function(x, titulo = "Incompletude por campo (%)") {
  if (!is.data.frame(x) || !all(c("campo", "incompletude", "classe") %in% names(x)) || !nrow(x)) {
    stop("`x` precisa ser o resultado de completude().", call. = FALSE)
  }
  por <- names(x)[seq_len(match("campo", names(x)) - 1)]
  grupo <- if (length(por)) juntar_grupos(x, por) else rep("", nrow(x))
  campos <- unique(x$campo)
  grupos <- unique(grupo)
  valores <- matrix(NA_real_, length(campos), length(grupos), dimnames = list(campos, grupos))
  valores[cbind(match(x$campo, campos), match(grupo, grupos))] <- x$incompletude
  if (!length(por)) {
    valores <- valores[order(-valores[, 1]), , drop = FALSE]
  }

  # Um azul só, do claro (melhor) ao escuro (pior)
  cores <- c("#cce3fd", "#9dc8f7", "#519ced", "#1b64be", "#0e3d7e")
  classes <- classificar_completude(as.vector(valores))
  cor <- cores[as.integer(classes)]
  cor[is.na(cor)] <- "#efefef"
  texto <- ifelse(is.na(valores), "\u2013", formatC(valores, format = "f", digits = 1, decimal.mark = ","))
  n <- nrow(valores)
  y <- n + 1 - row(valores)

  margem <- max(graphics::strwidth(rownames(valores), units = "inches", cex = 0.8)) /
    graphics::par("csi") + 1.5
  antes <- graphics::par(mar = c(4.5, margem, 3, 1), xpd = NA)
  on.exit(graphics::par(antes))
  if (length(por)) {
    coluna <- col(valores)
    colunas <- ncol(valores)
    graphics::plot.new()
    graphics::plot.window(c(0.5, colunas + 0.5), c(0.5, n + 0.5), xaxs = "i", yaxs = "i")
    graphics::rect(coluna - 0.5, y - 0.5, coluna + 0.5, y + 0.5, col = cor, border = "white")
    if (colunas <= 12) {
      escura <- !is.na(classes) & as.integer(classes) >= 4
      graphics::text(coluna, y, texto, cex = 0.7, col = ifelse(escura, "white", "#222222"))
    }
    marcas <- unique(round(pretty(seq_len(colunas), min(colunas, 12))))
    marcas <- marcas[marcas >= 1 & marcas <= colunas]
    graphics::text(marcas, 0.3, colnames(valores)[marcas], cex = 0.8, adj = c(0.5, 1))
  } else {
    graphics::plot.new()
    graphics::plot.window(c(0, 100), c(0.5, n + 0.5), xaxs = "i", yaxs = "i")
    graphics::segments(seq(0, 100, 25), 0.5, y1 = n + 0.5, col = "#e5e5e5")
    graphics::rect(0, y - 0.35, valores, y + 0.35, col = cor, border = NA)
    graphics::text(pmin(ifelse(is.na(valores), 0, valores), 94), y, texto,
      pos = 4, offset = 0.3, cex = 0.7,
      col = ifelse(!is.na(valores) & valores > 94, "white", "#222222")
    )
    graphics::text(seq(0, 100, 25), 0.3, seq(0, 100, 25), cex = 0.8, adj = c(0.5, 1))
  }
  graphics::mtext(rownames(valores), side = 2, at = rev(seq_len(n)), las = 1, line = 0.4, cex = 0.8)
  graphics::title(titulo)
  graphics::legend(
    x = mean(graphics::par("usr")[1:2]), y = graphics::grconvertY(0.09, "nfc", "user"),
    legend = levels(classes), fill = cores, border = NA, horiz = TRUE, bty = "n",
    cex = 0.75, xjust = 0.5
  )
  invisible(valores)
}

juntar_grupos <- function(x, por) {
  do.call(paste, c(unname(as.list(x[por])), sep = " / "))
}
