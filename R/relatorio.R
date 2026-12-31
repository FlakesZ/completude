#' Relatório de qualidade em HTML
#'
#' Junta a incompletude de todos os campos e as causas mal definidas em uma
#' página HTML. Precisa dos pacotes rmarkdown e knitr e do Pandoc, que já vem
#' com o RStudio.
#'
#' @inheritParams completude
#' @param arquivo Caminho do HTML a criar.
#' @param titulo Título do relatório.
#' @return O caminho do arquivo, de forma invisível.
#' @export
#' @examples
#' \dontrun{
#' relatorio_qualidade(sim_exemplo, "qualidade.html")
#' }
relatorio_qualidade <- function(dados, arquivo, por = NULL,
                                titulo = "Qualidade do preenchimento do SIM",
                                regras = regras_sim()) {
  for (pacote in c("rmarkdown", "knitr")) {
    if (!requireNamespace(pacote, quietly = TRUE)) {
      stop("Instale o pacote ", pacote, " para gerar o relat\u00f3rio.", call. = FALSE)
    }
  }
  # Calcula antes, para que um erro nos dados apareça sem passar pelo knitr
  itens <- list(
    geral = completude(dados, regras = regras),
    causas = causas_mal_definidas(dados),
    por = por,
    grupos = if (!is.null(por)) completude(dados, por = por, regras = regras),
    causas_grupo = if (!is.null(por)) causas_mal_definidas(dados, por = por),
    regras = regras,
    titulo = titulo
  )
  modelo <- tempfile(fileext = ".Rmd")
  on.exit(unlink(modelo))
  file.copy(system.file("relatorio", "relatorio.Rmd", package = "completude"), modelo)
  pasta <- normalizePath(dirname(arquivo), mustWork = TRUE)
  rmarkdown::render(modelo,
    output_file = file.path(pasta, basename(arquivo)),
    params = itens, envir = new.env(parent = globalenv()), quiet = TRUE
  )
  invisible(arquivo)
}
