#' Relatório de qualidade em HTML
#'
#' Junta a incompletude de todos os campos, as contradições entre campos e, no
#' SIM, as causas mal definidas em uma página HTML. Precisa dos pacotes
#' rmarkdown e knitr e do Pandoc, que já vem com o RStudio.
#'
#' @inheritParams completude
#' @param arquivo Caminho do HTML a criar.
#' @param titulo Título do relatório. O padrão cita o sistema das regras usadas.
#' @return O caminho do arquivo, de forma invisível.
#' @export
#' @examples
#' \dontrun{
#' relatorio_qualidade(sim_exemplo, "qualidade.html")
#' }
relatorio_qualidade <- function(dados, arquivo, por = NULL,
                                titulo = NULL,
                                regras = regras_sim()) {
  for (pacote in c("rmarkdown", "knitr")) {
    if (!requireNamespace(pacote, quietly = TRUE)) {
      stop("Instale o pacote ", pacote, " para gerar o relat\u00f3rio.", call. = FALSE)
    }
  }
  conferir_dados(dados, por)
  sistema <- conferir_sistema(dados, conferir_regras(regras))
  if (is.null(titulo)) {
    titulo <- paste("Qualidade do preenchimento do", sistema)
  }
  # Só o SIM tem causa básica
  tem_causa <- sistema == "SIM" && "CAUSABAS" %in% toupper(names(dados))
  # Calcula antes, para que um erro nos dados apareça sem passar pelo knitr
  itens <- list(
    geral = completude(dados, regras = regras),
    causas = if (tem_causa) causas_mal_definidas(dados),
    contradicoes = contradicoes_possiveis(dados, sistema),
    por = por,
    grupos = if (!is.null(por)) completude(dados, por = por, regras = regras),
    causas_grupo = if (tem_causa && !is.null(por)) causas_mal_definidas(dados, por = por),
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

# NULL quando os dados não têm as colunas de nenhuma regra
contradicoes_possiveis <- function(dados, sistema) {
  colunas <- strsplit(regras_inconsistencia(sistema)$colunas, "|", fixed = TRUE)
  if (any(vapply(colunas, function(x) all(x %in% toupper(names(dados))), logical(1)))) {
    suppressMessages(inconsistencias(dados, sistema = sistema))
  }
}
