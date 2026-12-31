#' Incompletude dos campos do SIM, do SINASC ou do SINAN
#'
#' Calcula a porcentagem de registros sem informação em cada campo. O
#' denominador só inclui os registros em que o campo se aplica: a idade da mãe, por exemplo,
#' só é preenchida em óbitos fetais ou de menores de 1 ano.
#'
#' Use os dados como vêm do DATASUS, com os códigos originais. Dados já
#' rotulados (por exemplo, por `microdatasus::process_sim()`) não servem,
#' porque neles o ignorado já virou `NA`.
#'
#' O padrão são as regras do SIM. Para nascidos vivos, use
#' `regras = regras_sinasc()`; para tuberculose, `regras = regras_sinan_tb()`.
#'
#' Nomes de coluna em minúsculas são aceitos. Colunas lidas como número também,
#' mas prefira ler tudo como texto: na idade do SIM, por exemplo, o número 9
#' tanto pode ser ignorado como 9 minutos (`009`), e aqui conta como ignorado.
#'
#' @param dados `data.frame` com os microdados.
#' @param por Nomes das colunas que definem os grupos, como `"CODMUNRES"`.
#'   O padrão, `NULL`, calcula para o conjunto todo.
#' @param campos Campos a avaliar. O padrão usa todos os campos de `regras`
#'   presentes em `dados`.
#' @param regras Tabela de regras: [regras_sim()], [regras_sinasc()],
#'   [regras_sinan_tb()] ou outra no mesmo formato.
#'
#' @return Um `data.frame` com uma linha por grupo e campo:
#'
#' - `n_aplicavel`: registros em que o campo se aplica (denominador);
#' - `n_vazio`, `n_ignorado`: sem valor, ou com código de ignorado;
#' - `n_invalido`: com código fora do dicionário. **Não** entra na
#'   incompletude;
#' - `n_indefinido`: registros em que não dá para saber se o campo se aplica,
#'   como a idade ignorada. Ficam fora do denominador;
#' - `incompletude`: `100 * (n_vazio + n_ignorado) / n_aplicavel`;
#' - `classe`: resultado de [classificar_completude()].
#' @export
#' @examples
#' completude(sim_exemplo, campos = c("RACACOR", "ESC2010", "IDADEMAE"))
#'
#' sim_exemplo$ano <- ano_obito(sim_exemplo$DTOBITO)
#' completude(sim_exemplo, por = "ano", campos = "ESC2010")
#'
#' completude(sinasc_exemplo, regras = regras_sinasc())
completude <- function(dados, por = NULL, campos = NULL, regras = regras_sim()) {
  conferir_dados(dados, por)
  regras <- conferir_regras(regras)
  conferir_sistema(dados, regras)
  dados <- achar_colunas(dados, c(regras$campo, unlist(colunas_da_condicao)))
  if (is.null(campos)) {
    campos <- intersect(regras$campo, names(dados))
    if (!length(campos)) {
      stop("Nenhum campo de `regras` existe em `dados`.", call. = FALSE)
    }
  } else {
    if (!length(campos)) {
      stop("`campos` est\u00e1 vazio.", call. = FALSE)
    }
    campos <- unique(campos)
    sem_regra <- setdiff(campos, regras$campo)
    if (length(sem_regra)) {
      stop("Sem regra para: ", toString(sem_regra), ".", call. = FALSE)
    }
    exigir_colunas(dados, campos)
  }
  regras <- regras[match(campos, regras$campo), ]
  exigir_colunas(dados, unlist(colunas_da_condicao[regras$aplica]))
  conferir_codigos(dados)

  grupos <- montar_grupos(dados, por)
  condicoes <- unique(regras$aplica)
  se_aplica <- lapply(condicoes, condicao_se_aplica, dados = dados)
  names(se_aplica) <- condicoes

  partes <- lapply(seq_len(nrow(regras)), function(i) {
    regra <- regras[i, ]
    valor <- ler_campo(dados, regra$campo)
    aplica <- se_aplica[[regra$aplica]]
    vale <- !is.na(aplica) & aplica
    vazio <- is.na(valor)
    ignorado <- !vazio & eh_ignorado(valor, regra)
    validos <- separar(regra$valido)
    invalido <- !vazio & !ignorado & length(validos) > 0 & !valor %in% validos
    soma <- function(x) tabulate(grupos$indice[x], nrow(grupos$chaves))
    res <- data.frame(
      campo = regra$campo,
      n_aplicavel = soma(vale),
      n_vazio = soma(vale & vazio),
      n_ignorado = soma(vale & ignorado),
      n_invalido = soma(vale & invalido),
      n_indefinido = soma(is.na(aplica))
    )
    cbind(grupos$chaves, res)
  })
  res <- do.call(rbind, partes)
  res$incompletude <- porcentagem(res$n_vazio + res$n_ignorado, res$n_aplicavel)
  res$classe <- classificar_completude(res$incompletude)
  rownames(res) <- NULL
  res
}

#' Classifica a incompletude
#'
#' Aplica a escala de Romero e Cunha: excelente (menos de 5%), bom (de 5% a
#' menos de 10%), regular (de 10% a menos de 20%), ruim (de 20% a menos de 50%)
#' e muito ruim (50% ou mais).
#'
#' @param incompletude Vetor numérico com porcentagens de 0 a 100.
#' @return Um fator ordenado, da melhor para a pior classe.
#' @references
#' Romero DE, Cunha CB. Avaliação da qualidade das variáveis sócio-econômicas e
#' demográficas dos óbitos de crianças menores de um ano registrados no Sistema
#' de Informações sobre Mortalidade do Brasil (1996/2001). Cadernos de Saúde
#' Pública, 2006; 22(3):673-684.
#' @export
#' @examples
#' classificar_completude(c(0, 4.9, 5, 10, 20, 50))
classificar_completude <- function(incompletude) {
  if (!is.numeric(incompletude)) {
    stop("`incompletude` precisa ser num\u00e9rico.", call. = FALSE)
  }
  if (any(incompletude < 0 | incompletude > 100, na.rm = TRUE)) {
    stop("`incompletude` precisa estar entre 0 e 100.", call. = FALSE)
  }
  cut(incompletude, c(0, 5, 10, 20, 50, Inf),
    labels = c("excelente", "bom", "regular", "ruim", "muito ruim"),
    right = FALSE, ordered_result = TRUE
  )
}

#' Proporção de causas mal definidas
#'
#' Conta os óbitos com causa básica no capítulo XVIII da CID-10 (códigos R),
#' exceto R95, a síndrome da morte súbita na infância.
#'
#' É só uma parte dos chamados códigos *garbage*. Códigos pouco úteis de outros
#' capítulos, como I50 e J18, não entram aqui.
#'
#' @inheritParams completude
#' @param causa Nome da coluna com a causa básica em CID-10.
#' @return Um `data.frame` com uma linha por grupo: `n_obitos` (com causa
#'   informada), `n_sem_causa`, `n_mal_definida` e `mal_definidas`, em
#'   porcentagem de `n_obitos`.
#' @references
#' Quality of cause-of-death data in Brazil: Garbage codes among registered
#' deaths in 2000 and 2015. Revista Brasileira de Epidemiologia, 2019.
#' <https://www.scielo.br/j/rbepid/a/8tbRh4kwDgfR8vMFFsZgZmS/>
#' @export
#' @examples
#' causas_mal_definidas(sim_exemplo)
causas_mal_definidas <- function(dados, por = NULL, causa = "CAUSABAS") {
  conferir_dados(dados, por)
  dados <- achar_colunas(dados, causa)
  exigir_colunas(dados, causa)
  cid <- limpar(dados[[causa]])
  if (any(comeca_com(cid, "^[0-9]"), na.rm = TRUE)) {
    stop("H\u00e1 causas que come\u00e7am com n\u00famero, como na CID-9 (usada at\u00e9 1995). ",
      "Esta fun\u00e7\u00e3o s\u00f3 trabalha com CID-10.",
      call. = FALSE
    )
  }
  grupos <- montar_grupos(dados, por)
  soma <- function(x) tabulate(grupos$indice[x], nrow(grupos$chaves))
  res <- data.frame(
    n_obitos = soma(!is.na(cid)),
    n_sem_causa = soma(is.na(cid)),
    n_mal_definida = soma(which(comeca_com(cid, "^R(?!95)")))
  )
  res$mal_definidas <- porcentagem(res$n_mal_definida, res$n_obitos)
  res <- cbind(grupos$chaves, res)
  rownames(res) <- NULL
  res
}

#' Ano do óbito ou do nascimento
#'
#' @param data Vetor com a data no formato do DATASUS, `ddmmaaaa`, como texto
#'   ou número. O zero à esquerda perdido (`1022020`) é reposto. Também aceita
#'   `Date` e texto como `2022-01-31`.
#' @return Vetor de inteiros; `NA` quando a data não é válida.
#' @export
#' @examples
#' ano_obito(c("01022020", "31129999x", NA))
ano_obito <- function(data) {
  as.integer(format(ler_data(data), "%Y"))
}

ler_data <- function(data) {
  if (inherits(data, c("Date", "POSIXt"))) {
    return(as.Date(data))
  }
  por_valor(limpar(data), function(x) {
    x <- sub("^([0-9]{7})$", "0\\1", x)
    iso <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
    x[iso] <- paste0(substr(x[iso], 9, 10), substr(x[iso], 6, 7), substr(x[iso], 1, 4))
    x[!grepl("^[0-9]{8}$", x)] <- NA
    as.Date(x, "%d%m%Y")
  })
}

eh_ignorado <- function(valor, regra) {
  codigos <- separar(regra$ignorado)
  por_valor(valor, function(x) {
    # UF0000: município ignorado, com o código da UF seguido de zeros
    toupper(x) %in% codigos |
      ("UF0000" %in% codigos & substr(x, 3, 6) == "0000")
  })
}

separar <- function(x) strsplit(x, "|", fixed = TRUE)[[1]]

porcentagem <- function(parte, total) {
  ifelse(total == 0, NA_real_, 100 * parte / total)
}

montar_grupos <- function(dados, por) {
  if (is.null(por)) {
    return(list(
      indice = rep(1L, nrow(dados)),
      chaves = data.frame(row.names = 1L)
    ))
  }
  chaves <- as.data.frame(dados)[unique(por)]
  # Número de ordem de cada valor, com o vazio por último
  codigos <- lapply(chaves, function(x) {
    match(x, sort(unique(x), na.last = TRUE))
  })
  linhas <- do.call(order, unname(codigos))
  novo <- Reduce(`|`, lapply(codigos, function(x) c(TRUE, diff(x[linhas]) != 0)))
  indice <- integer(nrow(dados))
  indice[linhas] <- cumsum(novo)
  unicas <- chaves[linhas[novo], , drop = FALSE]
  rownames(unicas) <- NULL
  list(indice = indice, chaves = unicas)
}

conferir_dados <- function(dados, por) {
  if (!is.data.frame(dados)) {
    stop("`dados` precisa ser um data.frame.", call. = FALSE)
  }
  if (!nrow(dados)) {
    stop("`dados` n\u00e3o tem linhas.", call. = FALSE)
  }
  exigir_colunas(dados, por)
  reservados <- intersect(por, c(
    "campo", "n_aplicavel", "n_vazio", "n_ignorado", "n_invalido",
    "n_indefinido", "incompletude", "classe", "n_obitos", "n_sem_causa",
    "n_mal_definida", "mal_definidas", "regra", "descricao", "n_avaliado",
    "n_inconsistente", "porcentagem"
  ))
  if (length(reservados)) {
    stop("Mude o nome da coluna de grupo, que j\u00e1 \u00e9 usado no resultado: ",
      toString(reservados), ".",
      call. = FALSE
    )
  }
}

# Aceita nomes em minúsculas: copia a coluna com o nome oficial
achar_colunas <- function(dados, campos) {
  dados <- as.data.frame(dados)
  for (campo in setdiff(campos, names(dados))) {
    outra <- which(toupper(names(dados)) == campo)
    if (length(outra)) dados[[campo]] <- dados[[outra[1]]]
  }
  dados
}

# Colunas que só existem em um dos sistemas
marcas <- list(
  "SIM" = "TIPOBITO",
  "SINASC" = c("LOCNASC", "CODMUNNASC"),
  "SINAN-TB" = c("SITUA_ENCE", "BACILOSC_E")
)

regras_do_sistema <- function(sistema) {
  switch(sistema, "SIM" = regras_sim(), "SINASC" = regras_sinasc(), "SINAN-TB" = regras_sinan_tb())
}

# Sistemas que mais combinam com a tabela de regras; pode haver empate quando
# ela tem poucos campos
sistemas_das_regras <- function(regras) {
  iguais <- vapply(names(marcas), function(sistema) {
    sum(regras$campo %in% regras_do_sistema(sistema)$campo)
  }, integer(1))
  names(marcas)[iguais == max(iguais)]
}

# O sistema dos dados, ou NA se as colunas não decidem
sistema_dos_dados <- function(dados) {
  tem <- vapply(marcas, function(x) any(x %in% toupper(names(dados))), logical(1))
  if (sum(tem) == 1) names(marcas)[tem] else NA_character_
}

# Regra de um sistema com dados do outro daria número errado sem avisar.
# Devolve o sistema em uso.
conferir_sistema <- function(dados, regras) {
  das_regras <- sistemas_das_regras(regras)
  dos_dados <- sistema_dos_dados(dados)
  if (is.na(dos_dados)) {
    return(das_regras[1])
  }
  if (!dos_dados %in% das_regras) {
    funcao <- c("SIM" = "regras_sim()", "SINASC" = "regras_sinasc()", "SINAN-TB" = "regras_sinan_tb()")
    stop("Os dados parecem do ", dos_dados, ". Use `regras = ", funcao[[dos_dados]],
      "` ou `sistema = \"", dos_dados, "\"`.",
      call. = FALSE
    )
  }
  dos_dados
}

exigir_colunas <- function(dados, colunas) {
  faltam <- setdiff(colunas, names(dados))
  if (length(faltam)) {
    stop("Faltam colunas em `dados`: ", toString(faltam), ".", call. = FALSE)
  }
}

conferir_regras <- function(regras) {
  exigidas <- c("campo", "ignorado", "valido", "aplica")
  if (!is.data.frame(regras) || !all(exigidas %in% names(regras))) {
    stop("`regras` precisa ter o formato de regras_sim().", call. = FALSE)
  }
  # Tabela lida de CSV: vazio chega como NA e código, como número
  regras[exigidas] <- lapply(regras[exigidas], function(x) {
    x <- as.character(x)
    ifelse(is.na(x), "", x)
  })
  estranhas <- setdiff(regras$aplica, names(colunas_da_condicao))
  if (length(estranhas)) {
    stop("Valor de `aplica` desconhecido: ", toString(estranhas), ".", call. = FALSE)
  }
  if (anyDuplicated(regras$campo)) {
    stop("H\u00e1 campo repetido em `regras`.", call. = FALSE)
  }
  regras
}

# Dados já rotulados dariam resultado errado sem avisar
conferir_codigos <- function(dados) {
  for (campo in intersect(c("SEXO", "TIPOBITO", "RACACOR", "PARTO", "CS_SEXO", "CS_RACA", "FORMA", "HIV"), names(dados))) {
    valor <- limpar(dados[[campo]])
    if (any(nchar(unique(valor)) > 1, na.rm = TRUE)) {
      stop("`", campo, "` tem r\u00f3tulos em vez de c\u00f3digos. ",
        "Use os dados originais do DATASUS, antes de process_sim() ou fun\u00e7\u00f5es parecidas.",
        call. = FALSE
      )
    }
  }
}
