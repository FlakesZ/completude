#' Contradições entre campos
#'
#' Conta os registros em que dois campos se contradizem, como parto vaginal com
#' informação de cesárea. Completa a [completude()], que só olha a falta de
#' informação.
#'
#' Uma contradição mostra que há erro em um dos campos, mas não diz em qual.
#' Campos vazios ou ignorados não contam como contradição.
#'
#' Os arquivos públicos do SIM e do SINASC já saem do DATASUS com boa parte
#' dessas contradições corrigida. A função rende mais em bases locais, antes do
#' envio, e no SINAN.
#'
#' @inheritParams completude
#' @param sistema `"SIM"`, `"SINASC"` ou `"SINAN-TB"`.
#' @param regras Nomes das regras a usar, da coluna `regra` de
#'   [regras_inconsistencia()]. O padrão usa todas as que têm as colunas
#'   necessárias em `dados` e avisa quais ficaram de fora.
#' @return Um `data.frame` com uma linha por grupo e regra:
#'
#' - `n_avaliado`: registros em que a regra se aplica e há informação para
#'   conferir (denominador);
#' - `n_inconsistente`: registros com a contradição;
#' - `porcentagem`: `100 * n_inconsistente / n_avaliado`.
#' @seealso [registros_inconsistentes()] para ver quais são.
#' @export
#' @examples
#' inconsistencias(sim_exemplo)
#' inconsistencias(sinasc_exemplo, sistema = "SINASC")
inconsistencias <- function(dados, por = NULL, sistema = c("SIM", "SINASC", "SINAN-TB"),
                            regras = NULL) {
  sistema <- match.arg(sistema)
  preparado <- preparar_inconsistencias(dados, por, sistema, regras)
  dados <- preparado$dados
  tabela <- preparado$tabela
  grupos <- montar_grupos(dados, por)
  soma <- function(x) tabulate(grupos$indice[which(x)], nrow(grupos$chaves))
  partes <- lapply(seq_len(nrow(tabela)), function(i) {
    erro <- testes_inconsistencia[[sistema]][[tabela$regra[i]]](dados)
    cbind(grupos$chaves, data.frame(
      regra = tabela$regra[i],
      descricao = tabela$descricao[i],
      n_avaliado = soma(!is.na(erro)),
      n_inconsistente = soma(erro)
    ))
  })
  res <- do.call(rbind, partes)
  res$porcentagem <- porcentagem(res$n_inconsistente, res$n_avaliado)
  rownames(res) <- NULL
  res
}

#' Marca os registros com uma contradição
#'
#' @inheritParams inconsistencias
#' @param regra Nome de uma regra de [regras_inconsistencia()].
#' @return Vetor lógico com um valor por linha de `dados`, sem `NA`.
#' @export
#' @examples
#' x <- registros_inconsistentes(sinasc_exemplo, "vaginal_com_cesarea", "SINASC")
#' sinasc_exemplo[x, c("PARTO", "STCESPARTO")]
registros_inconsistentes <- function(dados, regra, sistema = c("SIM", "SINASC", "SINAN-TB")) {
  sistema <- match.arg(sistema)
  if (!is.character(regra) || length(regra) != 1) {
    stop("`regra` precisa ser o nome de uma regra.", call. = FALSE)
  }
  dados <- preparar_inconsistencias(dados, NULL, sistema, regra)$dados
  testes_inconsistencia[[sistema]][[regra]](dados) %in% TRUE
}

#' Regras de contradição entre campos
#'
#' A tabela que [inconsistencias()] usa. A coluna `origem` diz de onde vem a
#' regra: `dicionario`, `manual` ou `pacote` (definição nossa).
#'
#' @inheritParams inconsistencias
#' @return Um `data.frame` com as colunas `regra`, `descricao`, `colunas`
#'   (separadas por `|`), `origem` e `fonte`.
#' @references
#' SIM: Ministério da Saúde. Dicionário de dados do SIM, 2025.
#' <https://s3.sa-east-1.amazonaws.com/ckan.saude.gov.br/SIM/Dicionario_SIM_2025.pdf>
#'
#' SIM: Ministério da Saúde. Manual de instruções para o preenchimento da
#' Declaração de Óbito. 4ª ed. Brasília, 2011.
#' <https://www.saude.pr.gov.br/sites/default/arquivos_restritos/files/documento/2020-04/manual_instr_preench_do_2011_jan.pdf>
#'
#' SINASC e SINAN: os documentos citados em [regras_sinasc()] e
#' [regras_sinan_tb()].
#' @export
#' @examples
#' regras_inconsistencia("SIM")[c("regra", "descricao")]
regras_inconsistencia <- function(sistema = c("SIM", "SINASC", "SINAN-TB")) {
  sistema <- match.arg(sistema)
  linha <- function(regra, descricao, colunas, origem, fonte) {
    data.frame(regra, descricao, colunas, origem, fonte)
  }
  if (sistema == "SIM") {
    return(rbind(
      linha("materna_em_homem", "Causa materna (cap\u00edtulo O) em homem",
        "SEXO|CAUSABAS", "pacote",
        "O cap\u00edtulo O da CID-10 \u00e9 gravidez, parto e puerp\u00e9rio"),
      linha("periodo_materno_em_homem", "Morte na gravidez, parto ou puerp\u00e9rio em homem",
        "SEXO|TPMORTEOCO", "dicionario",
        "TPMORTEOCO \u00e9 para \u00f3bito de mulher f\u00e9rtil"),
      linha("fetal_com_idade", "\u00d3bito fetal com idade",
        "TIPOBITO|IDADE", "dicionario",
        "IDADE n\u00e3o se preenche quando TIPOBITO \u00e9 1"),
      linha("fetal_datas_diferentes", "\u00d3bito fetal com nascimento e \u00f3bito em dias diferentes",
        "TIPOBITO|DTNASC|DTOBITO", "dicionario",
        "No \u00f3bito fetal, DTNASC \u00e9 igual a DTOBITO"),
      linha("nascimento_apos_obito", "Nascimento depois do \u00f3bito",
        "DTNASC|DTOBITO", "pacote", "Ordem das datas"),
      linha("ocupacao_menor_5", "Ocupa\u00e7\u00e3o em menor de 5 anos",
        "TIPOBITO|IDADE|OCUP", "dicionario",
        "OCUP \u00e9 para 5 anos ou mais; o manual de 2011, p. 18, diz o mesmo"),
      linha("dados_mae_1_ano_ou_mais", "Dados da m\u00e3e e do parto em \u00f3bito com 1 ano ou mais",
        "TIPOBITO|IDADE|IDADEMAE|GRAVIDEZ|PARTO", "manual",
        "Manual da DO, 2011, p. 21: bloco s\u00f3 para fetal ou menor de 1 ano"),
      linha("serie_mae_sem_nivel", "S\u00e9rie escolar da m\u00e3e em n\u00edvel que n\u00e3o tem s\u00e9rie",
        "ESCMAE2010|SERIESCMAE", "dicionario",
        "SERIESCMAE s\u00f3 se preenche quando ESCMAE2010 \u00e9 1, 2 ou 3")
    ))
  }
  if (sistema == "SINAN-TB") {
    return(rbind(
      linha("pulmonar_com_local_extra", "Forma pulmonar com localiza\u00e7\u00e3o extrapulmonar",
        "FORMA|EXTRAPU1_N", "dicionario",
        "Campo 36 desabilitado quando FORMA \u00e9 1"),
      linha("extrapulmonar_com_baciloscopia", "Forma extrapulmonar com baciloscopia de escarro positiva",
        "FORMA|BACILOSC_E", "dicionario",
        "Campo 38: baciloscopia positiva requer forma pulmonar"),
      linha("aids_sem_hiv", "Aids com HIV negativo, em andamento ou n\u00e3o realizado",
        "AGRAVAIDS|HIV", "dicionario",
        "Campo 37: com aids, HIV \u00e9 preenchido com 1"),
      linha("antirretroviral_sem_hiv", "Resposta sobre antirretroviral sem HIV positivo",
        "HIV|ANT_RETRO", "dicionario",
        "Campo 41 desabilitado quando HIV \u00e9 2, 3 ou 4"),
      linha("sensibilidade_sem_cultura", "Resultado de teste de sensibilidade sem cultura positiva",
        "CULTURA_ES|TEST_SENSI", "dicionario",
        "Campo 43: cultura positiva habilita o campo 45"),
      linha("resistente_sem_tbdr", "Resist\u00eancia no teste de sensibilidade sem encerramento por TB-DR",
        "TEST_SENSI|SITUA_ENCE", "dicionario",
        "Campo 45: com 1, 2 ou 3, o encerramento \u00e9 7"),
      linha("pos_obito_sem_obito", "Entrada p\u00f3s-\u00f3bito com encerramento diferente de \u00f3bito",
        "TRATAMENTO|SITUA_ENCE", "dicionario",
        "Campo 32: com 6, o encerramento s\u00f3 pode ser 3 ou 4"),
      linha("transferencia_sem_encerramento", "Tipo de transfer\u00eancia em caso n\u00e3o encerrado por transfer\u00eancia",
        "SITUA_ENCE|TRANSF", "dicionario",
        "Campo 62: a op\u00e7\u00e3o 5 habilita o campo 63"),
      linha("encerramento_antes_notificacao", "Encerramento antes da notifica\u00e7\u00e3o",
        "DT_NOTIFIC|DT_ENCERRA", "dicionario",
        "Campo 66: encerramento igual ou posterior \u00e0 notifica\u00e7\u00e3o"),
      linha("tratamento_antes_diagnostico", "In\u00edcio do tratamento antes do diagn\u00f3stico",
        "DT_DIAG|DT_INIC_TR", "dicionario",
        "Campo 46: in\u00edcio igual ou posterior ao diagn\u00f3stico"),
      linha("contatos_examinados_a_mais", "Mais contatos examinados do que identificados",
        "NU_CONTATO|NU_COMU_EX", "dicionario",
        "Campo 61: examinados at\u00e9 o total de identificados"),
      linha("homem_gestante", "Gesta\u00e7\u00e3o em homem",
        "CS_SEXO|CS_GESTANT", "manual",
        "Campo 12: no sexo masculino, o sistema marca 5 ou 6")
    ))
  }
  rbind(
    linha("vaginal_com_cesarea", "Parto vaginal com resposta sobre ces\u00e1rea",
      "PARTO|STCESPARTO", "manual",
      "Manual da DN, 2022, p. 33: no parto vaginal, marcar 3 (n\u00e3o se aplica)"),
    linha("cesarea_nao_se_aplica", "Ces\u00e1rea com \"n\u00e3o se aplica\" na pergunta sobre ces\u00e1rea",
      "PARTO|STCESPARTO", "manual",
      "Manual da DN, 2022, p. 33: o 3 \u00e9 para parto n\u00e3o ces\u00e1reo"),
    linha("anomalia_nao_marcada", "C\u00f3digo de anomalia em quem foi marcado sem anomalia",
      "IDANOMAL|CODANOMAL", "manual",
      "Manual da DN, 2022, p. 21: a descri\u00e7\u00e3o s\u00f3 vem quando h\u00e1 anomalia"),
    linha("serie_mae_sem_nivel", "S\u00e9rie escolar da m\u00e3e em n\u00edvel que n\u00e3o tem s\u00e9rie",
      "ESCMAE2010|SERIESCMAE", "manual",
      "Manual da DN, 2022, p. 25: s\u00e9rie s\u00f3 nos n\u00edveis 1, 2 e 3"),
    linha("semanas_fora_da_faixa", "Semanas de gesta\u00e7\u00e3o fora da faixa informada",
      "GESTACAO|SEMAGESTAC", "dicionario", "Faixas de GESTACAO"),
    linha("consultas_fora_da_faixa", "N\u00famero de consultas fora da faixa informada",
      "CONSULTAS|CONSPRENAT", "dicionario", "Faixas de CONSULTAS"),
    linha("mes_sem_prenatal", "M\u00eas de in\u00edcio do pr\u00e9-natal em quem n\u00e3o teve consulta",
      "CONSULTAS|MESPRENAT", "pacote", "Sem consulta n\u00e3o h\u00e1 m\u00eas de in\u00edcio")
  )
}

preparar_inconsistencias <- function(dados, por, sistema, regras) {
  conferir_dados(dados, por)
  conferir_sistema(dados, regras_do_sistema(sistema))
  tabela <- regras_inconsistencia(sistema)
  if (!is.null(regras)) {
    estranhas <- setdiff(regras, tabela$regra)
    if (length(estranhas) || !length(regras)) {
      stop("Regra desconhecida para o ", sistema, ": ", toString(estranhas), ". ",
        "Veja regras_inconsistencia().",
        call. = FALSE
      )
    }
    tabela <- tabela[match(unique(regras), tabela$regra), ]
  }
  colunas <- strsplit(tabela$colunas, "|", fixed = TRUE)
  dados <- achar_colunas(dados, unique(unlist(colunas)))
  conferir_codigos(dados)
  if (!is.null(regras)) {
    exigir_colunas(dados, unlist(colunas))
  }
  tem <- vapply(colunas, function(x) all(x %in% names(dados)), logical(1))
  if (!any(tem)) {
    stop("`dados` n\u00e3o tem as colunas de nenhuma regra.", call. = FALSE)
  }
  if (!all(tem)) {
    message("Regras sem as colunas necess\u00e1rias, n\u00e3o usadas: ", toString(tabela$regra[!tem]))
  }
  list(dados = dados, tabela = tabela[tem, ])
}

# Cada teste devolve TRUE (contradição), FALSE (coerente) ou NA (não se aplica
# ou falta informação).
so_quando <- function(quando, erro) ifelse(quando %in% TRUE, erro, NA)

# Valor sem os ignorados da tabela de regras
informado <- function(dados, campo, regras) {
  valor <- ler_campo(dados, campo)
  valor[eh_ignorado(valor, regras[regras$campo == campo, ])] <- NA
  valor
}

inteiro <- function(x) {
  por_valor(x, function(x) {
    x[!grepl("^[0-9]{1,4}$", x)] <- NA
    as.integer(x)
  })
}

# Faixa em que o número cai; `limites` são os inícios da segunda faixa em diante
fora_da_faixa <- function(faixa, numero, limites) {
  faixa <- ifelse(faixa %in% as.character(seq_len(length(limites) + 1)), faixa, NA)
  as.integer(faixa) != findInterval(numero, limites) + 1L
}

serie_sem_nivel <- function(dados) {
  sem_serie <- ler_campo(dados, "ESCMAE2010") %in% c("0", "4", "5")
  so_quando(sem_serie, !is.na(ler_campo(dados, "SERIESCMAE")))
}

testes_inconsistencia <- list(
  SIM = list(
    materna_em_homem = function(d) {
      so_quando(!eh_mulher(ler_campo(d, "SEXO")), comeca_com(ler_campo(d, "CAUSABAS"), "^O"))
    },
    periodo_materno_em_homem = function(d) {
      periodo <- entre(ler_campo(d, "TPMORTEOCO"), as.character(1:5), "8")
      so_quando(!eh_mulher(ler_campo(d, "SEXO")), periodo %in% TRUE)
    },
    fetal_com_idade = function(d) {
      idade <- informado(d, "IDADE", regras_sim())
      so_quando(ler_campo(d, "TIPOBITO") == "1", !is.na(idade))
    },
    fetal_datas_diferentes = function(d) {
      so_quando(ler_campo(d, "TIPOBITO") == "1", ler_data(d$DTNASC) != ler_data(d$DTOBITO))
    },
    nascimento_apos_obito = function(d) ler_data(d$DTNASC) > ler_data(d$DTOBITO),
    ocupacao_menor_5 = function(d) {
      menor <- ler_campo(d, "TIPOBITO") == "2" & idade_em_anos(d$IDADE) < 5
      so_quando(menor, !is.na(ler_campo(d, "OCUP")))
    },
    dados_mae_1_ano_ou_mais = function(d) {
      regras <- regras_sim()
      algum <- lapply(c("IDADEMAE", "GRAVIDEZ", "PARTO"), function(campo) {
        !is.na(informado(d, campo, regras))
      })
      maior <- ler_campo(d, "TIPOBITO") == "2" & idade_em_anos(d$IDADE) >= 1
      so_quando(maior, Reduce(`|`, algum))
    },
    serie_mae_sem_nivel = serie_sem_nivel
  ),
  SINASC = list(
    vaginal_com_cesarea = function(d) {
      so_quando(ler_campo(d, "PARTO") == "1", entre(ler_campo(d, "STCESPARTO"), c("1", "2"), "3"))
    },
    cesarea_nao_se_aplica = function(d) {
      so_quando(ler_campo(d, "PARTO") == "2", entre(ler_campo(d, "STCESPARTO"), "3", c("1", "2")))
    },
    anomalia_nao_marcada = function(d) {
      so_quando(ler_campo(d, "IDANOMAL") == "2", !is.na(ler_campo(d, "CODANOMAL")))
    },
    serie_mae_sem_nivel = serie_sem_nivel,
    semanas_fora_da_faixa = function(d) {
      semanas <- inteiro(informado(d, "SEMAGESTAC", regras_sinasc()))
      fora_da_faixa(ler_campo(d, "GESTACAO"), semanas, c(22, 28, 32, 37, 42))
    },
    consultas_fora_da_faixa = function(d) {
      consultas <- inteiro(informado(d, "CONSPRENAT", regras_sinasc()))
      fora_da_faixa(ler_campo(d, "CONSULTAS"), consultas, c(1, 4, 7))
    },
    mes_sem_prenatal = function(d) {
      mes <- inteiro(informado(d, "MESPRENAT", regras_sinasc()))
      so_quando(ler_campo(d, "CONSULTAS") == "1", !is.na(mes) & mes > 0)
    }
  ),
  "SINAN-TB" = list(
    pulmonar_com_local_extra = function(d) {
      so_quando(ler_campo(d, "FORMA") == "1", ler_campo(d, "EXTRAPU1_N") %in% as.character(1:10))
    },
    extrapulmonar_com_baciloscopia = function(d) {
      so_quando(ler_campo(d, "FORMA") == "2", entre(ler_campo(d, "BACILOSC_E"), "1", c("2", "3", "4")))
    },
    aids_sem_hiv = function(d) {
      so_quando(ler_campo(d, "AGRAVAIDS") == "1", entre(ler_campo(d, "HIV"), c("2", "3", "4"), "1"))
    },
    antirretroviral_sem_hiv = function(d) {
      so_quando(ler_campo(d, "HIV") %in% c("2", "3", "4"), ler_campo(d, "ANT_RETRO") %in% c("1", "2"))
    },
    sensibilidade_sem_cultura = function(d) {
      so_quando(ler_campo(d, "CULTURA_ES") %in% c("2", "3", "4"), ler_campo(d, "TEST_SENSI") %in% as.character(1:5))
    },
    resistente_sem_tbdr = function(d) {
      so_quando(ler_campo(d, "TEST_SENSI") %in% c("1", "2", "3"), informado(d, "SITUA_ENCE", regras_sinan_tb()) != "7")
    },
    pos_obito_sem_obito = function(d) {
      so_quando(ler_campo(d, "TRATAMENTO") == "6" & !is.na(informado(d, "SITUA_ENCE", regras_sinan_tb())), !informado(d, "SITUA_ENCE", regras_sinan_tb()) %in% c("3", "4"))
    },
    transferencia_sem_encerramento = function(d) {
      encerramento <- informado(d, "SITUA_ENCE", regras_sinan_tb())
      so_quando(!is.na(encerramento) & encerramento != "5", ler_campo(d, "TRANSF") %in% as.character(1:4))
    },
    encerramento_antes_notificacao = function(d) ler_data(d$DT_ENCERRA) < ler_data(d$DT_NOTIFIC),
    tratamento_antes_diagnostico = function(d) ler_data(d$DT_INIC_TR) < ler_data(d$DT_DIAG),
    contatos_examinados_a_mais = function(d) {
      inteiro(ler_campo(d, "NU_COMU_EX")) > inteiro(ler_campo(d, "NU_CONTATO"))
    },
    homem_gestante = function(d) {
      so_quando(!eh_mulher(ler_campo(d, "CS_SEXO")), ler_campo(d, "CS_GESTANT") %in% as.character(1:4))
    }
  )
)
