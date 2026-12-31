#' Regras de preenchimento do SINASC
#'
#' O mesmo que [regras_sim()], para os nascidos vivos. Use em
#' `completude(dados, regras = regras_sinasc())`.
#'
#' Valores de `aplica` usados aqui:
#'
#' - `todos`: todos os nascimentos;
#' - `mae_com_serie`: mãe com nível de escolaridade 1, 2 ou 3 em `ESCMAE2010`,
#'   os únicos em que o manual pede a série;
#' - `com_prenatal`: pelo menos uma consulta, segundo `CONSULTAS`;
#' - `parto_cesareo`: `PARTO` igual a 2. No parto vaginal, o manual manda marcar
#'   "não se aplica" em `STCESPARTO`;
#' - `com_anomalia`: `IDANOMAL` igual a 1.
#'
#' A coluna `origem` diz de onde vem a regra: `dicionario`, `manual` ou `pacote`
#' (definição nossa). São do pacote:
#'
#' - os códigos de ignorado que os documentos não trazem: 9 em raça/cor (o
#'   manual não admite "ignorada"), 99 no Apgar, 0 e 9999 no peso, 0 e 99 na
#'   idade da mãe, 9 e 99 em semanas, 99 em consultas e mês do pré-natal, e 9 e I
#'   em sexo (o dicionário só traz o 0);
#' - a condição `com_prenatal`: o manual manda pôr 0 em consultas quando não
#'   houve pré-natal, mas não diz o que fazer com o mês de início.
#'
#' Em `SEMAGESTAC`, o denominador são todos os nascimentos. O manual (p. 31) só
#' exige escrever o número de semanas quando a data da última menstruação é
#' ignorada, então um vazio pode ser de quem tinha essa data. Veja também
#' `GESTACAO`.
#'
#' Em `QTDFILVIVO` e `QTDFILMORT`, o manual (p. 31) manda escrever 00 quando não
#' há filhos e dois traços quando não se sabe. Por isso, vazio conta como falta.
#' O 99 como ignorado é do pacote.
#'
#' Muitos campos, como `ESCMAE2010`, `SEMAGESTAC` e `STCESPARTO`, não existem
#' nos arquivos mais antigos. Se você juntar anos em uma tabela só, os
#' que não tinham o campo aparecem com 100% de incompletude.
#'
#' @return Um `data.frame` no formato de [regras_sim()].
#' @references
#' Ministério da Saúde. Secretaria de Vigilância em Saúde. Estrutura de dados do
#' SINASC (documento sem data).
#' <https://rfsaldanha.github.io/sis/assets/sinasc/Estrutura_SINASC_para_CD.pdf>
#'
#' Ministério da Saúde. Declaração de Nascido Vivo: manual de instruções para
#' preenchimento. 4ª ed. Brasília, 2022.
#' <https://rfsaldanha.github.io/sis/assets/sinasc/declaracao-nascido-vivo-manual-instrucoes-preenchimento.pdf>
#'
#' O código 3 (não se aplica) de `STTRABPART` só está no dicionário dos dados
#' abertos do município de São Paulo:
#' <https://prefeitura.sp.gov.br/documents/d/saude/dados-abertos_csv_xlsx>
#' @export
#' @examples
#' regras_sinasc()[c("campo", "aplica", "origem")]
regras_sinasc <- function() {
  linha <- function(campo, rotulo, ignorado, valido, aplica, origem) {
    data.frame(campo, rotulo, ignorado, valido, aplica, origem)
  }
  apgar <- paste(c(sprintf("%02d", 0:10), 0:9), collapse = "|")
  rbind(
    linha("LOCNASC", "Local de nascimento", "9", "1|2|3|4|5", "todos", "manual"),
    linha("CODMUNNASC", "Munic\u00edpio de nascimento", "UF0000", "", "todos", "pacote"),
    linha("CODMUNRES", "Munic\u00edpio de resid\u00eancia da m\u00e3e", "UF0000", "", "todos", "pacote"),
    linha("SEXO", "Sexo", "0|9|I", "1|2|M|F", "todos", "pacote"),
    linha("RACACOR", "Ra\u00e7a/cor", "9", "1|2|3|4|5", "todos", "pacote"),
    linha("PESO", "Peso ao nascer", "0|0000|9999", "", "todos", "pacote"),
    linha("APGAR1", "Apgar no 1\u00ba minuto", "99", apgar, "todos", "pacote"),
    linha("APGAR5", "Apgar no 5\u00ba minuto", "99", apgar, "todos", "pacote"),
    linha("IDANOMAL", "Anomalia cong\u00eanita", "9", "1|2", "todos", "dicionario"),
    linha("CODANOMAL", "C\u00f3digo da anomalia", "", "", "com_anomalia", "manual"),
    linha("IDADEMAE", "Idade da m\u00e3e", "0|00|99", "", "todos", "pacote"),
    linha("ESTCIVMAE", "Situa\u00e7\u00e3o conjugal da m\u00e3e", "9", "1|2|3|4|5", "todos", "dicionario"),
    linha("ESCMAE", "Escolaridade da m\u00e3e (anos)", "9", "1|2|3|4|5", "todos", "dicionario"),
    linha("ESCMAE2010", "Escolaridade da m\u00e3e (n\u00edvel)", "9", "0|1|2|3|4|5", "todos", "manual"),
    linha("SERIESCMAE", "S\u00e9rie escolar da m\u00e3e", "", "1|2|3|4|5|6|7|8", "mae_com_serie", "manual"),
    linha("QTDFILVIVO", "Filhos vivos", "99", "", "todos", "pacote"),
    linha("QTDFILMORT", "Filhos mortos e perdas", "99", "", "todos", "pacote"),
    linha("RACACORMAE", "Ra\u00e7a/cor da m\u00e3e", "9", "1|2|3|4|5", "todos", "pacote"),
    linha("CODOCUPMAE", "Ocupa\u00e7\u00e3o da m\u00e3e", "", "", "todos", "pacote"),
    linha("GRAVIDEZ", "Tipo de gravidez", "9", "1|2|3", "todos", "dicionario"),
    linha("GESTACAO", "Semanas de gesta\u00e7\u00e3o (faixa)", "9", "1|2|3|4|5|6", "todos", "dicionario"),
    linha("SEMAGESTAC", "Semanas de gesta\u00e7\u00e3o", "9|99", "", "todos", "pacote"),
    linha("CONSULTAS", "Consultas de pr\u00e9-natal (faixa)", "9", "1|2|3|4", "todos", "dicionario"),
    linha("CONSPRENAT", "Consultas de pr\u00e9-natal", "99", "", "todos", "pacote"),
    linha("MESPRENAT", "M\u00eas de in\u00edcio do pr\u00e9-natal", "99", "", "com_prenatal", "pacote"),
    linha("TPAPRESENT", "Apresenta\u00e7\u00e3o", "9", "1|2|3", "todos", "manual"),
    linha("STTRABPART", "Trabalho de parto induzido", "9", "1|2|3", "todos", "manual"),
    linha("PARTO", "Tipo de parto", "9", "1|2", "todos", "dicionario"),
    linha("STCESPARTO", "Ces\u00e1rea antes do trabalho de parto", "9", "1|2|3", "parto_cesareo", "manual"),
    linha("TPNASCASSI", "Quem assistiu o nascimento", "9", "1|2|3|4", "todos", "manual")
  )
}
