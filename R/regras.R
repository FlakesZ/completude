#' Regras de preenchimento do SIM
#'
#' Diz, para cada campo, o que conta como ignorado, quais códigos são válidos
#' e em que óbitos o campo se aplica. É a tabela que [completude()] usa.
#'
#' Valores possíveis de `aplica`:
#'
#' - `todos`: todos os óbitos;
#' - `nao_fetal`: óbitos não fetais (`TIPOBITO` diferente de 1);
#' - `cinco_anos`: não fetais com 5 anos ou mais;
#' - `fetal_ou_menor_1`: óbitos fetais ou de menores de 1 ano;
#' - `mulher_10_49`: mulheres de 10 a 49 anos;
#' - `causa_externa`: causa básica nos capítulos V, W, X ou Y da CID-10.
#'
#' A coluna `origem` separa o que está escrito em documento oficial
#' (`dicionario` ou `manual`) do que é definição deste pacote (`pacote`).
#' As faixas `mulher_10_49` e `causa_externa` são definições do pacote: o
#' dicionário fala em "mulher fértil", sem dar idades, e não condiciona os
#' campos de causa externa.
#'
#' @return Um `data.frame` com uma linha por campo e as colunas `campo`,
#'   `rotulo`, `ignorado` e `valido` (códigos separados por `|`; vazio quando
#'   não há), `aplica` e `origem`.
#' @references
#' Ministério da Saúde. Dicionário de dados do SIM, 2025.
#' <https://s3.sa-east-1.amazonaws.com/ckan.saude.gov.br/SIM/Dicionario_SIM_2025.pdf>
#'
#' Ministério da Saúde. Declaração de Óbito: manual de instruções para
#' preenchimento. Brasília, 2022.
#' @export
#' @examples
#' head(regras_sim())
#'
#' # Mudar uma regra: contar ocupação só a partir dos 5 anos já é o padrão;
#' # aqui ela passa a valer para todo óbito não fetal
#' regras <- regras_sim()
#' regras$aplica[regras$campo == "OCUP"] <- "nao_fetal"
regras_sim <- function() {
  linha <- function(campo, rotulo, ignorado, valido, aplica, origem) {
    data.frame(campo, rotulo, ignorado, valido, aplica, origem)
  }
  rbind(
    linha("SEXO", "Sexo", "0|9|I", "1|2|M|F", "todos", "dicionario"),
    linha("RACACOR", "Ra\u00e7a/cor", "9", "1|2|3|4|5", "todos", "pacote"),
    linha("IDADE", "Idade", "000|999|9", "", "nao_fetal", "dicionario"),
    linha("ESTCIV", "Situa\u00e7\u00e3o conjugal", "9", "1|2|3|4|5", "nao_fetal", "pacote"),
    linha("ESC", "Escolaridade (anos)", "9", "1|2|3|4|5", "nao_fetal", "pacote"),
    linha("ESC2010", "Escolaridade (n\u00edvel)", "9", "0|1|2|3|4|5", "nao_fetal", "pacote"),
    linha("OCUP", "Ocupa\u00e7\u00e3o", "", "", "cinco_anos", "dicionario"),
    linha("CODMUNRES", "Munic\u00edpio de resid\u00eancia", "", "", "todos", "pacote"),
    linha("CODMUNOCOR", "Munic\u00edpio de ocorr\u00eancia", "", "", "todos", "pacote"),
    linha("LOCOCOR", "Local de ocorr\u00eancia", "9", "1|2|3|4|5|6", "todos", "dicionario"),
    linha("CAUSABAS", "Causa b\u00e1sica", "", "", "todos", "pacote"),
    linha("ASSISTMED", "Assist\u00eancia m\u00e9dica", "9", "1|2", "todos", "pacote"),
    linha("NECROPSIA", "Necropsia", "9", "1|2", "todos", "pacote"),
    linha("IDADEMAE", "Idade da m\u00e3e", "0|00|99", "", "fetal_ou_menor_1", "manual"),
    linha("ESCMAE", "Escolaridade da m\u00e3e (anos)", "9", "1|2|3|4|5", "fetal_ou_menor_1", "manual"),
    linha("ESCMAE2010", "Escolaridade da m\u00e3e (n\u00edvel)", "9", "0|1|2|3|4|5", "fetal_ou_menor_1", "manual"),
    linha("OCUPMAE", "Ocupa\u00e7\u00e3o da m\u00e3e", "", "", "fetal_ou_menor_1", "manual"),
    linha("GRAVIDEZ", "Tipo de gravidez", "9", "1|2|3", "fetal_ou_menor_1", "manual"),
    linha("SEMAGESTAC", "Semanas de gesta\u00e7\u00e3o", "9|99", "", "fetal_ou_menor_1", "manual"),
    linha("PARTO", "Tipo de parto", "9", "1|2", "fetal_ou_menor_1", "manual"),
    linha("OBITOPARTO", "Morte em rela\u00e7\u00e3o ao parto", "9", "1|2|3", "fetal_ou_menor_1", "manual"),
    linha("PESO", "Peso ao nascer", "0|0000|9999", "", "fetal_ou_menor_1", "manual"),
    linha("TPMORTEOCO", "Morte na gravidez, parto ou puerp\u00e9rio", "9", "1|2|3|4|5|8", "mulher_10_49", "pacote"),
    linha("CIRCOBITO", "Circunst\u00e2ncia da morte", "9", "1|2|3|4", "causa_externa", "pacote"),
    linha("ACIDTRAB", "Acidente de trabalho", "9", "1|2", "causa_externa", "pacote"),
    linha("FONTE", "Fonte da informa\u00e7\u00e3o", "9", "1|2|3|4", "causa_externa", "pacote")
  )
}

# Colunas necessárias para decidir cada condição
colunas_da_condicao <- list(
  todos = character(),
  nao_fetal = "TIPOBITO",
  cinco_anos = c("TIPOBITO", "IDADE"),
  fetal_ou_menor_1 = c("TIPOBITO", "IDADE"),
  mulher_10_49 = c("TIPOBITO", "SEXO", "IDADE"),
  causa_externa = "CAUSABAS"
)

# TRUE, FALSE ou NA (não dá para saber) para cada óbito
condicao_se_aplica <- function(dados, aplica) {
  n <- nrow(dados)
  if (aplica == "todos") {
    return(rep(TRUE, n))
  }
  if (aplica == "causa_externa") {
    causa <- limpar(dados$CAUSABAS)
    return(ifelse(is.na(causa), NA, grepl("^[VWXY]", toupper(causa))))
  }
  fetal <- limpar(dados$TIPOBITO)
  fetal <- ifelse(fetal %in% c("1", "2"), fetal == "1", NA)
  if (aplica == "nao_fetal") {
    return(!fetal)
  }
  anos <- idade_em_anos(dados$IDADE)
  switch(aplica,
    cinco_anos = !fetal & anos >= 5,
    fetal_ou_menor_1 = fetal | anos < 1,
    mulher_10_49 = {
      sexo <- toupper(limpar(dados$SEXO))
      mulher <- ifelse(sexo %in% c("1", "2", "M", "F"), sexo %in% c("2", "F"), NA)
      !fetal & mulher & anos >= 10 & anos <= 49
    }
  )
}

# Anos completos a partir da idade codificada do SIM. O primeiro dígito é a
# unidade: 4 = anos, 5 = 100 anos ou mais, menores que 4 = menos de 1 ano.
idade_em_anos <- function(idade) {
  idade <- limpar(idade)
  idade[idade %in% c("000", "999", "9") | !grepl("^[0-5][0-9]{2}$", idade)] <- NA
  unidade <- substr(idade, 1, 1)
  valor <- as.integer(substr(idade, 2, 3))
  ifelse(unidade == "5", 100L + valor, ifelse(unidade == "4", valor, 0L))
}

limpar <- function(x) {
  x <- trimws(as.character(x))
  x[!is.na(x) & x == ""] <- NA
  x
}
