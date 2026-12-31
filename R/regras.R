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
#' - `causa_externa`: causa básica com código V, W, X ou Y da CID-10.
#'
#' As condições de [regras_sinasc()] e [regras_sinan_tb()] também podem ser
#' usadas.
#'
#' Em `ignorado`, `UF0000` é um modelo, não um código: vale para qualquer
#' município terminado em 0000 depois da UF, como `310000`.
#'
#' A coluna `origem` separa o que está escrito em documento oficial
#' (`dicionario`, `manual` ou `portaria`) do que é definição deste pacote
#' (`pacote`).
#'
#' O dicionário e o manual pedem `TPMORTEOCO` em óbito de "mulher fértil", sem
#' dar idades. A faixa de 10 a 49 anos vem da Portaria 1.119/2008, que regula a
#' vigilância de óbitos maternos. Estudos internacionais costumam usar 15 a 49
#' anos: cuidado ao comparar.
#'
#' A condição `causa_externa` é definição do pacote: o dicionário não condiciona
#' esses campos.
#'
#' Também são do pacote os códigos de ignorado que o dicionário não traz: 000 e
#' 999 na idade, 0 e 99 na idade da mãe, 99 em semanas de gestação e 0 e 9999 no
#' peso. A condição desses campos vem dos documentos.
#'
#' Em `QTDFILVIVO` e `QTDFILMORT`, o dicionário diz "9 - ignorado", mas o campo
#' tem dois dígitos. Nos arquivos de Minas Gerais de 2022, tanto 09 quanto 99
#' aparecem, e 99 é bem mais comum. Aqui, 09 são nove filhos e 99 é ignorado.
#'
#' @return Um `data.frame` com uma linha por campo e as colunas `campo`,
#'   `rotulo`, `ignorado` e `valido` (códigos separados por `|`; vazio quando
#'   não há), `aplica` e `origem`.
#' @references
#' Ministério da Saúde. Dicionário de dados do SIM, 2025.
#' <https://s3.sa-east-1.amazonaws.com/ckan.saude.gov.br/SIM/Dicionario_SIM_2025.pdf>
#'
#' Ministério da Saúde. Portaria nº 1.119, de 5 de junho de 2008, art. 2º, § 3º.
#' <https://bvsms.saude.gov.br/bvs/saudelegis/gm/2008/prt1119_05_06_2008.html>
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
    linha("IDADE", "Idade", "000|999|9", "", "nao_fetal", "pacote"),
    linha("ESTCIV", "Situa\u00e7\u00e3o conjugal", "9", "1|2|3|4|5", "nao_fetal", "pacote"),
    linha("ESC", "Escolaridade (anos)", "9", "1|2|3|4|5", "nao_fetal", "pacote"),
    linha("ESC2010", "Escolaridade (n\u00edvel)", "9", "0|1|2|3|4|5", "nao_fetal", "pacote"),
    linha("OCUP", "Ocupa\u00e7\u00e3o", "", "", "cinco_anos", "dicionario"),
    linha("CODMUNRES", "Munic\u00edpio de resid\u00eancia", "UF0000", "", "todos", "pacote"),
    linha("CODMUNOCOR", "Munic\u00edpio de ocorr\u00eancia", "UF0000", "", "todos", "pacote"),
    linha("LOCOCOR", "Local de ocorr\u00eancia", "9", "1|2|3|4|5|6", "todos", "dicionario"),
    linha("CAUSABAS", "Causa b\u00e1sica", "", "", "todos", "pacote"),
    linha("ASSISTMED", "Assist\u00eancia m\u00e9dica", "9", "1|2", "todos", "pacote"),
    linha("NECROPSIA", "Necropsia", "9", "1|2", "todos", "pacote"),
    linha("IDADEMAE", "Idade da m\u00e3e", "0|00|99", "", "fetal_ou_menor_1", "pacote"),
    linha("ESCMAE", "Escolaridade da m\u00e3e (anos)", "9", "1|2|3|4|5", "fetal_ou_menor_1", "manual"),
    linha("ESCMAE2010", "Escolaridade da m\u00e3e (n\u00edvel)", "9", "0|1|2|3|4|5", "fetal_ou_menor_1", "manual"),
    linha("OCUPMAE", "Ocupa\u00e7\u00e3o da m\u00e3e", "", "", "fetal_ou_menor_1", "manual"),
    linha("QTDFILVIVO", "Filhos vivos", "99", "", "fetal_ou_menor_1", "pacote"),
    linha("QTDFILMORT", "Filhos mortos e perdas", "99", "", "fetal_ou_menor_1", "pacote"),
    linha("GRAVIDEZ", "Tipo de gravidez", "9", "1|2|3", "fetal_ou_menor_1", "manual"),
    linha("SEMAGESTAC", "Semanas de gesta\u00e7\u00e3o", "9|99", "", "fetal_ou_menor_1", "pacote"),
    linha("PARTO", "Tipo de parto", "9", "1|2", "fetal_ou_menor_1", "manual"),
    linha("OBITOPARTO", "Morte em rela\u00e7\u00e3o ao parto", "9", "1|2|3", "fetal_ou_menor_1", "manual"),
    linha("PESO", "Peso ao nascer", "0|0000|9999", "", "fetal_ou_menor_1", "pacote"),
    linha("TPMORTEOCO", "Morte na gravidez, parto ou puerp\u00e9rio", "9", "1|2|3|4|5|8", "mulher_10_49", "portaria"),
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
  causa_externa = "CAUSABAS",
  mae_com_serie = "ESCMAE2010",
  com_prenatal = "CONSULTAS",
  parto_cesareo = "PARTO",
  com_anomalia = "IDANOMAL",
  sete_anos = "NU_IDADE_N",
  mulher_7_anos = c("CS_SEXO", "NU_IDADE_N"),
  forma_pulmonar = "FORMA",
  forma_extrapulmonar = "FORMA",
  hiv_positivo = "HIV",
  cultura_positiva = "CULTURA_ES",
  sem_pos_obito = "TRATAMENTO",
  encerrado = "SITUA_ENCE",
  encerrado_transferencia = "SITUA_ENCE"
)

# TRUE, FALSE ou NA (não dá para saber) para cada registro
condicao_se_aplica <- function(dados, aplica) {
  campo <- function(nome) ler_campo(dados, nome)
  fetal <- function() entre(campo("TIPOBITO"), "1", "2")
  anos <- function() idade_em_anos(dados$IDADE)
  switch(aplica,
    todos = rep(TRUE, nrow(dados)),
    causa_externa = comeca_com(campo("CAUSABAS"), "^[VWXY]"),
    nao_fetal = !fetal(),
    cinco_anos = !fetal() & anos() >= 5,
    fetal_ou_menor_1 = fetal() | anos() < 1,
    mulher_10_49 = {
      idade <- anos()
      !fetal() & eh_mulher(campo("SEXO")) & idade >= 10 & idade <= 49
    },
    mae_com_serie = entre(campo("ESCMAE2010"), c("1", "2", "3"), c("0", "4", "5")),
    com_prenatal = entre(campo("CONSULTAS"), c("2", "3", "4"), "1"),
    parto_cesareo = entre(campo("PARTO"), "2", "1"),
    com_anomalia = entre(campo("IDANOMAL"), "1", "2"),
    sete_anos = idade_sinan(dados$NU_IDADE_N) >= 7,
    mulher_7_anos = eh_mulher(campo("CS_SEXO")) & idade_sinan(dados$NU_IDADE_N) >= 7,
    forma_pulmonar = entre(campo("FORMA"), c("1", "3"), "2"),
    forma_extrapulmonar = entre(campo("FORMA"), c("2", "3"), "1"),
    hiv_positivo = entre(campo("HIV"), "1", c("2", "3", "4")),
    cultura_positiva = entre(campo("CULTURA_ES"), "1", c("2", "3", "4")),
    # Entrada desconhecida (4) não é pós-óbito
    sem_pos_obito = entre(campo("TRATAMENTO"), as.character(1:5), "6"),
    encerrado = campo("SITUA_ENCE") %in% as.character(1:10),
    encerrado_transferencia = campo("SITUA_ENCE") %in% "5"
  )
}

# TRUE se o valor está em `sim`, FALSE se está em `nao`, NA nos demais
entre <- function(valor, sim, nao) {
  ifelse(valor %in% c(sim, nao), valor %in% sim, NA)
}

eh_mulher <- function(sexo) entre(sexo, c("2", "F", "f"), c("1", "M", "m"))

# grepl que devolve NA quando não há valor
comeca_com <- function(valor, padrao) {
  por_valor(valor, function(x) ifelse(is.na(x), NA, grepl(padrao, toupper(x), perl = TRUE)))
}

# Anos completos a partir da idade codificada do SIM. O primeiro dígito é a
# unidade: 4 = anos, 5 = 100 anos ou mais, menores que 4 = menos de 1 ano.
idade_em_anos <- function(idade) {
  por_valor(ler_idade(idade), function(idade) {
    idade[idade %in% c("000", "999", "9") | !grepl("^[0-5][0-9]{2}$", idade)] <- NA
    unidade <- substr(idade, 1, 1)
    valor <- as.integer(substr(idade, 2, 3))
    ifelse(unidade == "5", 100L + valor, ifelse(unidade == "4", valor, 0L))
  })
}

# Idade do SINAN: o primeiro dígito é a unidade (1 hora, 2 dia, 3 mês, 4 ano)
idade_sinan <- function(idade) {
  por_valor(limpar(idade), function(x) {
    x[!grepl("^[1-4][0-9]{3}$", x)] <- NA
    ifelse(substr(x, 1, 1) == "4", as.integer(substr(x, 2, 4)), 0L)
  })
}

ler_campo <- function(dados, campo) {
  switch(campo,
    IDADE = ler_idade(dados[[campo]]),
    # O mesmo código aparece como 3 e como 03
    SITUA_ENCE = por_valor(limpar(dados[[campo]]), function(x) sub("^0([0-9])$", "\\1", x)),
    limpar(dados[[campo]])
  )
}

# Em coluna numérica, "030" (30 minutos) virou 30: devolve os zeros. O 9 fica
# como está, porque é o código de ignorado do dicionário.
ler_idade <- function(idade) {
  numero <- is.numeric(idade)
  idade <- limpar(idade)
  if (!numero) {
    return(idade)
  }
  por_valor(idade, function(x) {
    curto <- !is.na(x) & x != "9" & grepl("^[0-9]{1,2}$", x)
    x[curto] <- sprintf("%03d", as.integer(x[curto]))
    x
  })
}

# Texto sem espaços; vazio vira NA. O SINAN também usa um ponto como vazio.
limpar <- function(x) {
  por_valor(x, function(x) {
    # as.character(500000) daria "5e+05"
    if (is.double(x) && !is.object(x)) {
      x <- ifelse(is.na(x), NA, formatC(x, format = "fg", digits = 15))
    }
    x <- trimws(as.character(x))
    x[x %in% c("", ".")] <- NA
    x
  })
}

# Aplica f só aos valores distintos. Em microdados eles se repetem muito, e
# isso é bem mais rápido do que passar por todas as linhas.
por_valor <- function(x, f) {
  distintos <- unique(x)
  f(distintos)[match(x, distintos)]
}
