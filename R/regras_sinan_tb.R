#' Regras de preenchimento do SINAN de tuberculose
#'
#' O mesmo que [regras_sim()], para os casos de tuberculose notificados no
#' SINAN (arquivos `TUBEBR*.dbc`). Use em
#' `completude(dados, regras = regras_sinan_tb())`.
#'
#' Valores de `aplica` usados aqui:
#'
#' - `todos`: todas as notificações;
#' - `sete_anos`: 7 anos ou mais. Abaixo disso, a escolaridade é "não se aplica";
#' - `mulher_7_anos`: mulheres de 7 anos ou mais;
#' - `forma_pulmonar`, `forma_extrapulmonar`: `FORMA` 1 ou 3, e 2 ou 3;
#' - `hiv_positivo`: `HIV` igual a 1;
#' - `cultura_positiva`: `CULTURA_ES` igual a 1;
#' - `sem_pos_obito`: tipo de entrada diferente de pós-óbito;
#' - `encerrado`: `SITUA_ENCE` preenchida;
#' - `encerrado_transferencia`: `SITUA_ENCE` igual a 5.
#'
#' **Exame não realizado é informação.** Em `HIV`, `CULTURA_ES`, `RAIOX_TORA` e
#' outros exames, "não realizado" conta como preenchido: a ficha diz o que
#' aconteceu. Para medir oferta de exame, use outra conta.
#'
#' São do pacote: 9 como ignorado em `CS_RACA`, que as instruções não trazem; 4
#' ("idade gestacional ignorada") e 9 como ignorados em `CS_GESTANT`; e a condição
#' `sem_pos_obito`.
#'
#' `SITUA_ENCE` vazia inclui casos ainda em tratamento. Nos anos recentes, a
#' incompletude desse campo não é só falha de preenchimento.
#'
#' As baciloscopias mensais de acompanhamento ficaram de fora, porque dependem de
#' o caso ainda estar em tratamento em cada mês. Uma transferência pode gerar mais
#' de uma notificação da mesma pessoa: aqui se contam notificações, não pessoas.
#'
#' @return Um `data.frame` no formato de [regras_sim()].
#' @references
#' Ministério da Saúde. Sinan Net, versão 5.0. Dicionário de dados: tuberculose,
#' 2020.
#' <http://portalsinan.saude.gov.br/images/documentos/Agravos/Tuberculose/DICI_DADOS_NET_Tuberculose_23_07_2020.pdf>
#'
#' Ministério da Saúde. Sinan Net, versão 5.0. Tuberculose: instruções para o
#' preenchimento da ficha de notificação/investigação.
#' <https://rfsaldanha.github.io/sis/assets/sinan/agravos/TUBEN_INSTRUCIONAL.pdf>
#' @export
#' @examples
#' regras_sinan_tb()[c("campo", "aplica", "origem")]
regras_sinan_tb <- function() {
  linha <- function(campo, rotulo, ignorado, valido, aplica, origem) {
    data.frame(campo, rotulo, ignorado, valido, aplica, origem)
  }
  rbind(
    linha("CS_SEXO", "Sexo", "I", "M|F", "todos", "manual"),
    linha("CS_GESTANT", "Gesta\u00e7\u00e3o", "4|9", "1|2|3|5|6", "mulher_7_anos", "pacote"),
    linha("CS_RACA", "Ra\u00e7a/cor", "9", "1|2|3|4|5", "todos", "pacote"),
    linha("CS_ESCOL_N", "Escolaridade", "9|09", "0|1|2|3|4|5|6|7|8|00|01|02|03|04|05|06|07|08", "sete_anos", "manual"),
    linha("TRATAMENTO", "Tipo de entrada", "4", "1|2|3|5|6", "todos", "dicionario"),
    linha("POP_LIBER", "Popula\u00e7\u00e3o privada de liberdade", "9", "1|2", "todos", "dicionario"),
    linha("POP_RUA", "Popula\u00e7\u00e3o em situa\u00e7\u00e3o de rua", "9", "1|2", "todos", "dicionario"),
    linha("POP_SAUDE", "Profissional de sa\u00fade", "9", "1|2", "todos", "dicionario"),
    linha("POP_IMIG", "Imigrante", "9", "1|2", "todos", "dicionario"),
    linha("BENEF_GOV", "Benefici\u00e1rio de transfer\u00eancia de renda", "9", "1|2", "todos", "dicionario"),
    linha("FORMA", "Forma cl\u00ednica", "", "1|2|3", "todos", "dicionario"),
    linha("EXTRAPU1_N", "Localiza\u00e7\u00e3o extrapulmonar", "", "1|2|3|4|5|6|7|8|9|10", "forma_extrapulmonar", "dicionario"),
    linha("AGRAVAIDS", "Aids", "9", "1|2", "todos", "dicionario"),
    linha("AGRAVALCOO", "Alcoolismo", "9", "1|2", "todos", "dicionario"),
    linha("AGRAVDIABE", "Diabetes", "9", "1|2", "todos", "dicionario"),
    linha("AGRAVDOENC", "Doen\u00e7a mental", "9", "1|2", "todos", "dicionario"),
    linha("AGRAVDROGA", "Uso de drogas il\u00edcitas", "9", "1|2", "todos", "dicionario"),
    linha("AGRAVTABAC", "Tabagismo", "9", "1|2", "todos", "dicionario"),
    linha("AGRAVOUTRA", "Outras doen\u00e7as associadas", "9", "1|2", "todos", "dicionario"),
    linha("BACILOSC_E", "Baciloscopia de escarro no diagn\u00f3stico", "", "1|2|3", "forma_pulmonar", "dicionario"),
    linha("RAIOX_TORA", "Radiografia do t\u00f3rax", "", "1|2|3|4", "todos", "dicionario"),
    linha("HIV", "Teste de HIV", "", "1|2|3|4", "todos", "dicionario"),
    linha("ANT_RETRO", "Terapia antirretroviral", "9", "1|2", "hiv_positivo", "dicionario"),
    linha("HISTOPATOL", "Histopatologia", "", "1|2|3|4|5", "todos", "dicionario"),
    linha("CULTURA_ES", "Cultura", "", "1|2|3|4", "todos", "dicionario"),
    linha("TEST_MOLEC", "Teste molecular r\u00e1pido", "", "1|2|3|4|5", "todos", "dicionario"),
    linha("TEST_SENSI", "Teste de sensibilidade", "", "1|2|3|4|5|6|7", "cultura_positiva", "dicionario"),
    linha("DT_INIC_TR", "In\u00edcio do tratamento", "", "", "sem_pos_obito", "pacote"),
    linha("NU_CONTATO", "Contatos identificados", "", "", "todos", "dicionario"),
    linha("TRATSUP_AT", "Tratamento diretamente observado", "9", "1|2", "sem_pos_obito", "pacote"),
    linha("SITUA_ENCE", "Situa\u00e7\u00e3o de encerramento", "", "1|2|3|4|5|6|7|8|9|10", "todos", "dicionario"),
    linha("DT_ENCERRA", "Data de encerramento", "", "", "encerrado", "dicionario"),
    linha("TRANSF", "Tipo de transfer\u00eancia", "9", "1|2|3|4", "encerrado_transferencia", "dicionario")
  )
}
