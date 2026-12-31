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
#' - `encerrado`: `SITUA_ENCE` com código de 1 a 10;
#' - `encerrado_transferencia`: `SITUA_ENCE` igual a 5.
#'
#' **Exame não realizado é informação.** Em `HIV`, `CULTURA_ES`, `RAIOX_TORA` e
#' outros exames, "não realizado" conta como preenchido: a ficha diz o que
#' aconteceu. Para medir oferta de exame, use outra conta.
#'
#' **Zero é falta de resposta.** O dicionário não traz o código 0, mas os arquivos
#' de 2010 a 2017 têm 0 onde os de 2018 em diante têm vazio. O pacote conta esse 0
#' como ignorado, menos em `CS_ESCOL_N`, em que 0 é "sem escolaridade", e em
#' `NU_CONTATO`, em que pode ser zero contatos: nesse campo, a falta de resposta
#' nos anos antigos não aparece.
#'
#' **Campos novos.** `POP_LIBER`, `POP_RUA`, `POP_SAUDE`, `POP_IMIG`, `BENEF_GOV`,
#' `AGRAVDROGA`, `AGRAVTABAC`, `ANT_RETRO` e `TEST_MOLEC` entraram na ficha depois
#' de 2010. Nos primeiros anos, a incompletude perto de 100% quer dizer que o
#' campo ainda não era perguntado.
#'
#' A coluna `origem` diz `pacote` quando a condição ou um código de ignorado,
#' fora o 0, é definição nossa: 9 em `CS_RACA`, `RAIOX_TORA`, `HISTOPATOL`,
#' `TEST_MOLEC` e `TEST_SENSI`; 99 em `EXTRAPU1_N`; 4 ("idade gestacional
#' ignorada") e 9 em `CS_GESTANT`; e a condição `sem_pos_obito`.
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
    linha("CS_GESTANT", "Gesta\u00e7\u00e3o", "0|4|9", "1|2|3|5|6", "mulher_7_anos", "pacote"),
    linha("CS_RACA", "Ra\u00e7a/cor", "0|9", "1|2|3|4|5", "todos", "pacote"),
    linha("CS_ESCOL_N", "Escolaridade", "9|09", "0|1|2|3|4|5|6|7|8|00|01|02|03|04|05|06|07|08", "sete_anos", "manual"),
    linha("TRATAMENTO", "Tipo de entrada", "0|4", "1|2|3|5|6", "todos", "dicionario"),
    linha("POP_LIBER", "Popula\u00e7\u00e3o privada de liberdade", "0|9", "1|2", "todos", "dicionario"),
    linha("POP_RUA", "Popula\u00e7\u00e3o em situa\u00e7\u00e3o de rua", "0|9", "1|2", "todos", "dicionario"),
    linha("POP_SAUDE", "Profissional de sa\u00fade", "0|9", "1|2", "todos", "dicionario"),
    linha("POP_IMIG", "Imigrante", "0|9", "1|2", "todos", "dicionario"),
    linha("BENEF_GOV", "Benefici\u00e1rio de transfer\u00eancia de renda", "0|9", "1|2", "todos", "dicionario"),
    linha("FORMA", "Forma cl\u00ednica", "0", "1|2|3", "todos", "dicionario"),
    linha("EXTRAPU1_N", "Localiza\u00e7\u00e3o extrapulmonar", "0|99", "1|2|3|4|5|6|7|8|9|10", "forma_extrapulmonar", "pacote"),
    linha("AGRAVAIDS", "Aids", "0|9", "1|2", "todos", "dicionario"),
    linha("AGRAVALCOO", "Alcoolismo", "0|9", "1|2", "todos", "dicionario"),
    linha("AGRAVDIABE", "Diabetes", "0|9", "1|2", "todos", "dicionario"),
    linha("AGRAVDOENC", "Doen\u00e7a mental", "0|9", "1|2", "todos", "dicionario"),
    linha("AGRAVDROGA", "Uso de drogas il\u00edcitas", "0|9", "1|2", "todos", "dicionario"),
    linha("AGRAVTABAC", "Tabagismo", "0|9", "1|2", "todos", "dicionario"),
    linha("AGRAVOUTRA", "Outras doen\u00e7as associadas", "0|9", "1|2", "todos", "dicionario"),
    linha("BACILOSC_E", "Baciloscopia de escarro no diagn\u00f3stico", "0", "1|2|3", "forma_pulmonar", "dicionario"),
    linha("RAIOX_TORA", "Radiografia do t\u00f3rax", "0|9", "1|2|3|4", "todos", "pacote"),
    linha("HIV", "Teste de HIV", "0", "1|2|3|4", "todos", "dicionario"),
    linha("ANT_RETRO", "Terapia antirretroviral", "0|9", "1|2", "hiv_positivo", "dicionario"),
    linha("HISTOPATOL", "Histopatologia", "0|9", "1|2|3|4|5", "todos", "pacote"),
    linha("CULTURA_ES", "Cultura", "0", "1|2|3|4", "todos", "dicionario"),
    linha("TEST_MOLEC", "Teste molecular r\u00e1pido", "0|9", "1|2|3|4|5", "todos", "pacote"),
    linha("TEST_SENSI", "Teste de sensibilidade", "0|9", "1|2|3|4|5|6|7", "cultura_positiva", "pacote"),
    linha("DT_INIC_TR", "In\u00edcio do tratamento", "", "", "sem_pos_obito", "pacote"),
    linha("NU_CONTATO", "Contatos identificados", "", "", "todos", "dicionario"),
    linha("TRATSUP_AT", "Tratamento diretamente observado", "0|9", "1|2", "sem_pos_obito", "pacote"),
    linha("SITUA_ENCE", "Situa\u00e7\u00e3o de encerramento", "0", "1|2|3|4|5|6|7|8|9|10", "todos", "dicionario"),
    linha("DT_ENCERRA", "Data de encerramento", "", "", "encerrado", "dicionario"),
    linha("TRANSF", "Tipo de transfer\u00eancia", "0|9", "1|2|3|4", "encerrado_transferencia", "dicionario")
  )
}
