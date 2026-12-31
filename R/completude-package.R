#' @keywords internal
"_PACKAGE"

#' Óbitos fictícios no formato do SIM
#'
#' Mil óbitos **inventados**, sorteados por script, para exemplos e testes. As
#' porcentagens não descrevem lugar nem ano nenhum.
#'
#' @format `data.frame` com 1.000 linhas, `TIPOBITO`, `DTOBITO` e a maior parte
#'   dos campos de [regras_sim()], todos como texto e com os códigos do SIM.
#' @source `data-raw/sim_exemplo.R`, no repositório do pacote.
"sim_exemplo"

#' Nascidos vivos fictícios no formato do SINASC
#'
#' Mil nascimentos **inventados**, sorteados por script, para exemplos e testes.
#' As porcentagens não descrevem lugar nem ano nenhum. Alguns registros têm
#' contradições de propósito, para os exemplos de [inconsistencias()].
#'
#' @format `data.frame` com 1.000 linhas, `DTNASC` e a maior parte dos campos de
#'   [regras_sinasc()], todos como texto e com os códigos do SINASC.
#' @source `data-raw/sinasc_exemplo.R`, no repositório do pacote.
"sinasc_exemplo"

#' Notificações fictícias de tuberculose no formato do SINAN
#'
#' Mil notificações **inventadas**, sorteadas por script, para exemplos e testes.
#' As porcentagens não descrevem lugar nem ano nenhum. Alguns registros têm
#' contradições de propósito, para os exemplos de [inconsistencias()].
#'
#' @format `data.frame` com 1.000 linhas, com os campos de [regras_sinan_tb()] e
#'   as datas, todos como texto e com os códigos do SINAN.
#' @source `data-raw/sinan_tb_exemplo.R`, no repositório do pacote.
"sinan_tb_exemplo"
