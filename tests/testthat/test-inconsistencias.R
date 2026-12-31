obitos <- data.frame(
  TIPOBITO = c("1", "1", "2", "2", "2", "2"),
  SEXO = c("1", "2", "1", "1", "2", "0"),
  IDADE = c("201", "000", "430", "404", "430", "300"),
  CAUSABAS = c("P209", "P209", "O95", "I219", "O95", "O95"),
  TPMORTEOCO = c(NA, NA, "4", "8", "1", "1"),
  DTNASC = c("01022020", "02022020", "10101990", "1012016", NA, "05052020"),
  DTOBITO = c("01022020", "03022020", "09101990", "05052020", "05052020", "05052020"),
  OCUP = c(NA, NA, "622020", "999991", "622020", NA),
  IDADEMAE = c("20", "20", "25", NA, "99", "30"),
  GRAVIDEZ = c("1", "1", NA, NA, "9", "1"),
  PARTO = c("1", "1", NA, NA, NA, "1"),
  ESCMAE2010 = c("1", "4", NA, NA, NA, "9"),
  SERIESCMAE = c("3", "3", NA, NA, NA, "3"),
  uf = c("a", "a", "a", "b", "b", "b")
)

test_that("contradições do SIM", {
  x <- inconsistencias(obitos)
  confere <- function(regra, valores) {
    expect_equal(unlist(x[x$regra == regra, c("n_avaliado", "n_inconsistente")], use.names = FALSE), valores)
  }
  expect_equal(nrow(x), 8)
  confere("materna_em_homem", c(3, 1)) # sexo ignorado não é avaliado
  confere("periodo_materno_em_homem", c(3, 1))
  confere("fetal_com_idade", c(2, 1)) # 000 é ignorado, não idade
  confere("fetal_datas_diferentes", c(2, 1))
  confere("nascimento_apos_obito", c(5, 1))
  confere("ocupacao_menor_5", c(2, 1))
  confere("dados_mae_1_ano_ou_mais", c(3, 1)) # 99 e 9 são ignorados
  confere("serie_mae_sem_nivel", c(1, 1)) # nível ignorado não é avaliado
})

test_that("grupos somam o total", {
  total <- inconsistencias(obitos)
  grupos <- inconsistencias(obitos, por = "uf")
  soma <- rowsum(grupos$n_inconsistente, grupos$regra)
  expect_equal(soma[total$regra, 1], total$n_inconsistente, ignore_attr = TRUE)
})

test_that("registros marcados batem com a contagem", {
  x <- inconsistencias(obitos)
  for (i in seq_len(nrow(x))) {
    marcados <- registros_inconsistentes(obitos, x$regra[i])
    expect_false(anyNA(marcados))
    expect_length(marcados, nrow(obitos))
    expect_equal(sum(marcados), x$n_inconsistente[i])
  }
})

test_that("colunas que faltam: aviso no padrão, erro se a regra foi pedida", {
  expect_message(inconsistencias(obitos[c("SEXO", "CAUSABAS")]), "fetal_com_idade")
  expect_error(inconsistencias(obitos["SEXO"], regras = "materna_em_homem"), "CAUSABAS")
  expect_error(inconsistencias(obitos["SEXO"]), "nenhuma regra")
  expect_error(inconsistencias(obitos, regras = "xyz"), "desconhecida")
  expect_error(registros_inconsistentes(obitos, c("a", "b")), "nome de uma regra")
})

test_that("gráfico devolve a matriz desenhada", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  x <- completude(sim_exemplo)
  m <- grafico_completude(x)
  expect_equal(unname(m[x$campo, 1]), x$incompletude)
  expect_false(is.unsorted(-m[, 1]))
  sim_exemplo$ano <- ano_obito(sim_exemplo$DTOBITO)
  y <- completude(sim_exemplo, por = "ano")
  m <- grafico_completude(y)
  expect_equal(colnames(m), c("2022", "2023"))
  expect_equal(unname(m["PARTO", "2023"]), y$incompletude[y$campo == "PARTO" & y$ano == 2023])
  expect_error(grafico_completude(data.frame(a = 1)), "completude")
})
