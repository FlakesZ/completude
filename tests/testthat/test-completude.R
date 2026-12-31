# Oito óbitos com resposta conhecida
obitos <- data.frame(
  TIPOBITO = c("1", "2", "2", "2", "2", "2", "2", NA),
  IDADE = c(NA, "301", "430", "445", "480", "502", "999", "450"),
  SEXO = c("1", "2", "2", "2", "1", "2", "2", "2"),
  RACACOR = c("1", "", NA, "9", "4", "4", "7", "1"),
  IDADEMAE = c("20", NA, NA, NA, NA, NA, NA, NA),
  TPMORTEOCO = c(NA, NA, "8", "9", NA, NA, NA, NA),
  CIRCOBITO = c(NA, NA, "1", NA, NA, NA, NA, "9"),
  CAUSABAS = c("P209", "R95", "V892", "R99", "I219", "R54", NA, "X954"),
  CODMUNRES = c("310620", "310000", "3106200", "310620", "310620", "310620", "310620", ""),
  uf = c("a", "a", "a", "a", "b", "b", "b", "b")
)
linha <- function(x, campo) x[x$campo == campo, ]

test_that("vazio, ignorado e inválido são contados em separado", {
  x <- linha(completude(obitos), "RACACOR")
  expect_equal(x$n_aplicavel, 8)
  expect_equal(x$n_vazio, 2)
  expect_equal(x$n_ignorado, 1)
  expect_equal(x$n_invalido, 1)
  expect_equal(x$incompletude, 100 * 3 / 8)
  expect_equal(as.character(x$classe), "ruim")
})

test_that("o denominador só tem óbitos em que o campo se aplica", {
  x <- completude(obitos)
  mae <- linha(x, "IDADEMAE") # o fetal e o de 1 mês
  expect_equal(mae$n_aplicavel, 2)
  expect_equal(mae$n_vazio, 1)
  expect_equal(mae$n_indefinido, 2) # idade 999 e tipo de óbito vazio
  mulher <- linha(x, "TPMORTEOCO") # as de 30 e 45 anos
  expect_equal(mulher$n_aplicavel, 2)
  expect_equal(mulher$n_ignorado, 1)
  externa <- linha(x, "CIRCOBITO") # V892 e X954
  expect_equal(externa$n_aplicavel, 2)
  expect_equal(externa$incompletude, 50)
  expect_equal(externa$n_indefinido, 1)
})

test_that("município ignorado termina em 0000", {
  x <- linha(completude(obitos), "CODMUNRES")
  expect_equal(c(x$n_vazio, x$n_ignorado), c(1, 1))
})

test_that("grupos somam o total", {
  total <- completude(obitos)
  grupos <- completude(obitos, por = "uf")
  colunas <- c("n_aplicavel", "n_vazio", "n_ignorado", "n_invalido", "n_indefinido")
  soma <- rowsum(as.matrix(grupos[colunas]), grupos$campo)
  expect_equal(unname(soma[total$campo, ]), unname(as.matrix(total[colunas])))
  expect_equal(nrow(grupos), 2 * nrow(total))
})

test_that("grupo com chave vazia não some", {
  obitos$uf[1] <- NA
  x <- completude(obitos, por = "uf", campos = "RACACOR")
  expect_equal(sum(x$n_aplicavel), 8)
  expect_true(anyNA(x$uf))
})

test_that("campo que não se aplica a ninguém dá NA, não zero", {
  x <- completude(obitos[5:6, ], campos = "IDADEMAE")
  expect_equal(x$n_aplicavel, 0)
  expect_true(is.na(x$incompletude))
  expect_true(is.na(x$classe))
})

test_that("idade codificada vira anos", {
  expect_equal(
    idade_em_anos(c("030", "105", "210", "311", "401", "499", "500", "512", "999", "000", "", NA, "4")),
    c(0, 0, 0, 0, 1, 99, 100, 112, NA, NA, NA, NA, NA)
  )
})

test_that("regras podem ser trocadas", {
  regras <- regras_sim()
  regras$aplica[regras$campo == "IDADEMAE"] <- "todos"
  expect_equal(completude(obitos, campos = "IDADEMAE", regras = regras)$n_aplicavel, 8)
  regras$aplica[1] <- "outra"
  expect_error(completude(obitos, regras = regras), "aplica")
})

test_that("entradas erradas param com mensagem clara", {
  expect_error(completude(list()), "data.frame")
  expect_error(completude(obitos[0, ]), "linhas")
  expect_error(completude(obitos, por = "ano"), "ano")
  expect_error(completude(obitos, campos = "XYZ"), "regra")
  expect_error(completude(obitos["IDADEMAE"]), "TIPOBITO")
  expect_error(completude(transform(obitos, SEXO = "Feminino")), "process_sim")
})

test_that("escala respeita os limites das faixas", {
  expect_equal(
    as.character(classificar_completude(c(0, 4.99, 5, 9.99, 10, 19.99, 20, 49.99, 50, 100, NA))),
    c("excelente", "excelente", "bom", "bom", "regular", "regular", "ruim", "ruim", "muito ruim", "muito ruim", NA)
  )
  expect_error(classificar_completude(101))
  expect_error(classificar_completude("5"))
})

test_that("causas mal definidas excluem R95", {
  x <- causas_mal_definidas(obitos)
  expect_equal(x$n_obitos, 7)
  expect_equal(x$n_sem_causa, 1)
  expect_equal(x$n_mal_definida, 2)
  expect_equal(x$mal_definidas, 100 * 2 / 7)
  expect_error(causas_mal_definidas(data.frame(CAUSABAS = c("4109", "R99"))), "CID-9")
})

test_that("ano do óbito", {
  expect_equal(ano_obito(c("01022020", "31021999", "2020", "", NA)), c(2020L, NA, NA, NA, NA))
})

test_that("contas do exemplo são coerentes", {
  x <- completude(sim_exemplo)
  expect_setequal(x$campo, intersect(regras_sim()$campo, names(sim_exemplo)))
  expect_true(all(x$n_vazio + x$n_ignorado + x$n_invalido <= x$n_aplicavel))
})

test_that("relatório é gerado", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available("1.14"))
  arquivo <- tempfile(fileext = ".html")
  sim_exemplo$ano <- ano_obito(sim_exemplo$DTOBITO)
  relatorio_qualidade(sim_exemplo, arquivo, por = "ano")
  html <- paste(readLines(arquivo, encoding = "UTF-8"), collapse = "\n")
  expect_match(html, "Causas mal definidas")
  expect_match(html, "2023")
})
