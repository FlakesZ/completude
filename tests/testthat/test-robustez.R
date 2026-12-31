test_that("município ignorado em coluna numérica é reconhecido", {
  # as.character(500000) dá "5e+05"
  x <- completude(data.frame(CODMUNRES = c(500000, 310000, 500270, NA)))
  expect_equal(c(x$n_vazio, x$n_ignorado), c(1, 2))
  expect_equal(limpar(c(500000, 9, 0, NA)), c("500000", "9", "0", NA))
  expect_equal(limpar(500000L), "500000")
})

test_that("dados numéricos, em fator ou em minúsculas dão o mesmo resultado", {
  esperado <- completude(sim_exemplo)
  numerico <- sim_exemplo
  numerico[] <- lapply(numerico, function(x) {
    if (all(grepl("^[0-9]+$", x[!is.na(x)]))) as.numeric(x) else x
  })
  expect_type(numerico$IDADE, "double")
  expect_equal(completude(numerico), esperado)
  expect_equal(completude(as.data.frame(lapply(sim_exemplo, factor))), esperado)
  minusculo <- stats::setNames(sim_exemplo, tolower(names(sim_exemplo)))
  expect_equal(completude(minusculo), esperado)
  expect_equal(causas_mal_definidas(minusculo), causas_mal_definidas(sim_exemplo))
})

test_that("idade numérica recupera os zeros à esquerda", {
  expect_equal(idade_em_anos(c(30, 5, 430, 502, 0, 9, 999, NA)), c(0, 0, 30, 102, NA, NA, NA, NA))
  x <- completude(data.frame(TIPOBITO = 2, IDADE = c(0, 9, 30, 430)), campos = "IDADE")
  expect_equal(x$n_ignorado, 2)
})

test_that("ano aceita número sem zero à esquerda e Date", {
  expect_equal(ano_obito(c(1022020, 10022020, NA)), c(2020L, 2020L, NA))
  expect_equal(ano_obito("1022020"), 2020L)
  expect_equal(ano_obito(as.Date("2021-05-01")), 2021L)
  expect_equal(ano_obito(factor(c("01022020", "05062021"))), c(2020L, 2021L))
})

test_that("grupo vazio não se mistura com o texto NA", {
  x <- completude(data.frame(SEXO = c("1", "9", "1"), g = c("NA", NA, "b")), por = "g")
  expect_equal(x$n_aplicavel, c(1, 1, 1))
  expect_equal(x$n_ignorado[is.na(x$g)], 1)
})

test_that("grupos com mais de uma coluna batem com split()", {
  sim_exemplo$ano <- ano_obito(sim_exemplo$DTOBITO)
  sim_exemplo$LOCOCOR[1:20] <- NA
  x <- completude(sim_exemplo, por = c("ano", "LOCOCOR"), campos = "RACACOR")
  chave <- paste(sim_exemplo$ano, sim_exemplo$LOCOCOR)
  expect_equal(x$n_aplicavel, as.vector(table(chave)[paste(x$ano, x$LOCOCOR)]))
  expect_equal(x$n_vazio, as.vector(tapply(is.na(sim_exemplo$RACACOR), chave, sum)[paste(x$ano, x$LOCOCOR)]))
})

test_that("regras lidas de CSV funcionam", {
  arquivo <- tempfile(fileext = ".csv")
  write.csv(regras_sim(), arquivo, row.names = FALSE)
  regras <- read.csv(arquivo, na.strings = "")
  expect_equal(completude(sim_exemplo, regras = regras), completude(sim_exemplo))
})

test_that("campo repetido conta uma vez; vazio e nome reservado dão erro claro", {
  expect_equal(nrow(completude(sim_exemplo, campos = c("SEXO", "SEXO"))), 1)
  expect_error(completude(sim_exemplo, campos = character()), "vazio")
  sim_exemplo$campo <- "a"
  expect_error(completude(sim_exemplo, por = "campo"), "nome da coluna")
})

test_that("relatório com muitos grupos põe os grupos nas linhas", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available("1.14"))
  arquivo <- tempfile(fileext = ".html")
  sim_exemplo$g <- rep(sprintf("grupo%02d", 1:20), length.out = 1000)
  relatorio_qualidade(sim_exemplo, arquivo, por = "g")
  html <- paste(readLines(arquivo, encoding = "UTF-8"), collapse = "\n")
  expect_match(html, "<td[^>]*>grupo20</td>")
  expect_match(html, "<th[^>]*>RACACOR</th>")
})
