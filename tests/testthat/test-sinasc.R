# Seis nascimentos com resposta conhecida
nascidos <- data.frame(
  LOCNASC = c("1", "1", "5", "9", "1", NA),
  SEXO = c("1", "2", "0", "1", "2", "1"),
  CODMUNNASC = c("310620", "310000", "310620", "310620", "310620", "310620"),
  APGAR1 = c("08", "9", "99", "10", "11", NA),
  PARTO = c("1", "2", "2", "2", "9", "1"),
  STCESPARTO = c("3", "1", "9", "3", "3", "1"),
  IDANOMAL = c("2", "1", "1", "9", "2", NA),
  CODANOMAL = c("Q699", "Q909", NA, NA, NA, NA),
  ESCMAE2010 = c("0", "1", "2", "3", "5", "9"),
  SERIESCMAE = c(NA, "4", NA, "9", "2", NA),
  CONSULTAS = c("1", "2", "3", "4", "4", "9"),
  CONSPRENAT = c("00", "03", "07", "07", "99", "5"),
  MESPRENAT = c("02", "99", "03", NA, "01", NA),
  GESTACAO = c("1", "2", "5", "5", "6", "9"),
  SEMAGESTAC = c("21", "28", "37", "41", "42", "39")
)
linha <- function(x, campo) x[x$campo == campo, ]

test_that("condições do SINASC definem o denominador", {
  x <- completude(nascidos, regras = regras_sinasc())
  colunas <- c("n_aplicavel", "n_vazio", "n_ignorado", "n_invalido", "n_indefinido")
  confere <- function(campo, valores) {
    expect_equal(unlist(linha(x, campo)[colunas], use.names = FALSE), valores)
  }
  confere("LOCNASC", c(6, 1, 1, 0, 0))
  confere("CODMUNNASC", c(6, 0, 1, 0, 0))
  confere("APGAR1", c(6, 1, 1, 1, 0)) # "9" é nota nove; 11 não existe
  confere("STCESPARTO", c(3, 0, 1, 0, 1))
  confere("CODANOMAL", c(2, 1, 0, 0, 2))
  confere("SERIESCMAE", c(3, 1, 0, 1, 1))
  confere("MESPRENAT", c(4, 1, 1, 0, 1))
})

test_that("contradições do SINASC", {
  x <- inconsistencias(nascidos, sistema = "SINASC")
  confere <- function(regra, valores) {
    expect_equal(unlist(x[x$regra == regra, c("n_avaliado", "n_inconsistente")], use.names = FALSE), valores)
  }
  confere("vaginal_com_cesarea", c(2, 1))
  confere("cesarea_nao_se_aplica", c(2, 1))
  confere("anomalia_nao_marcada", c(2, 1))
  confere("serie_mae_sem_nivel", c(2, 1))
  confere("semanas_fora_da_faixa", c(5, 1)) # 28 semanas na faixa de 22 a 27
  confere("consultas_fora_da_faixa", c(4, 1)) # 7 na faixa de 4 a 6
  confere("mes_sem_prenatal", c(1, 1))
  expect_equal(which(registros_inconsistentes(nascidos, "semanas_fora_da_faixa", "SINASC")), 2)
})

test_that("limites das faixas de semanas e consultas", {
  semanas <- c(21, 22, 27, 28, 31, 32, 36, 37, 41, 42)
  faixa <- c(1, 2, 2, 3, 3, 4, 4, 5, 5, 6)
  consultas <- c(0, 1, 3, 4, 6, 7, 15, 0, 1, 7)
  faixa_consultas <- c(1, 2, 2, 3, 3, 4, 4, 1, 2, 4)
  d <- data.frame(GESTACAO = faixa, SEMAGESTAC = semanas, CONSULTAS = faixa_consultas, CONSPRENAT = consultas)
  x <- inconsistencias(d, sistema = "SINASC", regras = c("semanas_fora_da_faixa", "consultas_fora_da_faixa"))
  expect_equal(x$n_avaliado, c(10, 10))
  expect_equal(x$n_inconsistente, c(0, 0))
})

test_that("tabelas de regras são bem formadas", {
  for (regras in list(regras_sim(), regras_sinasc())) {
    expect_false(anyDuplicated(regras$campo) > 0)
    expect_true(all(regras$origem %in% c("dicionario", "manual", "portaria", "pacote")))
    expect_true(all(regras$aplica %in% names(colunas_da_condicao)))
    # Nenhum código é válido e ignorado ao mesmo tempo
    expect_false(any(mapply(function(a, b) any(separar(a) %in% separar(b)), regras$ignorado, regras$valido)))
  }
  for (sistema in c("SIM", "SINASC")) {
    tabela <- regras_inconsistencia(sistema)
    expect_setequal(tabela$regra, names(testes_inconsistencia[[sistema]]))
    expect_true(all(tabela$origem %in% c("dicionario", "manual", "pacote")))
  }
})

test_that("dados de um sistema com regras do outro param com aviso", {
  expect_error(completude(sinasc_exemplo), "regras_sinasc")
  expect_error(completude(sim_exemplo, regras = regras_sinasc()), "regras_sim")
  expect_error(inconsistencias(sinasc_exemplo), "SINASC")
})

test_that("exemplo do SINASC é coerente e aceita minúsculas", {
  x <- completude(sinasc_exemplo, regras = regras_sinasc())
  expect_setequal(x$campo, intersect(regras_sinasc()$campo, names(sinasc_exemplo)))
  expect_true(all(x$n_vazio + x$n_ignorado + x$n_invalido <= x$n_aplicavel))
  minusculo <- stats::setNames(sinasc_exemplo, tolower(names(sinasc_exemplo)))
  expect_equal(completude(minusculo, regras = regras_sinasc()), x)
})

test_that("relatório do SINASC não tem causas", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available("1.14"))
  arquivo <- tempfile(fileext = ".html")
  relatorio_qualidade(sinasc_exemplo, arquivo, por = "LOCNASC", regras = regras_sinasc())
  html <- paste(readLines(arquivo, encoding = "UTF-8"), collapse = "\n")
  expect_match(html, "preenchimento do SINASC")
  expect_match(html, "Contradições entre campos")
  expect_no_match(html, "Causas mal definidas")
})
