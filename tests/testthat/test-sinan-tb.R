# Oito notificações com resposta conhecida
casos <- data.frame(
  CS_SEXO = c("M", "F", "F", "F", "I", "M", "F", "M"),
  NU_IDADE_N = c("4030", "4006", "4007", "3011", "4040", "4006", NA, "4100"),
  CS_GESTANT = c("6", "6", "9", "6", "5", "2", "5", "6"),
  CS_ESCOL_N = c("9", "10", "03", "10", NA, "10", "1", "10"),
  FORMA = c("1", "2", "3", "1", "2", NA, "1", "2"),
  EXTRAPU1_N = c(".", "1", ".", "10", "4", "2", "", "3"),
  BACILOSC_E = c("1", "4", "3", "4", "1", "1", "2", "2"),
  AGRAVAIDS = c("1", "1", "2", "9", "1", NA, "2", "2"),
  HIV = c("1", "2", "2", "1", "3", "4", "4", NA),
  ANT_RETRO = c("1", "2", NA, "9", NA, "9", NA, "1"),
  CULTURA_ES = c("1", "2", "1", "4", "3", "1", "1", "2"),
  TEST_SENSI = c("5", "1", NA, "7", "6", "8", "2", NA),
  TRATAMENTO = c("1", "6", "6", "4", "1", "6", "2", "5"),
  SITUA_ENCE = c("1", "3", "1", "5", NA, NA, "7", "10"),
  TRANSF = c(NA, NA, "2", "9", "1", NA, NA, "9"),
  DT_NOTIFIC = c("2022-01-10", "2022-01-10", "10012022", "2022-01-10", "2022-01-10", NA, "2022-01-10", "2022-01-10"),
  DT_ENCERRA = c("2022-01-10", "2022-01-09", "2022-02-01", NA, NA, NA, "2022-08-01", "2022-08-01"),
  DT_DIAG = "2022-01-05",
  DT_INIC_TR = c("2022-01-05", "2022-01-04", NA, "2022-01-06", NA, NA, NA, NA),
  NU_CONTATO = c("3", "3", "0", NA, "02", "2", "10", "9"),
  NU_COMU_EX = c("3", "4", "0", "1", "2", NA, "9", "10")
)

test_that("condições do SINAN definem o denominador", {
  x <- completude(casos, regras = regras_sinan_tb())
  colunas <- c("n_aplicavel", "n_vazio", "n_ignorado", "n_invalido", "n_indefinido")
  confere <- function(campo, valores) {
    expect_equal(unlist(x[x$campo == campo, colunas], use.names = FALSE), valores)
  }
  confere("CS_SEXO", c(8, 0, 1, 0, 0))
  confere("CS_GESTANT", c(1, 0, 1, 0, 2)) # 7 anos entra, 6 não; sexo ou idade sem informação
  confere("CS_ESCOL_N", c(4, 1, 1, 1, 1)) # "não se aplica" aos 100 anos é inválido
  confere("EXTRAPU1_N", c(4, 1, 0, 0, 1)) # ponto é vazio
  confere("BACILOSC_E", c(4, 0, 0, 1, 1))
  confere("ANT_RETRO", c(2, 0, 1, 0, 1))
  confere("TEST_SENSI", c(4, 1, 0, 1, 0))
  confere("DT_INIC_TR", c(5, 3, 0, 0, 0))
  confere("TRATAMENTO", c(8, 0, 1, 0, 0))
  confere("DT_ENCERRA", c(6, 1, 0, 0, 0))
  confere("TRANSF", c(1, 0, 1, 0, 0))
})

test_that("contradições do SINAN", {
  x <- inconsistencias(casos, sistema = "SINAN-TB")
  confere <- function(regra, valores) {
    expect_equal(unlist(x[x$regra == regra, c("n_avaliado", "n_inconsistente")], use.names = FALSE), valores)
  }
  expect_equal(nrow(x), 12)
  confere("pulmonar_com_local_extra", c(3, 1))
  confere("extrapulmonar_com_baciloscopia", c(3, 1))
  confere("aids_sem_hiv", c(3, 2))
  confere("antirretroviral_sem_hiv", c(5, 1))
  confere("sensibilidade_sem_cultura", c(4, 1))
  confere("resistente_sem_tbdr", c(2, 1))
  confere("pos_obito_sem_obito", c(2, 1)) # caso sem encerramento não é avaliado
  confere("transferencia_sem_encerramento", c(5, 1))
  confere("encerramento_antes_notificacao", c(5, 1))
  confere("tratamento_antes_diagnostico", c(3, 1))
  confere("contatos_examinados_a_mais", c(6, 2))
  confere("homem_gestante", c(3, 1))
  for (regra in x$regra) {
    expect_equal(sum(registros_inconsistentes(casos, regra, "SINAN-TB")), x$n_inconsistente[x$regra == regra])
  }
})

test_that("tabelas do SINAN são bem formadas", {
  regras <- regras_sinan_tb()
  expect_false(anyDuplicated(regras$campo) > 0)
  expect_true(all(regras$aplica %in% names(colunas_da_condicao)))
  expect_false(any(mapply(function(a, b) any(separar(a) %in% separar(b)), regras$ignorado, regras$valido)))
  expect_setequal(regras_inconsistencia("SINAN-TB")$regra, names(testes_inconsistencia[["SINAN-TB"]]))
  expect_setequal(names(marcas), names(testes_inconsistencia))
})

test_that("sistema trocado dá erro, e tabela de regras curta não", {
  expect_error(completude(sinan_tb_exemplo), "regras_sinan_tb")
  expect_error(completude(sinan_tb_exemplo, regras = regras_sinasc()), "SINAN-TB")
  expect_error(completude(sim_exemplo, regras = regras_sinan_tb()), "regras_sim")
  curta <- regras_sinasc()
  curta <- curta[curta$campo == "SEXO", ]
  expect_equal(completude(sinasc_exemplo, regras = curta)$n_aplicavel, 1000)
})

test_that("exemplo e relatório do SINAN", {
  x <- completude(sinan_tb_exemplo, regras = regras_sinan_tb())
  expect_equal(x$campo, regras_sinan_tb()$campo)
  expect_true(all(x$n_invalido == 0))
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available("1.14"))
  arquivo <- tempfile(fileext = ".html")
  relatorio_qualidade(sinan_tb_exemplo, arquivo, regras = regras_sinan_tb())
  expect_match(paste(readLines(arquivo, encoding = "UTF-8"), collapse = "\n"), "preenchimento do SINAN-TB")
})

test_that("número de filhos: 09 são nove, 99 é ignorado", {
  d <- data.frame(TIPOBITO = "1", IDADE = NA, QTDFILVIVO = c("00", "09", "99", NA), QTDFILMORT = "01")
  x <- completude(d, campos = "QTDFILVIVO")
  expect_equal(c(x$n_aplicavel, x$n_vazio, x$n_ignorado), c(4, 1, 1))
})

test_that("zero é falta de resposta, e 03 é o mesmo que 3", {
  d <- data.frame(
    FORMA = c("1", "1", "2", "0"), EXTRAPU1_N = c("0", "1", "0", "0"), HIV = c("0", "1", "2", "4"),
    TRATAMENTO = "6", SITUA_ENCE = c("03", "0", "1", "3"), DT_ENCERRA = NA,
    NU_IDADE_N = "4030", CS_ESCOL_N = "0"
  )
  x <- completude(d, regras = regras_sinan_tb())
  confere <- function(campo, valores) {
    expect_equal(unlist(x[x$campo == campo, c("n_aplicavel", "n_vazio", "n_ignorado", "n_invalido")], use.names = FALSE), valores)
  }
  confere("FORMA", c(4, 0, 1, 0))
  confere("EXTRAPU1_N", c(1, 0, 1, 0))
  confere("HIV", c(4, 0, 1, 0))
  confere("SITUA_ENCE", c(4, 0, 1, 0))
  confere("DT_ENCERRA", c(3, 3, 0, 0))
  confere("CS_ESCOL_N", c(4, 0, 0, 0)) # sem escolaridade
  k <- suppressMessages(inconsistencias(d, sistema = "SINAN-TB"))
  expect_equal(k$n_inconsistente[k$regra == "pulmonar_com_local_extra"], 1)
  pos <- k[k$regra == "pos_obito_sem_obito", ]
  expect_equal(c(pos$n_avaliado, pos$n_inconsistente), c(3, 1))
})
