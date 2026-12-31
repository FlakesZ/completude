# Gera sinasc_exemplo. Tudo aqui é sorteado: nenhum registro vem do DATASUS.
set.seed(2027)
n <- 1000
sorteia <- function(x, p = NULL) sample(x, n, replace = TRUE, prob = p)
falta <- function(x, p) ifelse(runif(n) < p, NA, x)

parto <- sorteia(c("1", "2", "9"), c(.43, .565, .005))
semanas <- pmin(pmax(round(rnorm(n, 38.6, 2)), 22), 43)
consultas <- pmin(rpois(n, 8), 20)
nivel <- sorteia(c("0", "1", "2", "3", "4", "5", "9"), c(.01, .05, .2, .5, .06, .16, .02))
anomalia <- sorteia(c("1", "2", "9"), c(.02, .95, .03))
cesarea <- ifelse(parto == "2", sorteia(c("1", "2", "9"), c(.5, .45, .05)), "3")
# Algumas contradições de propósito, para os exemplos de inconsistencias()
troca <- runif(n) < 0.01
cesarea[troca] <- ifelse(parto[troca] == "1", "2", "3")
faixa <- as.character(findInterval(semanas, c(22, 28, 32, 37, 42)) + 1)
faixa[runif(n) < 0.005] <- "4"

sinasc_exemplo <- data.frame(
  DTNASC = format(as.Date("2022-01-01") + sample(0:729, n, TRUE), "%d%m%Y"),
  LOCNASC = sorteia(c("1", "2", "3", "4", "5"), c(.975, .01, .01, .004, .001)),
  CODMUNNASC = sorteia(c("310620", "313670", "317020"), c(.7, .15, .15)),
  CODMUNRES = sorteia(c("310620", "313670", "317020", "310000"), c(.6, .2, .195, .005)),
  SEXO = sorteia(c("1", "2", "0"), c(.51, .488, .002)),
  RACACOR = falta(sorteia(c("1", "2", "3", "4", "5"), c(.4, .08, .01, .5, .01)), .03),
  PESO = falta(sprintf("%04d", as.integer(rnorm(n, 3150, 480))), .002),
  APGAR1 = falta(sprintf("%02d", sorteia(4:10)), .02),
  APGAR5 = falta(sprintf("%02d", sorteia(7:10)), .02),
  IDANOMAL = falta(anomalia, .03),
  CODANOMAL = ifelse(anomalia == "1", falta(sorteia(c("Q699", "Q668", "Q909")), .1), NA),
  IDADEMAE = as.character(sample(14:45, n, TRUE)),
  ESTCIVMAE = falta(sorteia(c("1", "2", "3", "4", "5", "9"), c(.42, .33, .002, .02, .22, .008)), .01),
  ESCMAE2010 = falta(nivel, .02),
  SERIESCMAE = ifelse(nivel %in% c("1", "2", "3"), falta(sorteia(as.character(1:8)), .3), NA),
  GRAVIDEZ = sorteia(c("1", "2", "3", "9"), c(.975, .022, .001, .002)),
  GESTACAO = faixa,
  SEMAGESTAC = falta(as.character(semanas), .02),
  CONSULTAS = as.character(findInterval(consultas, c(1, 4, 7)) + 1),
  CONSPRENAT = falta(sprintf("%02d", as.integer(consultas)), .02),
  MESPRENAT = ifelse(consultas > 0, falta(sorteia(c("01", "02", "03", "04", "05", "99")), .04), NA),
  TPAPRESENT = falta(sorteia(c("1", "2", "3", "9"), c(.955, .035, .002, .008)), .01),
  STTRABPART = falta(sorteia(c("1", "2", "9"), c(.25, .74, .01)), .02),
  PARTO = parto,
  STCESPARTO = cesarea,
  TPNASCASSI = falta(sorteia(c("1", "2", "3", "4", "9"), c(.88, .11, .002, .005, .003)), .01)
)
save(sinasc_exemplo, file = "data/sinasc_exemplo.rda", compress = "xz", version = 2)
