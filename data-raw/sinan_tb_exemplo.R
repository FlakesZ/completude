# Gera sinan_tb_exemplo. Tudo aqui é sorteado: nenhum registro vem do DATASUS.
set.seed(2028)
n <- 1000
sorteia <- function(x, p = NULL) sample(x, n, replace = TRUE, prob = p)
falta <- function(x, p) ifelse(runif(n) < p, NA, x)
sim_nao <- function(p) falta(sorteia(c("1", "2", "9"), c(p, .93 - p, .07)), .03)

sexo <- sorteia(c("M", "F"), c(.7, .3))
anos <- sample(1:85, n, TRUE)
notificacao <- as.Date("2021-01-01") + sample(0:729, n, TRUE)
diagnostico <- notificacao - sample(0:5, n, TRUE)
entrada <- sorteia(as.character(1:6), c(.8, .06, .08, .01, .04, .01))
forma <- sorteia(c("1", "2", "3"), c(.84, .12, .04))
aids <- sim_nao(.08)
hiv <- ifelse(aids %in% "1", "1", sorteia(c("1", "2", "3", "4"), c(.02, .78, .01, .19)))
cultura <- sorteia(c("1", "2", "3", "4"), c(.35, .15, .03, .47))
sensibilidade <- ifelse(cultura == "1", falta(sorteia(as.character(1:7), c(.02, .01, .01, .02, .6, .04, .3)), .05), NA)
situacao <- falta(sorteia(as.character(1:10), c(.65, .14, .04, .05, .07, .02, .005, .01, .005, .01)), .06)
situacao[sensibilidade %in% c("1", "2", "3")] <- "7"
situacao[entrada == "6"] <- "3"
contatos <- rpois(n, 3)

sinan_tb_exemplo <- data.frame(
  DT_NOTIFIC = as.character(notificacao),
  DT_DIAG = as.character(diagnostico),
  NU_IDADE_N = as.character(4000 + anos),
  CS_SEXO = sexo,
  CS_GESTANT = ifelse(sexo == "M", "6", sorteia(c("5", "6", "9", "2"), c(.75, .13, .1, .02))),
  CS_RACA = falta(sorteia(c("1", "2", "3", "4", "5", "9"), c(.27, .18, .01, .47, .01, .06)), .01),
  CS_ESCOL_N = ifelse(anos < 7, "10", falta(sorteia(as.character(0:9)), .08)),
  TRATAMENTO = entrada,
  POP_LIBER = sim_nao(.1), POP_RUA = sim_nao(.05), POP_SAUDE = sim_nao(.02), POP_IMIG = sim_nao(.01),
  BENEF_GOV = sim_nao(.08),
  FORMA = forma,
  # O SINAN usa um ponto no lugar do vazio neste campo
  EXTRAPU1_N = ifelse(forma == "1", ".", sorteia(as.character(1:10))),
  AGRAVAIDS = aids, AGRAVALCOO = sim_nao(.22), AGRAVDIABE = sim_nao(.08), AGRAVDOENC = sim_nao(.04),
  AGRAVDROGA = sim_nao(.16), AGRAVTABAC = sim_nao(.27), AGRAVOUTRA = sim_nao(.12),
  BACILOSC_E = ifelse(forma == "2", "4", sorteia(c("1", "2", "3"), c(.55, .2, .25))),
  RAIOX_TORA = falta(sorteia(as.character(1:4), c(.67, .07, .02, .24)), .04),
  HIV = hiv,
  ANT_RETRO = ifelse(hiv == "1", falta(sorteia(c("1", "2", "9"), c(.6, .25, .15)), .15), NA),
  HISTOPATOL = falta(sorteia(as.character(1:5), c(.16, .08, .02, .05, .69)), .08),
  CULTURA_ES = cultura,
  TEST_MOLEC = falta(sorteia(as.character(1:5), c(.4, .01, .12, .03, .44)), .04),
  TEST_SENSI = sensibilidade,
  DT_INIC_TR = ifelse(entrada == "6", NA, falta(as.character(diagnostico + sample(0:20, n, TRUE)), .05)),
  NU_CONTATO = falta(as.character(contatos), .08),
  NU_COMU_EX = falta(as.character(pmin(contatos, rpois(n, 2))), .2),
  TRATSUP_AT = falta(sorteia(c("1", "2", "9"), c(.5, .45, .05)), .2),
  SITUA_ENCE = situacao,
  DT_ENCERRA = ifelse(is.na(situacao), NA, falta(as.character(notificacao + sample(20:300, n, TRUE)), .01)),
  TRANSF = ifelse(situacao %in% "5", sorteia(c("1", "2", "3", "9"), c(.2, .65, .1, .05)), NA)
)
# Algumas contradições de propósito, para os exemplos de inconsistencias()
troca <- sample(n, 15)
sinan_tb_exemplo$BACILOSC_E[troca] <- "1"
sinan_tb_exemplo$FORMA[troca] <- "2"
save(sinan_tb_exemplo, file = "data/sinan_tb_exemplo.rda", compress = "xz", version = 2)
