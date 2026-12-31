# Gera sim_exemplo. Tudo aqui é sorteado: nenhum registro vem do DATASUS.
set.seed(2026)
n <- 1000
sorteia <- function(x, p = NULL) sample(x, n, replace = TRUE, prob = p)
falta <- function(x, p) ifelse(runif(n) < p, NA, x)

fetal <- runif(n) < 0.03
menor1 <- !fetal & runif(n) < 0.05
anos <- pmin(pmax(round(rnorm(n, 68, 19)), 1), 108)
idade <- ifelse(anos >= 100, sprintf("5%02d", anos - 100), sprintf("4%02d", anos))
idade[menor1] <- sample(c("105", "203", "215", "301", "306"), sum(menor1), TRUE)
idade[!fetal & runif(n) < 0.01] <- "999"
idade[fetal] <- NA
sexo <- sorteia(c("1", "2", "0"), c(.55, .445, .005))
externa <- !fetal & !menor1 & runif(n) < 0.10
causa <- sorteia(c("I219", "I64", "J189", "C349", "E149", "R99", "R54", "I10", "A419"))
causa[externa] <- sample(c("X954", "V892", "W190", "X700"), sum(externa), TRUE)
causa[fetal | menor1] <- sample(c("P209", "P369", "Q249", "R95"), sum(fetal | menor1), TRUE)
bebe <- fetal | menor1
sim_exemplo <- data.frame(
  TIPOBITO = ifelse(fetal, "1", "2"),
  DTOBITO = format(as.Date("2022-01-01") + sample(0:729, n, TRUE), "%d%m%Y"),
  IDADE = idade,
  SEXO = sexo,
  RACACOR = falta(sorteia(c("1", "2", "3", "4", "5"), c(.45, .1, .01, .43, .01)), .03),
  ESTCIV = falta(sorteia(c("1", "2", "3", "4", "5", "9"), c(.25, .32, .25, .07, .05, .06)), .04),
  ESC2010 = falta(sorteia(c("0", "1", "2", "3", "4", "5", "9"), c(.15, .3, .15, .15, .02, .05, .18)), .08),
  OCUP = falta(sorteia(c("999992", "999993", "622020", "715210", "512105")), .15),
  CODMUNRES = sorteia(c("310620", "313670", "317020", "310000"), c(.6, .2, .195, .005)),
  CODMUNOCOR = sorteia(c("310620", "313670", "317020"), c(.7, .15, .15)),
  LOCOCOR = sorteia(c("1", "2", "3", "4", "5", "9"), c(.68, .05, .2, .04, .025, .005)),
  CAUSABAS = causa,
  ASSISTMED = falta(sorteia(c("1", "2", "9"), c(.8, .1, .1)), .3),
  NECROPSIA = falta(sorteia(c("1", "2", "9"), c(.15, .75, .1)), .3),
  IDADEMAE = ifelse(bebe, falta(as.character(sample(15:44, n, TRUE)), .15), NA),
  ESCMAE2010 = ifelse(bebe, falta(sorteia(c("1", "2", "3", "5", "9"), c(.1, .3, .4, .1, .1)), .15), NA),
  GRAVIDEZ = ifelse(bebe, falta(sorteia(c("1", "2", "9"), c(.9, .07, .03)), .1), NA),
  SEMAGESTAC = ifelse(bebe, falta(as.character(sample(22:41, n, TRUE)), .15), NA),
  PARTO = ifelse(bebe, falta(sorteia(c("1", "2", "9"), c(.5, .47, .03)), .1), NA),
  PESO = ifelse(bebe, falta(as.character(sample(500:4000, n, TRUE)), .12), NA),
  CIRCOBITO = ifelse(externa, falta(sorteia(c("1", "2", "3", "4", "9"), c(.5, .15, .3, .02, .03)), .05), NA),
  ACIDTRAB = ifelse(externa, falta(sorteia(c("1", "2", "9"), c(.05, .45, .5)), .4), NA),
  FONTE = ifelse(externa, falta(sorteia(c("1", "2", "3", "4", "9")), .4), NA)
)
mulher <- sexo == "2" & !bebe & anos >= 10 & anos <= 49
sim_exemplo$TPMORTEOCO <- ifelse(mulher, falta(sorteia(c("8", "4", "9"), c(.85, .05, .1)), .2), NA)
sim_exemplo$OCUP[bebe | anos < 5] <- NA # ocupação só a partir dos 5 anos
save(sim_exemplo, file = "data/sim_exemplo.rda", compress = "xz", version = 2)
