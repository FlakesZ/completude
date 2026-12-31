# completude

Mede a qualidade do preenchimento dos microdados do Sistema de Informações sobre Mortalidade (SIM).

*R package that measures how completely fields are filled in Brazilian mortality microdata (SIM), counting only the deaths each field applies to.*

## Por que um pacote para isso

Contar `NA` dá a resposta errada em dois casos:

- **Ignorado não é vazio.** Escolaridade "9" está preenchida, mas não informa nada.
- **Nem todo campo vale para todo óbito.** Idade da mãe só é preenchida em óbitos fetais ou de menores de 1 ano. Contar os demais como falta faz o campo parecer quase vazio.

O `completude` traz essas regras prontas, em uma tabela que você pode ver e mudar.

## Instalar

```r
# install.packages("remotes")
remotes::install_github("FlakesZ/completude")
```

## Usar

O pacote não baixa dados. Traga os seus, com os códigos originais do DATASUS, por exemplo com o [microdatasus](https://github.com/rfsaldanha/microdatasus) e **sem** passar por `process_sim()`:

```r
library(completude)

sim <- microdatasus::fetch_datasus(
  year_start = 2022, year_end = 2022, uf = "MG", information_system = "SIM-DO"
)

completude(sim)
completude(sim, por = "CODMUNRES", campos = c("RACACOR", "ESC2010"))
causas_mal_definidas(sim)
relatorio_qualidade(sim, "qualidade_mg_2022.html")
```

Com os dados fictícios que vêm no pacote:

```r
completude(sim_exemplo, campos = c("RACACOR", "ESC2010", "IDADEMAE"))
```

```
     campo n_aplicavel n_vazio n_ignorado n_invalido n_indefinido incompletude    classe
1  RACACOR        1000      37          0          0            0          3.7 excelente
2  ESC2010         965      88        148          0            0         24.5      ruim
3 IDADEMAE          64      12          0          0           16         18.8   regular
```

## O que as funções fazem

| Função | O que faz |
|---|---|
| `completude()` | Incompletude por campo e grupo |
| `classificar_completude()` | Escala de Romero e Cunha, de excelente a muito ruim |
| `causas_mal_definidas()` | Porcentagem de códigos R da CID-10, exceto R95 |
| `relatorio_qualidade()` | Relatório em HTML |
| `regras_sim()` | A tabela de regras |
| `ano_obito()` | Ano a partir da data do SIM |

## Limites

- Só SIM, e só CID-10 (óbitos a partir de 1996).
- Mede falta de informação, não erro. Um campo preenchido pode estar errado.
- Causas mal definidas são só uma parte dos códigos *garbage*.
- Algumas regras são definição do pacote, porque o dicionário oficial não as traz. A coluna `origem` de `regras_sim()` mostra quais.
- Filhos vivos e mortos (`QTDFILVIVO`, `QTDFILMORT`) ficaram de fora: não está claro se "9" quer dizer nove ou ignorado.

## Licença

[MIT](LICENSE.md)
