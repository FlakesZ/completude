# completude

Mede a qualidade do preenchimento dos microdados do Sistema de Informações sobre Mortalidade (SIM) e do Sistema de Informações sobre Nascidos Vivos (SINASC).

*R package that measures how completely fields are filled in Brazilian mortality (SIM) and live birth (SINASC) microdata, counting only the records each field applies to.*

## Por que um pacote para isso

Contar `NA` dá a resposta errada em dois casos:

- **Ignorado não é vazio.** Escolaridade "9" está preenchida, mas não informa nada.
- **Nem todo campo vale para todo registro.** Idade da mãe só é preenchida em óbitos fetais ou de menores de 1 ano. Contar os demais como falta faz o campo parecer quase vazio.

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
inconsistencias(sim)
relatorio_qualidade(sim, "qualidade_mg_2022.html")
```

Para nascidos vivos, troque as regras:

```r
completude(sinasc, regras = regras_sinasc())
inconsistencias(sinasc, sistema = "SINASC")
relatorio_qualidade(sinasc, "nascidos.html", regras = regras_sinasc())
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

Evolução por ano, em um mapa de calor:

```r
sim$ano <- ano_obito(sim$DTOBITO)
grafico_completude(completude(sim, por = "ano"))
```

Contradições entre campos, e quais são os registros:

```r
inconsistencias(sinasc_exemplo, sistema = "SINASC", regras = "vaginal_com_cesarea")
```

```
                regra                             descricao n_avaliado n_inconsistente porcentagem
1 vaginal_com_cesarea Parto vaginal com resposta sobre cesárea        431               4   0.9280742
```

```r
x <- registros_inconsistentes(sinasc_exemplo, "vaginal_com_cesarea", "SINASC")
sinasc_exemplo[x, ]
```

## O que as funções fazem

| Função | O que faz |
|---|---|
| `completude()` | Incompletude por campo e grupo |
| `classificar_completude()` | Escala de Romero e Cunha, de excelente a muito ruim |
| `causas_mal_definidas()` | Porcentagem de códigos R da CID-10, exceto R95 |
| `relatorio_qualidade()` | Relatório em HTML |
| `inconsistencias()` | Contradições entre campos, por regra e grupo |
| `registros_inconsistentes()` | Quais registros têm a contradição |
| `grafico_completude()` | Barras por campo ou mapa de calor por grupo |
| `regras_sim()`, `regras_sinasc()` | As tabelas de regras |
| `regras_inconsistencia()` | As contradições procuradas e a fonte de cada uma |
| `ano_obito()` | Ano a partir da data do óbito ou do nascimento |

## Limites

- Só SIM e SINASC. No SIM, só CID-10 (óbitos a partir de 1996).
- As contradições são só as que têm regra escrita ou são evidentes. Um campo preenchido e sem contradição ainda pode estar errado.
- Campos criados depois, como `ESC2010`, aparecem vazios nos anos em que não existiam.
- Causas mal definidas são só uma parte dos códigos *garbage*.
- Algumas regras são definição do pacote, porque o dicionário oficial não as traz. A coluna `origem` das tabelas de regras mostra quais.
- Filhos vivos e mortos (`QTDFILVIVO`, `QTDFILMORT`) ficaram de fora: no SIM não está claro se "9" quer dizer nove ou ignorado, e no SINASC os documentos não dão código de ignorado.

## Licença

[MIT](LICENSE.md)
