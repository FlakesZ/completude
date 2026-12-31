# completude 0.3.0

## Novidades

* `regras_sinan_tb()`: regras para as notificações de tuberculose do SINAN. Use
  em `completude(dados, regras = regras_sinan_tb())` e em
  `relatorio_qualidade()`.
* `inconsistencias(dados, sistema = "SINAN-TB")`: 12 contradições, quase todas do
  dicionário oficial.
* `QTDFILVIVO` e `QTDFILMORT` entram no SIM e no SINASC.
* `sinan_tb_exemplo`: notificações fictícias.
* A faixa de 10 a 49 anos de `TPMORTEOCO` passa a ter origem `portaria`
  (Portaria 1.119/2008 do Ministério da Saúde). Os números não mudam.

## Correções

* Um ponto sozinho, que o SINAN usa em alguns campos, conta como vazio.
* Datas como `2022-01-31`, que o read.dbc devolve no SINAN, são aceitas.
* Tabela de regras com poucos campos do SINASC era tomada como do SIM.

# completude 0.2.0

## Novidades

* `regras_sinasc()`: regras para o SINASC. Use em
  `completude(dados, regras = regras_sinasc())` e em `relatorio_qualidade()`.
* `inconsistencias()`, `registros_inconsistentes()` e `regras_inconsistencia()`:
  contradições entre campos, no SIM e no SINASC.
* `grafico_completude()`: barras por campo ou mapa de calor por grupo, para ver
  a evolução por ano.
* `sinasc_exemplo`: nascidos vivos fictícios.
* Nomes de coluna em minúsculas são aceitos.
* `ano_obito()` aceita `Date` e números sem o zero à esquerda.
* O relatório tem uma parte de contradições. Com mais de 10 grupos, eles passam
  para as linhas da tabela.
* Cerca de três vezes mais rápido em arquivos grandes.

## Correções

* Em coluna numérica, o município ignorado `500000` não era reconhecido, porque
  o R o escreve como `5e+05`.
* Em coluna numérica, idades de menos de 1 hora (`030`) e a idade `000` perdiam
  os zeros. A primeira deixava de contar como menor de 1 ano e a segunda, como
  ignorada.
* Grupo vazio (`NA`) era somado ao grupo de nome `"NA"`.
* Regras lidas de um CSV marcavam todos os códigos como inválidos em campos sem
  lista de códigos.
* `por` com uma coluna chamada `campo`, ou outro nome usado no resultado, dava
  colunas repetidas. Agora dá erro.
* A regra do município ignorado não aparecia em `regras_sim()`. Agora aparece,
  como `UF0000`, e pode ser mudada.
  Tabelas de regras salvas da versão 0.1.0 precisam dessa mudança.
* Em `regras_sim()`, quatro campos com códigos de ignorado definidos por nós
  passaram a ter origem `pacote`.
* Em `sim_exemplo`, menores de 5 anos não têm mais ocupação.

# completude 0.1.0

* Primeira versão, só com o SIM.
