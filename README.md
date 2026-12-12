# Caderno de Conjuntura

Leitura mensal da conjuntura brasileira a partir de dados públicos: inflação, expectativas, juros, câmbio, incerteza e mercado de trabalho, reunidos numa página por mês.

📄 **[Edições](edicoes/README.md)**

## Como cada edição é feita

Cada edição tem três partes:

1. **Síntese:** a leitura do mês em uma ou duas frases.
2. **Quadro de indicadores:** o último dado de cada tema disponível no mês, com a leitura de cada um (acima ou abaixo da meta, variação significativa ou não).
3. **No mês:** os acontecimentos que ajudam a interpretar os números.

O quadro é montado automaticamente. A síntese e os acontecimentos são escritos à mão em `edicoes/AAAA-MM-leitura.md`.

## Fontes

| Tema | Indicador | Origem |
|---|---|---|
| Inflação | IPCA mensal e acumulado em 12 meses | [monitor de inflação](https://github.com/alexandrepsaldanha/monitor-inflacao) (IBGE) |
| Expectativas | Mediana do Focus para o IPCA anual | API Olinda do Banco Central |
| Juros | Meta da Selic (série 432 do SGS) | API do SGS, Banco Central |
| Câmbio | PTAX de venda (série 1 do SGS) | API do SGS, Banco Central |
| Incerteza | IIE-Br | [monitor de incerteza econômica](https://github.com/alexandrepsaldanha/monitor-incerteza-economica) (FGV IBRE) |
| Trabalho | Desocupação e rendimento real, com significância | [monitor do mercado de trabalho](https://github.com/alexandrepsaldanha/monitor-mercado-trabalho) (IBGE) |

Inflação, incerteza e mercado de trabalho vêm dos CSVs que os monitores publicam, já conferidos com as divulgações oficiais. Câmbio, Selic e expectativas anuais são coletados aqui.

## Cada edição usa só o que estava publicado

O quadro respeita o calendário de divulgação: o IPCA e a PNAD Contínua de um mês só entram na edição do mês seguinte, e o IIE-Br, na do próprio mês. Quando o mês termina, o quadro fica registrado em `edicoes/quadros/AAAA-MM.csv` e não muda mais, mesmo que os dados sejam revisados depois. Assim cada edição mostra o que se sabia naquele momento.

## Atualização automática

Um workflow do GitHub Actions ([`atualizar.yml`](.github/workflows/atualizar.yml)) roda nos dias úteis: executa os testes, coleta câmbio, Selic e Focus, lê os monitores e refaz a edição do mês corrente.

## Estrutura

```
├── R/
│   ├── bcb.R         # SGS (câmbio e Selic) e Focus anual
│   ├── monitores.R   # leitura dos CSVs dos monitores
│   ├── quadro.R      # quadro de indicadores
│   └── caderno.R     # montagem da edição
├── main.R
├── tests/testthat/   # teste de ponta a ponta com respostas simuladas das APIs
├── dados/            # câmbio, Selic e Focus coletados
└── edicoes/          # edições, leituras e quadros congelados
```

## Como reproduzir

```r
install.packages(c("httr", "jsonlite", "testthat"))
```

```bash
Rscript main.R               # coleta e monta a edição do mês corrente
Rscript main.R 2026-12       # monta a edição de um mês específico
Rscript main.R --sem-coleta  # usa os dados já coletados
```

## Autor

**Alexandre Saldanha**, economista e mestrando em População, Território e Estatísticas Públicas (ENCE/IBGE). [LinkedIn](https://www.linkedin.com/in/alexandre-saldanha-202a8592/) · [Lattes](http://lattes.cnpq.br/5148309722351266)

Código sob licença [MIT](LICENSE). Dados: IBGE, FGV IBRE e Banco Central.
