# Teste de ponta a ponta com respostas simuladas no formato das APIs do Banco
# Central (SGS e Olinda) e com cópias locais dos CSVs dos monitores.

RAIZ <- normalizePath(file.path(getwd(), "..", ".."))
source(file.path(RAIZ, "main.R"), encoding = "UTF-8", chdir = TRUE)

dias <- seq(as.Date("2026-09-01"), as.Date("2026-12-11"), by = "day")
dias <- dias[!format(dias, "%u") %in% c("6", "7")]
SELIC <- ifelse(dias < as.Date("2026-09-18"), 14.00, 13.75)
PTAX <- round(5.40 + seq_along(dias) * 0.004, 4)

# Respostas da API: o SGS devolve data dd/mm/aaaa e valor como texto;
# o Olinda devolve o envelope OData com "value".
bcb_falso <- function(url, ...) {
  if (grepl("sgs\\.1/", url)) return(data.frame(data = format(dias, "%d/%m/%Y"), valor = as.character(PTAX)))
  if (grepl("sgs\\.432/", url)) return(data.frame(data = format(dias, "%d/%m/%Y"), valor = as.character(SELIC)))
  if (grepl("Olinda|olinda", url)) {
    stopifnot(!grepl("\\+", url))   # espaços precisam ir como %20
    return(list(value = data.frame(Data = c("2026-11-30", "2026-11-30", "2026-12-07", "2026-12-07", "2026-12-07"),
                                   DataReferencia = c("2027", "2028", "2026", "2027", "2028"),
                                   Mediana = c(5.19, 4.00, 5.18, 5.32, 4.02))))
  }
  stop("URL inesperada: ", url)
}

# Monitores: cópias locais com a estrutura dos CSVs publicados.
preparar_monitores <- function(dir) {
  for (r in c("monitor-inflacao/data", "monitor-inflacao/output/tabelas", "monitor-incerteza-economica/data",
              "monitor-mercado-trabalho/data")) dir.create(file.path(dir, r), recursive = TRUE)
  meses <- seq(as.Date("2024-01-01"), as.Date("2026-11-01"), by = "month")
  ipca <- c(rep(0.35, length(meses) - 3), 0.82, 0.14, 0.36)
  write.csv(data.frame(data = meses, ipca = ipca), file.path(dir, "monitor-inflacao/data/ipca_mensal.csv"),
            row.names = FALSE)
  ac <- sapply(12:length(meses), function(i) (prod(1 + ipca[(i - 11):i] / 100) - 1) * 100)
  write.csv(data.frame(data = meses[12:length(meses)], acum_12m = ac, meta = 3),
            file.path(dir, "monitor-inflacao/output/tabelas/acumulado_12m.csv"), row.names = FALSE)
  iie <- c(rep(105, length(meses) - 2), 109.0, 119.6)
  iie[5] <- 121   # nível acima do atual em mai/2024
  write.csv(data.frame(data = format(meses, "%Y-%m"), iiebr = iie, midia = iie, expectativa = iie),
            file.path(dir, "monitor-incerteza-economica/data/iie_br.csv"), row.names = FALSE)
  t <- data.frame(indicador = rep(c("desocupacao", "rendimento"), each = 2),
                  data = rep(as.Date(c("2026-09-01", "2026-12-01")), 2),
                  periodo = rep(c("jul-ago-set 2026", "out-nov-dez 2026"), 2),
                  valor = c(5.2, 9.9, 3798, 9999), var_anual = c(-0.4, 0, 3.6, 0),
                  sinal_anual = c("Z", "A", "Z", "A"))
  write.csv(t, file.path(dir, "monitor-mercado-trabalho/data/indicadores.csv"), row.names = FALSE)
  file.path(dir, "%s/%s")
}

test_that("o caderno monta a edição de dezembro com os dados disponíveis até o corte", {
  dir <- tempfile(); dir.create(dir)
  base <- preparar_monitores(dir)
  old <- setwd(dir); on.exit(setwd(old))
  dir.create("edicoes")
  writeLines(c("## Síntese", "", "Texto da síntese.", "", "## No mês", "", "- 9/12: Copom mantém a Selic."),
             "edicoes/2026-12-leitura.md")
  assign("bcb_get", bcb_falso, envir = globalenv())
  main(character(0), hoje = as.Date("2026-12-12"), base = base)

  q <- read.csv("edicoes/quadros/2026-12.csv", stringsAsFactors = FALSE)
  expect_equal(q$tema, c("Inflação", "Expectativas", "Juros", "Câmbio", "Incerteza", "Trabalho"))
  expect_match(q$indicador[1], "IPCA de nov/26: 0,36%")
  expect_match(q$indicador[2], "2027: 5,32%; 2028: 4,02%")        # dezembro: os dois anos seguintes
  expect_match(q$leitura[2], "2027 acima do teto; 2028 acima da meta")
  expect_match(q$indicador[3], "Selic: 13,75%")
  expect_match(q$leitura[3], "Mantida desde 18/09/26 \\(corte de 0,25 p.p.\\)")
  expect_match(q$indicador[4], format(tail(dias, 1), "%d/%m"))
  expect_match(q$indicador[5], "IIE-Br de dez/26|IIE-Br de nov/26")
  expect_match(q$leitura[5], "Maior nível desde mai/24")
  expect_match(q$indicador[6], "jul-ago-set 2026")                 # o trimestre de dezembro ainda não saiu
  expect_match(q$leitura[6], "\\(significativa\\); renda significativa")

  md <- readLines("edicoes/2026-12.md", encoding = "UTF-8")
  expect_true(any(grepl("Caderno de Conjuntura: dezembro de 2026", md)))
  expect_true(any(grepl("Texto da síntese.", md)))
  expect_true(any(grepl("Copom mantém", md)))
  expect_false(any(grepl("\\bNA\\b", md)))
  expect_true(file.exists("edicoes/README.md"))
})

test_that("uma edição passada fica congelada", {
  dir <- tempfile(); dir.create(dir)
  base <- preparar_monitores(dir)
  old <- setwd(dir); on.exit(setwd(old))
  assign("bcb_get", bcb_falso, envir = globalenv())
  main("2026-11", hoje = as.Date("2026-12-12"), base = base)
  antes <- read.csv("edicoes/quadros/2026-11.csv", stringsAsFactors = FALSE)
  expect_match(antes$indicador[1], "IPCA de out/26")                # o IPCA de novembro saiu em dezembro
  # dados novos não mudam a edição já encerrada
  write.csv(data.frame(data = "2026-12-11", valor = 99), "dados/cambio.csv", row.names = FALSE)
  main(c("--sem-coleta", "2026-11"), hoje = as.Date("2026-12-12"), base = base)
  depois <- read.csv("edicoes/quadros/2026-11.csv", stringsAsFactors = FALSE)
  expect_identical(antes, depois)
})
