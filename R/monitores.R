# Leitura dos dados que os monitores publicam no GitHub. O caderno não coleta
# de novo: usa os CSVs dos repositórios, já conferidos com as divulgações.

MONITORES <- "https://raw.githubusercontent.com/alexandrepsaldanha/%s/main/%s"

ARQUIVOS <- list(
  ipca         = c("monitor-inflacao", "data/ipca_mensal.csv"),
  acumulado    = c("monitor-inflacao", "output/tabelas/acumulado_12m.csv"),
  iie          = c("monitor-incerteza-economica", "data/iie_br.csv"),
  trabalho     = c("monitor-mercado-trabalho", "data/indicadores.csv")
)

# `base` é um padrão com dois %s (repositório e caminho). Nos testes, aponta
# para arquivos locais.
ler_monitores <- function(base = MONITORES) {
  ler <- function(x) utils::read.csv(sprintf(base, x[1], x[2]), stringsAsFactors = FALSE,
                                     encoding = "UTF-8")
  d <- lapply(ARQUIVOS, ler)
  d$ipca$data <- as.Date(d$ipca$data)
  d$acumulado$data <- as.Date(d$acumulado$data)
  d$iie$data <- as.Date(paste0(d$iie$data, "-01"))
  d$trabalho$data <- as.Date(d$trabalho$data)
  d
}
