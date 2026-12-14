# Caderno de Conjuntura: coleta câmbio, Selic e Focus no Banco Central, lê os
# monitores e monta a edição do mês.
#
# Uso, a partir da raiz do repositório:
#   Rscript main.R               # coleta e monta a edição do mês corrente
#   Rscript main.R 2026-12       # monta a edição de um mês específico
#   Rscript main.R --sem-coleta  # usa os dados já coletados em dados/
#
# Cada edição com arquivo de leitura ganha também um cartão-imagem em
# edicoes/cartoes/AAAA-MM.png.
#
# A edição do mês corrente é refeita a cada execução. Quando o mês termina, o
# quadro fica congelado em edicoes/quadros/AAAA-MM.csv, para que revisões
# posteriores dos dados não mudem o que a edição registrou.

for (f in c("R/bcb.R", "R/monitores.R", "R/quadro.R", "R/caderno.R", "R/cartao.R")) source(f, encoding = "UTF-8")

ler_bcb <- function(pasta = "dados") {
  ler <- function(n) utils::read.csv(file.path(pasta, paste0(n, ".csv")), stringsAsFactors = FALSE)
  b <- list(cambio = ler("cambio"), selic = ler("selic"), focus_anual = ler("focus_anual"))
  b$cambio$data <- as.Date(b$cambio$data)
  b$selic$data <- as.Date(b$selic$data)
  b$focus_anual$data_pesquisa <- as.Date(b$focus_anual$data_pesquisa)
  b
}

fim_do_mes <- function(mes) {
  d <- as.Date(paste0(mes, "-01"))
  seq(d, by = "1 month", length.out = 2)[2] - 1
}

# Monta (ou reaproveita, se congelado) o quadro de um mês e escreve a edição.
montar_edicao <- function(mes, mon, bcb, hoje = Sys.Date(), pasta = "edicoes") {
  dir.create(file.path(pasta, "quadros"), recursive = TRUE, showWarnings = FALSE)
  corte <- min(hoje, fim_do_mes(mes))
  congelado <- file.path(pasta, "quadros", paste0(mes, ".csv"))
  passado <- fim_do_mes(mes) < hoje
  if (passado && file.exists(congelado)) {
    q <- utils::read.csv(congelado, stringsAsFactors = FALSE, encoding = "UTF-8")
    corte <- as.Date(q$corte[1])
  } else {
    q <- montar_quadro(mon, bcb, corte)
    utils::write.csv(cbind(q, corte = format(corte)), congelado, row.names = FALSE, fileEncoding = "UTF-8")
  }
  q$corte <- NULL
  arq_leitura <- file.path(pasta, paste0(mes, "-leitura.md"))
  leitura <- ler_leitura(arq_leitura)
  # o cartão só sai quando a síntese do mês já foi escrita
  cartao <- NULL
  if (file.exists(arq_leitura) &&
      !is.null(gerar_cartao(mes, q, leitura, corte, file.path(pasta, "cartoes", paste0(mes, ".png"))))) {
    cartao <- file.path("cartoes", paste0(mes, ".png"))
    gerar_cartao(mes, q, leitura, corte, file.path(pasta, "cartoes", paste0(mes, "-quadrado.png")), "quadrado")
  }
  escrever_edicao(mes, q, leitura, corte, pasta, cartao)
  q
}

main <- function(args = commandArgs(trailingOnly = TRUE), hoje = Sys.Date(), base = MONITORES) {
  if (!"--sem-coleta" %in% args) coletar_bcb("dados")
  mes_arg <- grep("^\\d{4}-\\d{2}$", args, value = TRUE)
  atual <- if (length(mes_arg)) mes_arg[1] else format(hoje, "%Y-%m")
  mon <- ler_monitores(base)
  bcb <- ler_bcb("dados")
  # refaz também as edições cujo arquivo de leitura existe (o quadro delas já está congelado)
  leituras <- sub("-leitura\\.md$", "", list.files("edicoes", pattern = "^\\d{4}-\\d{2}-leitura\\.md$"))
  for (m in unique(c(leituras, atual))) montar_edicao(m, mon, bcb, hoje)
  ed <- escrever_indice("edicoes")
  message("Caderno atualizado: ", length(ed), " edição(ões); mais recente: ", ed[1])
}

if (sys.nframe() == 0) main()
