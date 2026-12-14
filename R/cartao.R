# Cartões-imagem da edição, em dois formatos:
# - retrato (1080 x 1350 px), com a seção "No mês", para o WhatsApp e a página da edição;
# - quadrado (1080 x 1080 px), sem "No mês", para o LinkedIn, cujo feed corta
#   imagens mais altas que 1:1 e esconderia o título e o rodapé.
# Os números e as cores vêm do quadro; a síntese e os acontecimentos do mês,
# do arquivo de leitura. A ordem dos blocos é fixa e segue a trilha da
# conjuntura: os indicadores de cima explicam os juros, que fecham a grade.

ORDEM_CARTAO <- c("Inflação", "Expectativas", "Trabalho", "Câmbio", "Incerteza", "Juros")
NOMES_CARTAO <- c(Trabalho = "Mercado de trabalho")
CORES_SINAL <- c(piora = "#dc3c3d", melhora = "#0aac23", neutro = "#8a8a8a")
CAMPOS_CARTAO <- c("valor", "rotulo", "nota", "sinal")
FONTE_CARTAO <- "Liberation Sans"   # instalada no Actions (fonts-liberation)
ASSINATURA <- paste("Alexandre Saldanha · linkedin.com/in/alexandre-saldanha-202a8592 ·",
                    "github.com/alexandrepsaldanha/caderno-conjuntura")

# Itens da seção "No mês": uma linha por item da lista, sem marcação markdown.
itens_no_mes <- function(txt) {
  l <- strsplit(txt, "\n")[[1]]
  ini <- grep("^\\s*[-*]\\s+", l)
  if (!length(ini)) return(character(0))
  fim <- c(ini[-1] - 1, length(l))
  it <- mapply(function(a, b) paste(trimws(l[a:b]), collapse = " "), ini, fim)
  it <- sub("^[-*]\\s+", "", it)
  it <- gsub("\\[([^]]+)\\]\\([^)]+\\)", "\\1", it)   # links: fica só o texto
  trimws(gsub("\\*+", "", it))
}

gerar_cartao <- function(mes, quadro, leitura, corte, arquivo, formato = c("retrato", "quadrado")) {
  formato <- match.arg(formato)
  quadrado <- formato == "quadrado"
  if (!all(CAMPOS_CARTAO %in% names(quadro))) return(invisible(NULL))   # quadro congelado antes do cartão
  if (!requireNamespace("grid", quietly = TRUE)) return(invisible(NULL))
  library(grid)
  b <- quadro[match(ORDEM_CARTAO, quadro$tema), ]
  b <- b[!is.na(b$tema), ]
  b$nome <- ifelse(b$tema %in% names(NOMES_CARTAO), NOMES_CARTAO[b$tema], b$tema)
  b$sinal[!b$sinal %in% names(CORES_SINAL)] <- "neutro"

  d <- as.Date(paste0(mes, "-01"))
  mes_titulo <- sprintf("%s de %s", tools::toTitleCase(MESES_LONGOS[as.integer(format(d, "%m"))]), format(d, "%Y"))
  no_mes <- if (quadrado) character(0) else itens_no_mes(leitura$no_mes)

  TINTA <- "#1f1f1f"; TINTA2 <- "#5c5c5c"; LINHA <- "#e7e7e7"; AZUL <- "#2a78d6"
  quebra <- function(txt, largura) paste(strwrap(txt, largura), collapse = "\n")
  topo <- function(pt) unit(1, "npc") - unit(pt, "pt")
  texto <- function(txt, x, y, tam, cor = TINTA, face = "plain", just = c("left", "top"), lh = 1.15)
    grid.text(txt, x = x, y = y, just = just,
              gp = gpar(fontsize = tam, col = cor, fontface = face, lineheight = lh, fontfamily = FONTE_CARTAO))

  dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(arquivo, width = 1080, height = if (quadrado) 1080 else 1350, res = 108, type = "cairo")
  on.exit(grDevices::dev.off())
  grid.newpage()
  grid.rect(gp = gpar(fill = "#ffffff", col = NA))
  pushViewport(viewport(width = unit(1, "npc") - unit(56, "pt"), height = unit(1, "npc") - unit(48, "pt")))
  L <- convertWidth(unit(1, "npc"), "pt", valueOnly = TRUE)

  texto("Caderno de Conjuntura", 0, topo(0), 28, AZUL, "bold")
  texto(mes_titulo, 0, topo(38), 16, TINTA2, "bold")
  sintese <- strwrap(gsub("\\*+", "", leitura$sintese), 101)
  texto(paste(sintese, collapse = "\n"), 0, topo(68), 14, lh = 1.25)

  # grade 2 x 3, logo abaixo da síntese
  y0 <- 68 + 17.5 * length(sintese) + 37; h <- 134; g <- 12; w <- (L - g) / 2
  for (i in seq_len(nrow(b))) {
    col <- (i - 1) %% 2; lin <- (i - 1) %/% 2
    pushViewport(viewport(x = unit(col * (w + g), "pt"), y = topo(y0 + lin * (h + g)),
                          width = unit(w, "pt"), height = unit(h, "pt"), just = c("left", "top")))
    grid.roundrect(gp = gpar(fill = "#fafafa", col = LINHA, lwd = 1.1), r = unit(8, "pt"))
    grid.rect(x = 0, width = unit(6, "pt"), just = "left", gp = gpar(fill = CORES_SINAL[[b$sinal[i]]], col = NA))
    esq <- unit(20, "pt")
    texto(toupper(b$nome[i]), esq, topo(15), 12.5, TINTA2, "bold")
    texto(b$valor[i], esq, topo(33), 31, TINTA, "bold")
    texto(b$rotulo[i], esq, topo(72), 11.5, TINTA2)
    texto(quebra(b$nota[i], 36), esq, topo(92), 13.5)
    popViewport()
  }

  # legenda discreta, logo abaixo dos indicadores
  linhas_grade <- ceiling(nrow(b) / 2)
  yl <- y0 + linhas_grade * h + (linhas_grade - 1) * g + 10; xl <- 0
  for (k in list(c("piora", "piora"), c("melhora", "melhora"), c("neutro", "neutro"))) {
    grid.rect(x = unit(xl, "pt"), y = topo(yl + 7), width = unit(14, "pt"), height = unit(5, "pt"),
              just = c("left", "center"), gp = gpar(fill = CORES_SINAL[[k[1]]], col = NA))
    texto(k[2], unit(xl + 19, "pt"), topo(yl + 7), 10.5, TINTA2, just = c("left", "center"))
    xl <- xl + 19 + nchar(k[2]) * 5.6 + 16
  }

  if (length(no_mes)) {
    y1 <- yl + 34
    texto("No mês", 0, topo(y1), 15, TINTA, "bold")
    yy <- y1 + 24
    limite <- convertHeight(unit(1, "npc"), "pt", valueOnly = TRUE) - 40
    for (item in no_mes) {
      linhas <- strwrap(item, 97)
      if (yy + 19 * length(linhas) > limite) {
        warning("Cartão de ", mes, ": a seção \"No mês\" não coube inteira; itens finais omitidos.")
        break
      }
      texto("•", 0, topo(yy), 13.5, AZUL, "bold")
      texto(paste(linhas, collapse = "\n"), unit(14, "pt"), topo(yy), 13.5, lh = 1.2)
      yy <- yy + 19 * length(linhas) + 6
    }
  }

  grid.lines(y = unit(30, "pt"), gp = gpar(col = LINHA))
  texto(sprintf("Fontes: IBGE, FGV IBRE e Banco Central. Dados até %s.", format(corte, "%d/%m/%Y")),
        0, unit(14, "pt"), 10.5, TINTA2, just = c("left", "bottom"))
  texto(ASSINATURA, 0, unit(0, "pt"), 10.5, TINTA2, just = c("left", "bottom"))
  popViewport()
  invisible(arquivo)
}
