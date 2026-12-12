# Montagem das edições. Os números vêm do quadro; a síntese e os
# acontecimentos do mês vêm de edicoes/AAAA-MM-leitura.md, escrito à mão.

MESES_LONGOS <- c("janeiro", "fevereiro", "março", "abril", "maio", "junho", "julho", "agosto",
                  "setembro", "outubro", "novembro", "dezembro")

# Lê as seções "## Síntese" e "## No mês" do arquivo de leitura.
ler_leitura <- function(caminho) {
  vazio <- list(sintese = "*Síntese ainda não escrita.*", no_mes = "*Acontecimentos ainda não registrados.*")
  if (!file.exists(caminho)) return(vazio)
  txt <- readLines(caminho, encoding = "UTF-8", warn = FALSE)
  secao <- function(titulo) {
    ini <- grep(paste0("^##\\s*", titulo), txt)
    if (!length(ini)) return(NULL)
    fim <- grep("^##\\s", txt)
    fim <- c(fim[fim > ini[1]], length(txt) + 1)[1]
    trimws(paste(txt[(ini[1] + 1):(fim - 1)], collapse = "\n"))
  }
  list(sintese = secao("Síntese") %||% vazio$sintese, no_mes = secao("No mês") %||% vazio$no_mes)
}

`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a

escrever_edicao <- function(mes, quadro, leitura, corte, pasta = "edicoes", cartao = NULL) {
  d <- as.Date(paste0(mes, "-01"))
  titulo <- sprintf("Caderno de Conjuntura: %s de %s", MESES_LONGOS[as.integer(format(d, "%m"))], format(d, "%Y"))
  tabela <- paste(c("| Tema | Indicador | Leitura |", "|---|---|---|",
                    sprintf("| %s | %s | %s |", quadro$tema, quadro$indicador, quadro$leitura)), collapse = "\n")
  # o cartão, quando existe, abre a página
  imagem <- if (!is.null(cartao)) sprintf("![Cartão da edição](%s)\n\n", cartao) else ""
  md <- sprintf("# %s

%s%s

## Indicadores

%s

*Dados disponíveis até %s.*

## No mês

%s

---

Fontes: IBGE (IPCA e PNAD Contínua), FGV IBRE (IIE-Br) e Banco Central (Focus, Selic e PTAX). Os dados de inflação, incerteza e mercado de trabalho vêm dos monitores [de inflação](https://github.com/alexandrepsaldanha/monitor-inflacao), [de incerteza econômica](https://github.com/alexandrepsaldanha/monitor-incerteza-economica) e [do mercado de trabalho](https://github.com/alexandrepsaldanha/monitor-mercado-trabalho); câmbio, Selic e expectativas anuais, das APIs do Banco Central.
", titulo, imagem, leitura$sintese, tabela, format(corte, "%d/%m/%Y"), leitura$no_mes)
  writeLines(md, file.path(pasta, paste0(mes, ".md")), useBytes = TRUE)
}

# Índice das edições, da mais recente para a mais antiga.
escrever_indice <- function(pasta = "edicoes") {
  ed <- sort(sub("\\.md$", "", list.files(pasta, pattern = "^\\d{4}-\\d{2}\\.md$")), decreasing = TRUE)
  nomes <- vapply(ed, function(m) {
    d <- as.Date(paste0(m, "-01"))
    sprintf("- [%s de %s](%s.md)", MESES_LONGOS[as.integer(format(d, "%m"))], format(d, "%Y"), m)
  }, "")
  writeLines(c("# Edições", "", nomes), file.path(pasta, "README.md"), useBytes = TRUE)
  ed
}
