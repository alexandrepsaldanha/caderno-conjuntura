# Coleta no Banco Central: câmbio e Selic (SGS) e expectativas anuais (Focus).
#
# SGS, o Sistema Gerenciador de Séries Temporais do BCB:
#   série 1   - taxa de câmbio, dólar americano, PTAX de venda (R$/US$, diária)
#   série 432 - meta da taxa Selic definida pelo Copom (% a.a., diária)
# Focus: mediana das expectativas anuais do IPCA (API Olinda).

SGS <- "https://api.bcb.gov.br/dados/serie/bcdata.sgs.%d/dados?formato=json&dataInicial=%s&dataFinal=%s"
OLINDA <- paste0("https://olinda.bcb.gov.br/olinda/servico/Expectativas/versao/v1/odata/",
                 "ExpectativasMercadoAnuais")
SERIES_SGS <- c(cambio = 1, selic = 432)

# GET com novas tentativas; devolve o JSON já convertido.
bcb_get <- function(url, tentativas = 4) {
  for (i in seq_len(tentativas)) {
    r <- tryCatch(httr::GET(url, httr::timeout(120)), error = function(e) e)
    if (!inherits(r, "error")) {
      st <- httr::status_code(r)
      if (st == 200) {
        return(jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"),
                                  simplifyDataFrame = TRUE))
      }
      # erro na consulta: repetir não adianta
      if (st >= 400 && st < 500) stop(sprintf("BCB respondeu %d em %s", st, url))
    }
    if (i < tentativas) Sys.sleep(5 * i)
  }
  stop("Falha ao acessar ", url)
}

# Série do SGS entre duas datas. A API limita consultas de séries diárias
# a 10 anos, então o caderno pede só o período recente.
sgs <- function(serie, inicio, fim = Sys.Date()) {
  url <- sprintf(SGS, serie, format(as.Date(inicio), "%d/%m/%Y"), format(as.Date(fim), "%d/%m/%Y"))
  js <- bcb_get(url)
  data.frame(data = as.Date(js$data, format = "%d/%m/%Y"),
             valor = as.numeric(js$valor))
}

# Mediana das expectativas anuais do IPCA no Focus (projeções dos últimos
# 30 dias, baseCalculo = 0). Os espaços da consulta OData vão como %20,
# que é o que a API do BCB aceita.
focus_anual <- function(desde) {
  filtro <- sprintf("Indicador eq 'IPCA' and baseCalculo eq 0 and Data ge '%s'", format(as.Date(desde)))
  q <- c(`$filter` = filtro, `$select` = "Data,DataReferencia,Mediana", `$format` = "json", `$top` = "10000")
  qs <- paste(sprintf("%s=%s", utils::URLencode(names(q), reserved = TRUE),
                      vapply(q, utils::URLencode, "", reserved = FALSE)), collapse = "&")
  js <- bcb_get(paste0(OLINDA, "?", gsub("\\+", "%20", qs)))
  v <- js$value
  data.frame(data_pesquisa = as.Date(v$Data), ano = as.integer(v$DataReferencia),
             mediana = as.numeric(v$Mediana))
}

# Coleta as três fontes. Se uma falhar, o arquivo anterior em dados/ é mantido.
coletar_bcb <- function(pasta = "dados", inicio = Sys.Date() - 3 * 365) {
  dir.create(pasta, showWarnings = FALSE)
  tarefas <- list(
    cambio = function() sgs(SERIES_SGS[["cambio"]], inicio),
    selic = function() sgs(SERIES_SGS[["selic"]], inicio),
    focus_anual = function() focus_anual(Sys.Date() - 400)
  )
  for (nome in names(tarefas)) {
    caminho <- file.path(pasta, paste0(nome, ".csv"))
    res <- tryCatch(tarefas[[nome]](), error = function(e) e)
    if (inherits(res, "error")) {
      message(nome, ": FALHOU (", conditionMessage(res), ")")
      if (!file.exists(caminho)) stop("Sem dados de ", nome, " e sem versão anterior.")
      message(nome, ": mantida a versão anterior")
    } else {
      utils::write.csv(res, caminho, row.names = FALSE)
      message(nome, ": atualizado")
    }
  }
}
