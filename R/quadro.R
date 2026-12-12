# Quadro de indicadores de cada edição: uma linha por tema, com o valor e a
# leitura. Cada função recebe a data de corte da edição e usa só o que já
# estava publicado até ela.

META <- 3.0
TOLERANCIA <- 1.5
MESES <- c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez")

br <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
sinal <- function(x, d = 2) paste0(ifelse(x > 0, "+", ifelse(x < 0, "-", "")), br(abs(x), d))
mes_ano <- function(d) paste0(MESES[as.integer(format(d, "%m"))], "/", format(d, "%y"))
dia_mes <- function(d) format(d, "%d/%m/%y")
primeiro_dia <- function(d) as.Date(format(d, "%Y-%m-01"))
meses_antes <- function(d, k) seq(primeiro_dia(d), by = paste0("-", k, " month"), length.out = 2)[2]

linha <- function(tema, indicador, leitura) {
  data.frame(tema = tema, indicador = indicador, leitura = leitura, stringsAsFactors = FALSE)
}

# Inflação: o IPCA de um mês sai no mês seguinte.
q_inflacao <- function(ipca, acum, corte) {
  limite <- meses_antes(corte, 1)
  i <- ipca[ipca$data <= limite, ]
  a <- acum[acum$data <= limite, ]
  if (!nrow(i) || !nrow(a)) return(linha("Inflação", "–", "sem dados"))
  u <- i[nrow(i), ]
  ac <- a$acum_12m
  teto <- META + TOLERANCIA
  acima <- rev(ac > teto)
  n <- if (acima[1]) (which(!acima)[1] - 1) else 0
  if (is.na(n)) n <- length(acima)
  leitura <- if (n > 1) sprintf("%dº mês seguido acima do teto (%s%%)", n, br(teto, 1)) else
    if (n == 1) sprintf("Acima do teto (%s%%)", br(teto, 1)) else
    if (ac[length(ac)] > META) sprintf("Acima da meta de %s%%, dentro do intervalo", br(META, 0)) else
    sprintf("Na meta de %s%% ou abaixo", br(META, 0))
  linha("Inflação", sprintf("IPCA de %s: %s%%; 12 meses: %s%%", mes_ano(u$data), br(u$ipca),
                            br(ac[length(ac)])), leitura)
}

# Expectativas: Focus anual. Em dezembro, os dois anos seguintes; nos demais
# meses, o ano corrente e o seguinte.
q_expectativas <- function(focus, corte) {
  f <- focus[focus$data_pesquisa <= corte, ]
  if (!nrow(f)) return(linha("Expectativas", "–", "sem dados"))
  ult <- max(f$data_pesquisa)
  ano <- as.integer(format(corte, "%Y"))
  anos <- if (format(corte, "%m") == "12") ano + 1:2 else ano + 0:1
  f <- f[f$data_pesquisa == ult & f$ano %in% anos, ]
  f <- f[order(f$ano), ]
  classe <- ifelse(f$mediana > META + TOLERANCIA, "acima do teto",
                   ifelse(f$mediana > META, sprintf("acima da meta de %s%%", br(META, 0)), "na meta ou abaixo"))
  linha("Expectativas",
        sprintf("Focus IPCA (%s): %s", format(ult, "%d/%m"),
                paste(sprintf("%d: %s%%", f$ano, br(f$mediana)), collapse = "; ")),
        paste(sprintf("%d %s", f$ano, classe), collapse = "; "))
}

# Juros: meta da Selic e a última mudança.
q_juros <- function(selic, corte) {
  s <- selic[selic$data <= corte, ]
  if (!nrow(s)) return(linha("Juros", "–", "sem dados"))
  s <- s[order(s$data), ]
  atual <- s$valor[nrow(s)]
  mud <- which(diff(s$valor) != 0)
  leitura <- if (!length(mud)) "Sem mudança no período coletado" else {
    k <- max(mud) + 1
    var <- s$valor[k] - s$valor[k - 1]
    sprintf("%s desde %s (%s de %s p.p.)", if (primeiro_dia(s$data[k]) == primeiro_dia(corte)) "Alterada" else "Mantida",
            dia_mes(s$data[k]), if (var < 0) "corte" else "alta", br(abs(var)))
  }
  linha("Juros", sprintf("Selic: %s%% a.a.", br(atual)), leitura)
}

# Câmbio: PTAX de venda e variação no mês da edição.
q_cambio <- function(ptax, corte) {
  p <- ptax[ptax$data <= corte, ]
  if (!nrow(p)) return(linha("Câmbio", "–", "sem dados"))
  p <- p[order(p$data), ]
  u <- p[nrow(p), ]
  ant <- p[p$data < primeiro_dia(corte), ]
  leitura <- if (nrow(ant)) {
    v <- (u$valor / ant$valor[nrow(ant)] - 1) * 100
    sprintf("%s%% no mês", sinal(v, 1))
  } else "–"
  linha("Câmbio", sprintf("PTAX de venda: R$ %s (%s)", br(u$valor), format(u$data, "%d/%m")), leitura)
}

# Incerteza: o IIE-Br de um mês sai no fim do próprio mês.
q_incerteza <- function(iie, corte) {
  x <- iie[iie$data <= primeiro_dia(corte) & !is.na(iie$iiebr), ]
  if (nrow(x) < 2) return(linha("Incerteza", "–", "sem dados"))
  u <- x[nrow(x), ]
  d <- u$iiebr - x$iiebr[nrow(x) - 1]
  antes <- x[-nrow(x), ]
  maior <- antes[antes$iiebr >= u$iiebr, ]
  leitura <- if (!nrow(maior)) "Maior nível da série" else {
    desde <- maior$data[nrow(maior)]
    if (u$data - desde > 365) sprintf("Maior nível desde %s", mes_ano(desde)) else
      sprintf("%s desvio-padrão %s da média histórica", br(abs(u$iiebr - 100) / 10, 1),
              if (u$iiebr >= 100) "acima" else "abaixo")
  }
  linha("Incerteza", sprintf("IIE-Br de %s: %s (%s)", mes_ano(u$data), br(u$iiebr, 1), sinal(d, 1)), leitura)
}

# Mercado de trabalho: trimestre móvel encerrado no mês anterior à edição.
q_trabalho <- function(tr, corte) {
  limite <- meses_antes(corte, 1)
  pega <- function(id) {
    x <- tr[tr$indicador == id & tr$data <= limite, ]
    x[order(x$data), ][nrow(x), ]
  }
  de <- pega("desocupacao"); re <- pega("rendimento")
  if (!nrow(de) || !nrow(re)) return(linha("Trabalho", "–", "sem dados"))
  sig <- function(s) if (identical(s, "Z")) "significativa" else "não significativa"
  linha("Trabalho",
        sprintf("Desocupação: %s%% (%s); renda real: %s%% em 12 meses", br(de$valor, 1), de$periodo,
                sinal(re$var_anual, 1)),
        sprintf("Desocupação %s p.p. em 12 meses (%s); renda %s", sinal(de$var_anual, 1), sig(de$sinal_anual),
                sig(re$sinal_anual)))
}

montar_quadro <- function(mon, bcb, corte) {
  rbind(q_inflacao(mon$ipca, mon$acumulado, corte),
        q_expectativas(bcb$focus_anual, corte),
        q_juros(bcb$selic, corte),
        q_cambio(bcb$cambio, corte),
        q_incerteza(mon$iie, corte),
        q_trabalho(mon$trabalho, corte))
}
