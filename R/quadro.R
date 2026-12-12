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

# Além do texto da edição, cada linha leva os campos do cartão: o valor em
# destaque, o rótulo do valor, uma leitura curta e o sinal (piora, melhora ou
# neutro), que define a cor da faixa.
linha <- function(tema, indicador, leitura, valor = "–", rotulo = "", nota = "", sinal = "neutro") {
  data.frame(tema = tema, indicador = indicador, leitura = leitura, valor = valor, rotulo = rotulo,
             nota = nota, sinal = sinal, stringsAsFactors = FALSE)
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
  atual <- ac[length(ac)]
  anterior <- if (length(ac) > 1) ac[length(ac) - 1] else atual
  # piora: acima do teto; melhora: dentro do intervalo e em queda
  sinal_c <- if (atual > teto) "piora" else
    if (atual >= META - TOLERANCIA && atual < anterior) "melhora" else "neutro"
  linha("Inflação", sprintf("IPCA de %s: %s%%; 12 meses: %s%%", mes_ano(u$data), br(u$ipca),
                            br(atual)), leitura,
        valor = paste0(br(atual), "%"), rotulo = sprintf("IPCA em 12 meses (%s)", mes_ano(a$data[nrow(a)])),
        nota = leitura, sinal = sinal_c)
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
  # cartão: o primeiro ano em destaque e o segundo na leitura curta;
  # piora acima do teto, melhora na meta ou abaixo
  m1 <- f$mediana[1]
  curta <- if (m1 > META + TOLERANCIA) "Acima do teto" else if (m1 > META) "Acima da meta" else "Na meta ou abaixo"
  nota <- if (nrow(f) > 1) sprintf("%s; %d em %s%%", curta, f$ano[2], br(f$mediana[2])) else curta
  linha("Expectativas",
        sprintf("Focus IPCA (%s): %s", format(ult, "%d/%m"),
              paste(sprintf("%d: %s%%", f$ano, br(f$mediana)), collapse = "; ")),
        paste(sprintf("%d %s", f$ano, classe), collapse = "; "),
        valor = paste0(br(m1), "%"), rotulo = sprintf("Focus para o IPCA de %d", f$ano[1]), nota = nota,
        sinal = if (m1 > META + TOLERANCIA) "piora" else if (m1 <= META) "melhora" else "neutro")
}

# Juros: meta da Selic e a última mudança.
q_juros <- function(selic, corte) {
  s <- selic[selic$data <= corte, ]
  if (!nrow(s)) return(linha("Juros", "–", "sem dados"))
  s <- s[order(s$data), ]
  atual <- s$valor[nrow(s)]
  mud <- which(diff(s$valor) != 0)
  nota <- "Sem mudança no período"; sinal_c <- "neutro"
  leitura <- if (!length(mud)) "Sem mudança no período coletado" else {
    k <- max(mud) + 1
    var <- s$valor[k] - s$valor[k - 1]
    no_mes <- primeiro_dia(s$data[k]) == primeiro_dia(corte)
    # cartão: alta no mês da edição é piora, corte é melhora; mantida é neutro
    if (no_mes) {
      nota <- sprintf("%s de %s p.p. em %s", if (var < 0) "Corte" else "Alta", br(abs(var)), dia_mes(s$data[k]))
      sinal_c <- if (var < 0) "melhora" else "piora"
    } else nota <- sprintf("Mantida desde %s", mes_ano(s$data[k]))
    sprintf("%s desde %s (%s de %s p.p.)", if (no_mes) "Alterada" else "Mantida",
            dia_mes(s$data[k]), if (var < 0) "corte" else "alta", br(abs(var)))
  }
  linha("Juros", sprintf("Selic: %s%% a.a.", br(atual)), leitura,
        valor = paste0(br(atual), "%"), rotulo = "Selic, meta do Copom", nota = nota, sinal = sinal_c)
}

# Câmbio: PTAX de venda e variação no mês da edição.
q_cambio <- function(ptax, corte) {
  p <- ptax[ptax$data <= corte, ]
  if (!nrow(p)) return(linha("Câmbio", "–", "sem dados"))
  p <- p[order(p$data), ]
  u <- p[nrow(p), ]
  ant <- p[p$data < primeiro_dia(corte), ]
  v <- if (nrow(ant)) (u$valor / ant$valor[nrow(ant)] - 1) * 100 else 0
  leitura <- if (nrow(ant)) sprintf("%s%% no mês", sinal(v, 1)) else "–"
  # cartão: variação acima de 2% no mês, para cima ou para baixo, muda a cor
  linha("Câmbio", sprintf("PTAX de venda: R$ %s (%s)", br(u$valor), format(u$data, "%d/%m")), leitura,
        valor = paste("R$", br(u$valor)), rotulo = sprintf("PTAX de venda (%s)", format(u$data, "%d/%m")),
        nota = leitura, sinal = if (v > 2) "piora" else if (v < -2) "melhora" else "neutro")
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
  # cartão: alta ou queda de 1 ponto ou mais no mês muda a cor
  linha("Incerteza", sprintf("IIE-Br de %s: %s (%s)", mes_ano(u$data), br(u$iiebr, 1), sinal(d, 1)), leitura,
        valor = br(u$iiebr, 1), rotulo = sprintf("IIE-Br/FGV (%s)", mes_ano(u$data)), nota = leitura,
        sinal = if (d >= 1) "piora" else if (d <= -1) "melhora" else "neutro")
}

# "ago-set-out 2026" -> "ago-out/26"
trimestre_curto <- function(p) {
  m <- regmatches(p, regexec("^([a-z]{3})-[a-z]{3}-([a-z]{3}) (\\d{4})$", p))[[1]]
  if (length(m) < 4) return(p)
  sprintf("%s-%s/%s", m[2], m[3], substr(m[4], 3, 4))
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
  # cartão: só a variação significativa da desocupação muda a cor
  z_de <- identical(de$sinal_anual, "Z"); z_re <- identical(re$sinal_anual, "Z")
  mov <- if (z_de && de$var_anual < 0) "Queda significativa em 12 meses" else
    if (z_de && de$var_anual > 0) "Alta significativa em 12 meses" else "Estável em 12 meses"
  renda <- if (z_re) sprintf("renda real %s%%", sinal(re$var_anual, 1)) else "renda real estável"
  linha("Trabalho",
        sprintf("Desocupação: %s%% (%s); renda real: %s%% em 12 meses", br(de$valor, 1), de$periodo,
                sinal(re$var_anual, 1)),
        sprintf("Desocupação %s p.p. em 12 meses (%s); renda %s", sinal(de$var_anual, 1), sig(de$sinal_anual),
                sig(re$sinal_anual)),
        valor = paste0(br(de$valor, 1), "%"), rotulo = sprintf("Desocupação (%s)", trimestre_curto(de$periodo)),
        nota = paste0(mov, "; ", renda),
        sinal = if (z_de && de$var_anual < 0) "melhora" else if (z_de && de$var_anual > 0) "piora" else "neutro")
}

montar_quadro <- function(mon, bcb, corte) {
  rbind(q_inflacao(mon$ipca, mon$acumulado, corte),
        q_expectativas(bcb$focus_anual, corte),
        q_juros(bcb$selic, corte),
        q_cambio(bcb$cambio, corte),
        q_incerteza(mon$iie, corte),
        q_trabalho(mon$trabalho, corte))
}
