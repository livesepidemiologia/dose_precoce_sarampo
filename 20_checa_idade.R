# ============================================================
# PASSO 20. E se a dose precoce fosse so uma D1 adiantada ou com data errada?
#
# A data de nascimento e estimada. Se as primeiras vacinas atrasaram, o
# nascimento estimado fica depois do real, e uma D1 aplicada dias antes de
# 1 ano poderia parecer dose precoce registrada como "1a dose".
# Este script refaz a comparacao:
# A) por mes de idade na dose precoce;
# B) so com vacina ao nascer registrada (nascimento mais confiavel);
# C) o sinal da unica dose anotada como 2a, por idade na dose precoce.
#
# ANALISE POSTERIOR, decidida em 29/12/2026 na revisao do manuscrito.
# ============================================================
library(data.table)
library(fixest)
setFixest_notes(FALSE)
options(width = 220, datatable.showProgress = FALSE)
dir_gr  <- file.path("dados", "tratados", "brasil_grupos")
dir_tab <- file.path("saidas", "tabelas")
arq_txt <- file.path("saidas", "passo20_resultado.txt")
arq     <- function(tipo) file.path(dir_gr, sprintf("%s_%02d.rds", tipo, 0:39))
if (!all(file.exists(arq("analise")))) stop("Rode o script 17 antes.")
nomes   <- c("Sem dose precoce", "Dose zero", "Dose", "1a dose", "Outro nome")
regioes <- c("1" = "Norte", "2" = "Nordeste", "3" = "Sudeste", "4" = "Sul", "5" = "Centro-Oeste")
le <- function(a) tryCatch(readRDS(a), warning = function(w) stop("Arquivo danificado: ", basename(a)),
                           error = function(e) stop("Nao consegui ler ", basename(a)))
cat("Lendo as criancas...\n")
an <- rbindlist(lapply(1:40, function(k) {
  a <- setDT(le(arq("analise")[k])); co <- setDT(le(arq("coorte")[k])); setkey(co, id)
  if (nrow(a) != nrow(co) || !identical(a$municipio, co$municipio) || !identical(a$mes_nasc, co$mes_nasc) ||
      !identical(a$faixa, as.integer(co$dias_precoce %/% 30L))) stop("As partes ", k, " nao batem. Rode o script 17 de novo.")
  a[, estrategia := co$estrategia_precoce][] }))
an[, celula := .GRP, by = .(municipio, mes_nasc)]
an[, `:=`(x = as.integer(grupo > 1L), uf = municipio %/% 10000L)][, regiao := uf %/% 10L]

relato <- character(0)
mostra <- function(titulo, nome, tab) {
  t <- c("", titulo, capture.output(print(as.data.frame(tab), row.names = FALSE)))
  cat(t, sep = "\n"); cat("\n")
  relato <<- c(relato, t); writeLines(relato, arq_txt)
  fwrite(tab, file.path(dir_tab, paste0("passo20_", nome, ".csv")))
}
n_modelo <- 0L
# Junta criancas iguais em tudo e usa a contagem como peso: mesmo resultado, muito menos memoria
estima <- function(d, y, analise, desfecho, alvo = "x", extra = character(0)) {
  n_modelo <<- n_modelo + 1L
  chaves <- c("municipio", "celula", alvo, "sexo2", "penta", "nascer", "doses6", extra)
  a <- d[, .(n = .N, y = mean(get(y))), by = chaves]
  setnames(a, alvo, "alvo")
  niveis <- setdiff(sort(unique(a$alvo)), min(a$alvo))
  for (v in niveis) set(a, NULL, paste0("g", v), as.integer(a$alvo == v))
  gs <- paste0("g", niveis)
  f  <- as.formula(paste("y ~", paste(gs, collapse = " + "), "+ i(sexo2) + penta + nascer | celula + doses6",
                         if (length(extra)) paste("+", paste(extra, collapse = " + "))))
  tt <- qt(0.975, max(uniqueN(a$municipio) - 1L, 1L))
  pega <- function(m) { cf <- if (is.null(m)) numeric(0) else coef(m); s <- if (is.null(m)) numeric(0) else se(m)
    t(vapply(gs, function(g) if (g %in% names(cf)) cf[[g]] + c(0, -1, 1) * tt * s[[g]] else rep(NA_real_, 3), numeric(3))) }
  dp <- 100 * pega(tryCatch(feols(f, a, weights = ~n, cluster = ~municipio, lean = TRUE), error = function(e) NULL))
  rr <- exp(pega(tryCatch(fepois(f, a, weights = ~n, cluster = ~municipio, lean = TRUE), error = function(e) NULL)))
  bruto <- d[, .(n = .N, p = 100 * mean(get(y))), by = c(alvo)]; setnames(bruto, alvo, "alvo"); setkey(bruto, alvo)
  ref <- bruto[.(min(a$alvo))]; cat("  modelo", n_modelo, "pronto\r")
  data.table(analise, grupo = niveis, desfecho, n_grupo = bruto[.(niveis), n], n_comparacao = ref$n,
    pct_grupo = round(bruto[.(niveis), p], 1), pct_comparacao = round(ref$p, 1),
    RR = round(rr[, 1], 3), RR_inf = round(rr[, 2], 3), RR_sup = round(rr[, 3], 3),
    dif_pp = round(dp[, 1], 2), dif_inf = round(dp[, 2], 2), dif_sup = round(dp[, 3], 2))
}
tira <- function(t) t[, grupo := NULL][]
# Diferenca de um desfecho menos a mesma diferenca na pneumococica (pontos percentuais)
liquida <- function(d, y, controle, analise, desfecho, alvo = "z", extra = character(0)) {
  a <- d[, .(n = .N, y = mean(get(y) - get(controle))), by = c("municipio", "celula", alvo, "sexo2", "penta", "nascer", "doses6", extra)]
  setnames(a, alvo, "alvo")
  f <- as.formula(paste("y ~ alvo + i(sexo2) + penta + nascer | celula + doses6", if (length(extra)) paste("+", extra)))
  m <- feols(f, a, weights = ~n, cluster = ~municipio, lean = TRUE)
  ic <- 100 * (coef(m)[["alvo"]] + c(0, -1, 1) * qt(0.975, uniqueN(a$municipio) - 1L) * se(m)[["alvo"]])
  data.table(analise, desfecho, dif_descontada_pp = round(ic[1], 2), inf = round(ic[2], 2), sup = round(ic[3], 2))
}

tira <- function(t) t[, grupo := NULL][]
a24 <- an[tem24 == 1L]
e1  <- a24[ano_nasc <= 2023L & grupo %in% 3:4][, z := as.integer(grupo == 4L)]
um <- function(d, rotulo, extra = "faixa") rbind(
  estima(d, "comp24", rotulo, "D1 e D2 ate 24 meses", "z", extra),
  estima(d, "pn24", rotulo, "Pneumo ate 24 meses (controle)", "z", extra))
mostra("A. '1a dose' x 'Dose', por idade na dose precoce, nascidos de 2020 a 2023", "A_idade", tira(rbindlist(
  lapply(6:11, function(f) um(e1[faixa == f], paste(f * 30, "a", min(f * 30 + 29, 349), "dias"), character(0))))))
mostra("B. '1a dose' x 'Dose', nascimento mais confiavel", "B_nascimento", tira(rbind(
  um(e1[nascer == 1L], "Com vacina ao nascer"),
  um(e1[nascer == 1L & penta == 1L], "Com vacina ao nascer e penta ate 90 dias"),
  um(e1[nascer == 1L & penta == 1L & faixa <= 8L], "Idem, dose de 180 a 269 dias"),
  um(e1[nascer == 1L & penta == 1L & faixa <= 8L & uf != 33L], "Idem, sem Rio de Janeiro"))))
uma <- a24[d1_24 == 1L & comp24 == 0L & x == 1L]
mostra("C. Unica dose ate 24 meses anotada como 2a dose, por idade na dose precoce (%)", "C_sinal", uma[, .(
  uma_so_dose = .N, anotada_como_2a = sum(como_2a), pct = round(100 * mean(como_2a), 1)),
  keyby = .(grupo, idade = fifelse(faixa <= 8L, "180 a 269 dias", "270 a 349 dias"))][, grupo := nomes[grupo]][])
cat("\nPronto. Passo 20 terminado. Me diga 'terminou' que eu leio na sua pasta.\n")
