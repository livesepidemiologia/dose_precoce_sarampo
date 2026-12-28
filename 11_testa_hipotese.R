# ============================================================
# PASSO 11. A febre amarela explica o atraso da D1?
#
# Problema: no grupo que tomou a dose precoce de 270 a 349 dias, o sinal da
# diferenca mudou conforme a comparacao (familias mais ou menos assiduas).
# Aqui a comparacao e feita entre criancas na MESMA situacao vacinal.
#
# Previsoes escritas ANTES de rodar (28/12/2026). Se a hipotese estiver certa:
#  T1. Em quem ja tinha febre amarela antes da visita, a D1 fica perto dos
#      controles (diferenca D1 menos controles entre -2 e +2 pontos). Em quem
#      ainda nao tinha, fica mais negativa.
#  T2. Na visita dos 12 meses, sem febre amarela nos 29 dias anteriores ou no
#      dia, os grupos recebem a D1 de forma parecida (entre -2 e +2 pontos).
#  T3. Quem toma febre amarela perto dos 12 meses recebe a D1 com mais
#      frequencia a partir de 30 dias depois, nos dois grupos.
# Testado com dados simulados: com a hipotese verdadeira, T1 e T2 ficam perto
# de zero; com ela falsa, a diferenca continua grande.
# Se T1 e T2 falharem, a hipotese perde forca e o artigo deve dizer isso.
#
# ANALISE POSTERIOR ao resultado principal. Nao altera arquivos anteriores.
# ============================================================
for (p in c("data.table", "fixest"))
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(data.table)
library(fixest)
setFixest_notes(FALSE)
options(width = 200)
dir_tratados <- file.path("dados", "tratados")
dir_tab   <- file.path("saidas", "tabelas")
v_sarampo <- c(24L, 36L, 56L)
v_pneumo  <- c(26L, 59L, 106L, 107L)
v_mening  <- c(41L, 74L)               # meningococica C e ACWY
v_fa      <- 14L                       # febre amarela

le <- function(arquivo) tryCatch(readRDS(arquivo),
  warning = function(w) stop("Arquivo danificado: ", basename(arquivo)),
  error   = function(e) stop("Nao consegui ler ", basename(arquivo)))
an    <- setDT(le(file.path(dir_tratados, "analise.rds")))
doses <- setDT(le(file.path(dir_tratados, "doses.rds")))[id %in% an$id]
mostra <- function(titulo, tab) { cat("\n", titulo, "\n", sep = ""); print(as.data.frame(tab)) }

# --- 1. Variaveis novas -------------------------------------
primeira <- function(cod, nome, reforco = FALSE) {
  d <- doses[vacina %in% cod & (!reforco | idade >= 1L), .(d = min(data)), by = id]
  setnames(d, "d", nome)[]
}
an <- merge(an, primeira(v_fa, "data_fa"), by = "id", all.x = TRUE)
an <- merge(an, primeira(v_mening, "data_men", TRUE), by = "id", all.x = TRUE)
an <- merge(an, primeira(c(v_pneumo, v_mening), "data_ref", TRUE), by = "id", all.x = TRUE)
an[, `:=`(y_men = as.integer(!is.na(data_men) & data_men - nasc <= 455L),
          regiao = fifelse(uf %in% c("PR", "SC"), "Sul", "Norte"))]
an[, `:=`(controles = (y_pneumo + y_men) / 2)]
an[, menos_controles := y15 - controles]

# Diferenca ajustada em pontos percentuais; so celulas com os dois grupos
dif <- function(d, y, nome, analise) {
  d <- d[celula %in% intersect(d[x == 1L, unique(celula)], d[x == 0L, unique(celula)])]
  vazio <- data.table(analise = analise, medida = nome, com_dose = sum(d$x), comparacao = sum(d$x == 0L),
                      pct_com_dose = NA_real_, pct_comparacao = NA_real_, dif_pp = NA_real_, inf = NA_real_, sup = NA_real_)
  if (nrow(d) == 0L) return(vazio)
  vazio[, `:=`(pct_com_dose = round(100 * mean(d[[y]][d$x == 1L]), 1), pct_comparacao = round(100 * mean(d[[y]][d$x == 0L]), 1))]
  f <- as.formula(paste(y, "~ x + sexo2 + penta1_90d + vacina_nascer | celula + doses6"))
  m <- tryCatch(feols(f, d, cluster = ~municipio), error = function(e) NULL)
  if (is.null(m) || !"x" %in% names(coef(m))) return(vazio)
  b <- 100 * coef(m)[["x"]]; ep <- 100 * se(m)[["x"]]
  t <- qt(0.975, max(uniqueN(d$municipio) - 1L, 1L))
  vazio[, `:=`(dif_pp = round(b, 2), inf = round(b - t * ep, 2), sup = round(b + t * ep, 2))][]
}
quatro <- function(d, analise) rbind(
  dif(d, "y15", "D1 ate 15 meses", analise), dif(d, "y_pneumo", "Pneumo ate 15 meses", analise),
  dif(d, "y_men", "Meningo ate 15 meses", analise),
  dif(d, "menos_controles", "D1 menos controles", analise))

# --- 2. T1: mesma situacao de febre amarela antes da visita -
v <- doses[id %in% an[x == 0L, id] & !vacina %in% v_sarampo, .(id, data)]
v <- unique(v)[an[x == 0L, .(id, nasc, data_fa)], on = "id", nomatch = NULL]
v[, dias := as.integer(data - nasc)]
v <- v[dias >= 180L & dias <= 349L]
v[, `:=`(mes_visita = format(data, "%Y-%m"), faixa = dias %/% 30L, tinha_fa = !is.na(data_fa) & data_fa < data)]
setorder(v, id, data)
v <- unique(v, by = c("id", "mes_visita", "faixa"))[, .(id, mes_visita, faixa, tinha_fa)]
e <- an[x == 1L, .(id, mes_visita = format(data_precoce, "%Y-%m"), faixa = dias_precoce %/% 30L,
                   tinha_fa = !is.na(data_fa) & data_fa < data_precoce)]
s <- merge(rbind(v, e), an, by = "id")
s[, celula := .GRP, by = .(municipio, mes_visita, faixa, tinha_fa)]
velho <- s[faixa >= 9L]
rm(v, e); invisible(gc())
t1 <- rbind(
  quatro(velho[tinha_fa == TRUE],  "Ja tinha febre amarela"),
  quatro(velho[tinha_fa == FALSE], "Ainda sem febre amarela"),
  quatro(velho[tinha_fa == TRUE  & regiao == "Norte"], "Ja tinha, Norte"),
  quatro(velho[tinha_fa == TRUE  & regiao == "Sul"],   "Ja tinha, Sul"),
  quatro(velho[tinha_fa == FALSE & regiao == "Norte"], "Ainda sem, Norte"),
  quatro(velho[tinha_fa == FALSE & regiao == "Sul"],   "Ainda sem, Sul"),
  quatro(s[faixa <= 8L & tinha_fa == FALSE], "Referencia: dose de 180 a 269 dias"))
mostra("T1. Mesma situacao de febre amarela na visita", t1)
rm(s, velho); invisible(gc())

# --- 3. T2: o que acontece na visita dos 12 meses -----------
# Visita = primeira dose de reforco (pneumo ou meningo) com 1 ano ou mais.
r <- an[!is.na(data_ref) & data_ref - nasc <= 455L & (x == 0L | data_ref - data_precoce >= 30L)]
r[, dias_ref := as.integer(data_ref - nasc)]
fa_perto <- doses[vacina == v_fa, .(id, dfa = data)][r[, .(id, data_ref)], on = "id", nomatch = NULL]
fa_perto <- fa_perto[data_ref - dfa >= 0L & data_ref - dfa <= 29L, unique(id)]
r[, `:=`(bloqueada = id %in% fa_perto, d1_dia = as.integer(!is.na(dias_d1) & dias_d1 <= dias_ref),
         d1_60 = as.integer(!is.na(dias_d1) & dias_d1 <= dias_ref + 60L), velho = x == 1L & dias_precoce >= 270L)]
r[, celula := .GRP, by = .(municipio, format(data_ref, "%Y-%m"), dias_ref %/% 15L)]
tres <- function(d, analise) rbind(
  dif(d, "d1_dia", "D1 ate o dia da visita", analise), dif(d, "d1_60", "D1 ate 60 dias depois", analise))
r9 <- r[x == 0L | velho]
r6 <- r[x == 0L | !velho]
t2 <- rbind(
  dif(r9, "bloqueada", "Febre amarela no dia ou nos 29 dias antes", "Dose de 270 a 349"),
  dif(r6, "bloqueada", "Febre amarela no dia ou nos 29 dias antes", "Dose de 180 a 269"),
  tres(r9, "Dose de 270 a 349, todas"),
  tres(r9[bloqueada == FALSE], "Dose de 270 a 349, sem febre amarela recente"),
  tres(r9[bloqueada == TRUE],  "Dose de 270 a 349, com febre amarela recente"),
  tres(r9[bloqueada == FALSE & regiao == "Norte"], "Sem febre amarela recente, Norte"),
  tres(r9[bloqueada == FALSE & regiao == "Sul"],   "Sem febre amarela recente, Sul"),
  tres(r9[bloqueada == FALSE & (x == 0L | codigo57)],  "Sem febre amarela recente, dose zero"),
  tres(r9[bloqueada == FALSE & (x == 0L | !codigo57)], "Sem febre amarela recente, outro nome"),
  tres(r6[bloqueada == FALSE], "Dose de 180 a 269, sem febre amarela recente"))
mostra("T2. Visita dos 12 meses (reforco de pneumo ou meningo)", t2)
rm(r, r9, r6); invisible(gc())

# --- 4. T3: intervalo entre a febre amarela e a D1 ----------
i <- an[!is.na(data_fa) & data_fa - nasc >= 336L & data_fa - nasc <= 455L & !is.na(dias_d1)]
i[, `:=`(intervalo = as.integer(nasc + dias_d1 - data_fa),
         g = fcase(x == 0L, "Comparacao", dias_precoce <= 269L, "Dose 180 a 269", default = "Dose 270 a 349"))]
corte <- c(-Inf, -1, 0, 14, 29, 44, 59, 89, Inf)
rot   <- c("D1 antes", "mesmo dia", "1 a 14", "15 a 29", "30 a 44", "45 a 59", "60 a 89", "90 ou mais")
t3 <- dcast(i[, .N, by = .(g, dias = as.character(cut(intervalo, corte, rot)))][, pct := round(100 * N / sum(N), 1), by = g],
            dias ~ g, value.var = "pct", fill = 0)
t3 <- t3[match(rot, dias)][!is.na(dias)]
mostra("T3. Dias entre a febre amarela (336 a 455 dias de vida) e a D1 (%)", t3)
print(i[, .N, keyby = g])

tabelas <- list(T1_mesma_situacao = t1, T2_visita_12m = t2, T3_intervalo = t3)
for (n in names(tabelas)) fwrite(tabelas[[n]], file.path(dir_tab, paste0("passo11_", n, ".csv")))
cat("\nPronto. Passo 11 terminado.\n")
