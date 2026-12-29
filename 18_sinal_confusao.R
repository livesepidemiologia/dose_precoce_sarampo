# ============================================================
# PASSO 18. O sinal de confusao resiste?
#
# No Passo 17, quem teve a dose precoce registrada como "1a dose" completou
# menos o esquema. Este script tenta derrubar esse resultado:
# A) sem o Rio de Janeiro, que concentra 36% desses registros;
# B) so entre doses de rotina, ja que "1a dose" e quase sempre rotina;
# C) por regiao e por idade na dose;
# D) descontando a diferenca que tambem aparece na pneumococica.
#
# ANALISE POSTERIOR: decidida em 29/12/2026, depois de ver o Passo 17.
# Resultado em saidas/passo18_resultado.txt e saidas/tabelas (passo18_*.csv).
# ============================================================
library(data.table)
library(fixest)
setFixest_notes(FALSE)
options(width = 220, datatable.showProgress = FALSE)
dir_gr  <- file.path("dados", "tratados", "brasil_grupos")
dir_tab <- file.path("saidas", "tabelas")
arq_txt <- file.path("saidas", "passo18_resultado.txt")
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
  fwrite(tab, file.path(dir_tab, paste0("passo18_", nome, ".csv")))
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

# --- 1. "1a dose" x outro registro --------------------------
a24 <- an[tem24 == 1L]
e1  <- a24[ano_nasc <= 2023L & grupo %in% 3:4][, z := as.integer(grupo == 4L)]
e2  <- a24[ano_nasc >= 2024L & grupo %in% c(2L, 4L)][, z := as.integer(grupo == 4L)]
um <- function(d, rotulo) rbind(estima(d, "comp24", rotulo, "D1 e D2 ate 24 meses", "z", "faixa"),
                                estima(d, "pn24", rotulo, "Pneumo ate 24 meses (controle)", "z", "faixa"))
mostra("A. '1a dose' x 'Dose', nascidos de 2020 a 2023: Rio de Janeiro e rotina", "A_primeira_x_dose", tira(rbind(
  um(e1, "Todas"), um(e1[uf != 33L], "Sem Rio de Janeiro"), um(e1[uf == 33L], "So Rio de Janeiro"),
  um(e1[uf != 33L & uf != 35L], "Sem RJ e sem SP"),
  um(e1[estrategia == 1L], "So doses de rotina"), um(e1[estrategia == 1L & uf != 33L], "So rotina, sem RJ"),
  um(e1[faixa <= 8L], "Dose de 180 a 269 dias"), um(e1[faixa >= 9L], "Dose de 270 a 349 dias"))))
mostra("B. '1a dose' x 'Dose zero', nascidos desde 2024", "B_primeira_x_zero", tira(rbind(
  um(e2, "Todas"), um(e2[uf != 33L], "Sem Rio de Janeiro"), um(e2[estrategia == 1L], "So doses de rotina"))))
mostra("C. '1a dose' x 'Dose', por regiao, nascidos de 2020 a 2023", "C_regiao", tira(rbindlist(
  lapply(1:5, function(r) um(e1[regiao == r], regioes[[r]])))))

# --- 2. Descontando a pneumococica --------------------------
an[, z := x]; a24 <- an[tem24 == 1L]
mostra("D. Diferenca descontada a da pneumococica", "D_descontada", rbind(
  liquida(an, "d1_15", "pn15", "Dose precoce x sem dose precoce", "D1 ate 15 meses"),
  liquida(a24, "d1_24", "pn24", "Dose precoce x sem dose precoce", "D1 ate 24 meses"),
  liquida(an[grupo %in% 1:2], "d1_15", "pn15", "Dose zero x sem dose precoce", "D1 ate 15 meses"),
  liquida(a24[grupo %in% 1:2], "d1_24", "pn24", "Dose zero x sem dose precoce", "D1 ate 24 meses"),
  liquida(e1, "comp24", "pn24", "1a dose x Dose, 2020 a 2023", "D1 e D2 ate 24 meses", extra = "faixa"),
  liquida(e1[uf != 33L], "comp24", "pn24", "1a dose x Dose, sem Rio de Janeiro", "D1 e D2 ate 24 meses", extra = "faixa"),
  liquida(e2, "comp24", "pn24", "1a dose x Dose zero, desde 2024", "D1 e D2 ate 24 meses", extra = "faixa")))

# --- 3. Como ficou a unica dose depois de 1 ano -------------
uma <- a24[d1_24 == 1L & comp24 == 0L]
pc  <- function(v) round(100 * mean(v), 1)
sinal <- function(d, rotulo) d[, .(analise = rotulo, uma_so_dose = .N, anotada_como_2a = sum(como_2a), pct = pc(como_2a)), keyby = grupo]
mostra("E. Uma so dose valida ate 24 meses: quantas foram anotadas como 2a dose", "E_anotada_2a",
  rbind(sinal(uma, "Brasil"), sinal(uma[uf != 33L], "Sem Rio de Janeiro"), sinal(uma[uf == 33L], "So Rio de Janeiro"))[
    , grupo := nomes[grupo]][])

# --- 4. Por estado, sem ajuste ------------------------------
ufs <- c("11"="RO","12"="AC","13"="AM","14"="RR","15"="PA","16"="AP","17"="TO","21"="MA","22"="PI","23"="CE","24"="RN","25"="PB",
         "26"="PE","27"="AL","28"="SE","29"="BA","31"="MG","32"="ES","33"="RJ","35"="SP","41"="PR","42"="SC","43"="RS","50"="MS",
         "51"="MT","52"="GO","53"="DF")
est <- dcast(a24[, .(n = .N, comp = pc(comp24)), by = .(uf, grupo)], uf ~ grupo, value.var = c("n", "comp"))
setnames(est, names(est), sub("_([1-5])$", "_g\\1", names(est)))
est[, uf := ufs[as.character(uf)]]
mostra("F. Esquema completo ate 24 meses (%) por estado (g1 sem dose precoce, g2 dose zero, g3 Dose, g4 1a dose, g5 outro nome)", "F_estado", est)
cat("\nPronto. Passo 18 terminado. Me diga 'terminou' que eu leio na sua pasta.\n")
