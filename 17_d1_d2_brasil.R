# ============================================================
# PASSO 17. Quem tomou a dose zero voltou para a D1? Completou com a D2?
#           Ou a dose zero foi confundida com a D1?
#
# Compara criancas nascidas no mesmo municipio e no mesmo mes. Definicoes
# escritas no protocolo em 29/12/2026, antes deste script abrir a D1 e a D2.
# - D1 valida: a partir de 1 ano e 30 dias ou mais depois da dose precoce.
# - D2 valida: 30 dias ou mais depois da D1.
# - Esquema completo: D1 e D2 validas ate 24 meses. A dose precoce nao conta.
#
# Tudo fica em saidas/tabelas (passo17_*.csv) e saidas/passo17_resultado.txt.
# Se parar, rode de novo: a primeira etapa continua de onde estava.
# ============================================================
for (p in c("data.table", "fixest")) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(data.table)
library(fixest)
setFixest_notes(FALSE)
options(width = 220, datatable.showProgress = FALSE)
if (grepl("OneDrive", getwd(), ignore.case = TRUE)) stop("Abra o projeto fora do OneDrive.")

# --- 1. Preparacao ------------------------------------------
dir_gr  <- file.path("dados", "tratados", "brasil_grupos")
dir_tab <- file.path("saidas", "tabelas")
dir.create(dir_tab, recursive = TRUE, showWarnings = FALSE)
arq_txt <- file.path("saidas", "passo17_resultado.txt")
partes  <- sprintf("%02d", 0:39)
arq     <- function(tipo) file.path(dir_gr, paste0(tipo, "_", partes, ".rds"))
if (!all(file.exists(arq("coorte"), arq("desfecho")))) stop("Faltam arquivos do Passo 16. Rode o script 16 de novo.")
data_fim  <- as.integer(as.Date("2026-10-31"))
v_sarampo <- c(24L, 36L, 56L)
v_pneumo  <- c(26L, 59L, 106L, 107L)
v_15m     <- c(46L, 47L, 55L, 34L)          # DTP, hepatite A, varicela
lim_15m   <- 455L
lim_24m   <- 730L
nomes     <- c("Sem dose precoce", "Dose zero", "Dose", "1a dose", "Outro nome")
regioes   <- c("1" = "Norte", "2" = "Nordeste", "3" = "Sudeste", "4" = "Sul", "5" = "Centro-Oeste")
le <- function(a) tryCatch(readRDS(a), warning = function(w) stop("Arquivo danificado: ", basename(a)),
                           error = function(e) stop("Nao consegui ler ", basename(a)))
ate <- function(x, limite) !is.na(x) & x <= limite

if (!any(grepl("D1 e D2 nacionais abertas", if (file.exists("LEIAME.md")) readLines("LEIAME.md", warn = FALSE) else "")))
  cat("\n- ", format(Sys.time(), "%d/%m/%Y %H:%M"), ": D1 e D2 nacionais abertas pelo script 17_d1_d2_brasil.R (codigo ",
      substr(tools::md5sum("scripts/17_d1_d2_brasil.R"), 1, 8), ").\n", sep = "", file = "LEIAME.md", append = TRUE)

# --- 2. Desfechos, parte por parte --------------------------
desfechos <- function(k) {
  co <- setDT(le(arq("coorte")[k])); de <- setDT(le(arq("desfecho")[k]))
  de <- unique(de)[co[, .(id, nasc, data_precoce)], on = "id", nomatch = NULL]
  de[, dias := data - nasc]
  sar <- de[vacina %in% v_sarampo]
  d1  <- sar[is.na(data_precoce) | data - data_precoce >= 30L, .(d1 = min(dias)), by = id]
  d1l <- sar[is.na(data_precoce) | data > data_precoce, .(d1_livre = min(dias)), by = id]
  sar <- sar[d1, on = "id", nomatch = NULL]
  d2  <- sar[dias - d1 >= 30L, .(d2 = min(dias)), by = id]
  nm  <- sar[dias == d1, .(d1_como_2a = any(dose %in% 2L) & !any(dose %in% 1L)), by = id]
  pn  <- de[vacina %in% v_pneumo, .(pn = min(dias)), by = id]
  op  <- de[vacina %in% v_15m & dias >= 456L & dias <= lim_24m][d1, on = "id", nomatch = NULL][
            dias - d1 >= 30L, .(visita15 = TRUE), by = id]
  for (x in list(d1, d1l, d2, nm, pn, op)) co <- merge(co, x, by = "id", all.x = TRUE)
  r <- co[, .(municipio, mes_nasc, ano_nasc, grupo = as.integer(grupo), faixa = as.integer(dias_precoce %/% 30L),
    sexo2 = fifelse(is.na(sexo), 0L, sexo), penta = as.integer(penta1_90d), nascer = as.integer(vacina_nascer),
    doses6 = pmin(doses_ate_6m, 15L),
    d1_15 = as.integer(ate(d1, lim_15m)), d1_24 = as.integer(ate(d1, lim_24m)), comp24 = as.integer(ate(d2, lim_24m)),
    d1_livre15 = as.integer(ate(d1_livre, lim_15m)), pn15 = as.integer(ate(pn, lim_15m)), pn24 = as.integer(ate(pn, lim_24m)),
    como_2a = as.integer(d1_como_2a %in% TRUE), visita15 = as.integer(visita15 %in% TRUE),
    tem24 = as.integer(nasc + lim_24m + 1L <= data_fim))]
  parte <- paste0(arq("analise")[k], ".parte")
  saveRDS(as.data.frame(r), parte, compress = FALSE)
  if (!identical(as.data.frame(r), readRDS(parte)) || !file.rename(parte, arq("analise")[k])) stop("Nao consegui gravar a parte ", k)
}
fazer <- which(!file.exists(arq("analise")))
for (i in seq_along(fazer)) {
  desfechos(fazer[i]); invisible(gc())
  if (i %% 5 == 0 || i == length(fazer)) cat("ETAPA 1 de 2. Procurando a D1 e a D2:", i, "de", length(fazer), "partes\n")
}
an <- rbindlist(lapply(arq("analise"), le))
an[, celula := .GRP, by = .(municipio, mes_nasc)]
an[, `:=`(x = as.integer(grupo > 1L), uf = municipio %/% 10000L)]
an[, regiao := uf %/% 10L]
cat("Criancas na analise:", format(nrow(an), big.mark = ".", decimal.mark = ","), "\n")

# --- 3. Funcoes ---------------------------------------------
relato <- character(0)
mostra <- function(titulo, nome, tab) {
  t <- c("", titulo, capture.output(print(as.data.frame(tab), row.names = FALSE)))
  cat(t, sep = "\n"); cat("\n")
  relato <<- c(relato, t); writeLines(relato, arq_txt)
  fwrite(tab, file.path(dir_tab, paste0("passo17_", nome, ".csv")))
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
nome_grupo <- function(t) t[, grupo := nomes[grupo]][]
dois <- function(d, rotulo) rbind(estima(d, "d1_15", rotulo, "D1 ate 15 meses"),
                                  estima(d[tem24 == 1L], "comp24", rotulo, "D1 e D2 ate 24 meses"))
cat("ETAPA 2 de 2. Comparando os grupos. Esta parte pode demorar...\n")

# --- 4. Resultados ------------------------------------------
a24 <- an[tem24 == 1L]
pc  <- function(v) round(100 * mean(v), 1)
sit <- function(d) d[, .(criancas = .N, nenhuma = pc(d1_24 == 0L), so_uma = pc(d1_24 == 1L & comp24 == 0L), duas = pc(comp24)), keyby = grupo]
mostra("A. Doses validas depois de 1 ano, ate 24 meses (%), sem ajuste", "A_situacao", rbind(
  nome_grupo(sit(a24)), cbind(grupo = "Qualquer dose precoce", sit(copy(a24[x == 1L])[, grupo := 1L])[, -1])))

mostra("B. RESPOSTA PRINCIPAL: com dose precoce x sem dose precoce, mesmo municipio e mes de nascimento", "B_principal", tira(rbind(
  dois(an, "Todas"),
  estima(a24, "d1_24", "Todas", "D1 ate 24 meses"),
  estima(an, "pn15", "Todas", "Pneumo reforco ate 15 meses (controle)"),
  estima(a24, "pn24", "Todas", "Pneumo reforco ate 24 meses (controle)"))))

mostra("C. Por nome da dose precoce no registro, cada um x sem dose precoce", "C_nome", nome_grupo(rbind(
  estima(an, "d1_15", "Todas", "D1 ate 15 meses", "grupo"),
  estima(a24, "comp24", "Todas", "D1 e D2 ate 24 meses", "grupo"),
  estima(an[ano_nasc >= 2024L], "d1_15", "Nascidos desde 2024", "D1 ate 15 meses", "grupo"),
  estima(a24[ano_nasc >= 2024L], "comp24", "Nascidos desde 2024", "D1 e D2 ate 24 meses", "grupo"))))

# Previsao do protocolo, so entre quem teve dose precoce
e1 <- an[tem24 == 1L & ano_nasc <= 2023L & grupo %in% 3:4][, z := as.integer(grupo == 4L)]
e2 <- an[tem24 == 1L & ano_nasc >= 2024L & grupo %in% c(2L, 4L)][, z := as.integer(grupo == 4L)]
mostra("D. TESTE DA PREVISAO: registrada como '1a dose' x outro registro, so criancas com dose precoce", "D_previsao", tira(rbind(
  estima(e1, "comp24", "1a dose x Dose, 2020 a 2023", "D1 e D2 ate 24 meses", "z", "faixa"),
  estima(e1, "d1_24", "1a dose x Dose, 2020 a 2023", "D1 ate 24 meses", "z", "faixa"),
  estima(e1, "pn24", "1a dose x Dose, 2020 a 2023", "Pneumo ate 24 meses (controle)", "z", "faixa"),
  estima(e2, "comp24", "1a dose x Dose zero, desde 2024", "D1 e D2 ate 24 meses", "z", "faixa"),
  estima(e2, "d1_24", "1a dose x Dose zero, desde 2024", "D1 ate 24 meses", "z", "faixa"),
  estima(e2, "pn24", "1a dose x Dose zero, desde 2024", "Pneumo ate 24 meses (controle)", "z", "faixa"))))
rm(e1, e2)

# Sinais de confusao
uma <- a24[d1_24 == 1L & comp24 == 0L]
opo <- a24[d1_24 == 1L & visita15 == 1L][, sem_d2 := 1L - comp24]
mostra("E. Sinais de confusao (%), sem ajuste", "E_sinais", nome_grupo(merge(
  uma[, .(so_uma_dose = .N, anotada_como_2a = pc(como_2a)), keyby = grupo],
  opo[, .(com_visita_apos_D1 = .N, sairam_sem_D2 = pc(sem_d2)), keyby = grupo], by = "grupo")))
mostra("E2. Sinais de confusao, mesmo municipio e mes de nascimento, x sem dose precoce", "E2_sinais_ajustado", nome_grupo(rbind(
  estima(uma, "como_2a", "Com uma so dose", "Anotada como 2a dose", "grupo"),
  estima(opo, "sem_d2", "Com visita apos a D1", "Sem D2 ate 24 meses", "grupo"))))
rm(uma, opo); invisible(gc())

mostra("F. Por regiao", "F_regiao", tira(rbindlist(lapply(1:5, function(r) dois(an[regiao == r], regioes[[r]])))))
mostra("G. Por ano de nascimento", "G_ano", tira(rbindlist(lapply(2020:2025, function(a) {
  d <- an[ano_nasc == a]
  if (any(d$tem24 == 1L)) dois(d, a) else estima(d, "d1_15", a, "D1 ate 15 meses") }))))
mostra("H. Por idade na dose precoce", "H_idade", tira(rbind(
  dois(an[x == 0L | faixa <= 8L], "180 a 269 dias"), dois(an[x == 0L | faixa >= 9L], "270 a 349 dias"))))
mostra("I. Sensibilidade", "I_sensibilidade", tira(rbind(
  dois(an[ano_nasc >= 2021L], "Sem nascidos em 2020"), dois(an[mes_nasc >= 202103L], "Sem nascidos de ago/2020 a fev/2021"),
  dois(an[uf != 35L], "Sem Sao Paulo"), dois(an[uf == 35L], "So Sao Paulo"),
  estima(an, "d1_livre15", "Sem exigir 30 dias", "D1 ate 15 meses"))))

# --- 5. Municipios, para os mapas ---------------------------
mun <- an[, .(criancas = .N, com_precoce = sum(x), d1_15 = sum(d1_15), d1_15_precoce = sum(d1_15 * x),
  criancas24 = sum(tem24), com_precoce24 = sum(x * tem24), comp24 = sum(comp24 * tem24), comp24_precoce = sum(comp24 * tem24 * x)),
  keyby = .(uf, municipio)]
fwrite(mun, file.path(dir_tab, "passo17_J_municipios.csv"))
cel <- mun[, .(municipios = .N, com_30_criancas = sum(criancas >= 30), com_30_precoce = sum(com_precoce >= 30),
               com_30_precoce_24m = sum(com_precoce24 >= 30))]
mostra("J. Municipios que podem aparecer nos mapas", "J_resumo", cel)
cat("\nPronto. Passo 17 terminado. Me avise que eu leio os resultados na sua pasta.\n")
