# ============================================================
# PASSO 7. Abre a D1 e faz as analises do protocolo
#
# ATENCAO: este script mostra o resultado do estudo. As regras abaixo
# foram definidas antes e nao devem mudar depois de ver os numeros.
# Qualquer mudanca precisa ser descrita no artigo, com data e motivo.
#
# Entrada: dados/tratados/doses.rds e coorte.rds (Passo 6)
# Saida:   saidas/tabelas/passo7_*.csv
#          dados/tratados/analise.rds (uma linha por crianca)
# ============================================================

# --- 1. Pacotes ---------------------------------------------
for (p in c("data.table", "fixest", "survival"))
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(data.table)
library(fixest)
library(survival)
setFixest_notes(FALSE)
options(width = 200)

dir_tratados <- file.path("dados", "tratados")
dir_saidas   <- file.path("saidas", "tabelas")
dir.create(dir_saidas, recursive = TRUE, showWarnings = FALSE)
data_fim  <- as.IDate("2026-10-31")
v_sarampo <- c(24L, 36L, 56L)
v_pneumo  <- c(26L, 59L, 106L, 107L)
intervalo <- 30L     # dias minimos entre a dose precoce e a D1
lim_prazo <- 394L    # D1 no prazo
lim_15m   <- 455L    # antes de 456 dias
lim_18m   <- 547L    # antes de 548 dias

# Le um arquivo e trata qualquer aviso de leitura como erro
le <- function(arquivo) tryCatch(readRDS(arquivo),
  warning = function(w) stop("Arquivo danificado: ", basename(arquivo), " (", conditionMessage(w), ")"),
  error   = function(e) stop("Nao consegui ler ", basename(arquivo), " (", conditionMessage(e), ")"))
# Resumo do conteudo, calculado na memoria, para comparar depois de ler
digital <- function(d) paste(c(nrow(d), vapply(c("id", "data", "idade", "vacina", "dose"), function(v)
  sprintf("%.0f", sum((as.numeric(d[[v]]) + 1) * (seq_len(nrow(d)) %% 97), na.rm = TRUE)), "")), collapse = "|")
le_doses <- function() {
  d <- setDT(le(file.path(dir_tratados, "doses.rds")))
  if (!identical(digital(d), readLines(file.path(dir_tratados, "doses_digital.txt"))[1]))
    stop("O arquivo de doses mudou depois de gravado. Rode o Passo 6 de novo.")
  d
}
doses  <- le_doses()
coorte <- setDT(le(file.path(dir_tratados, "coorte.rds")))
cat("Arquivos de entrada integros.\n")

# --- 2. Desfechos -------------------------------------------
apos <- doses[idade >= 1L & id %in% coorte$id, .(id, data, vacina)]
rm(doses); invisible(gc())
apos <- apos[coorte[, .(id, nasc, data_precoce)], on = "id", nomatch = NULL]
apos[, dias := as.integer(data - nasc)]

sar  <- apos[vacina %in% v_sarampo]
d1   <- sar[is.na(data_precoce) | data - data_precoce >= intervalo, .(dias_d1 = min(dias)), by = id]
d1b  <- sar[is.na(data_precoce) | data > data_precoce, .(dias_d1_livre = min(dias)), by = id]
pn   <- apos[vacina %in% v_pneumo, .(dias_pneumo = min(dias)), by = id]
vis  <- apos[!vacina %in% v_sarampo, .(visita_apos_12m = TRUE), by = id]
for (x in list(d1, d1b, pn, vis)) coorte <- merge(coorte, x, by = "id", all.x = TRUE)
rm(sar, d1, d1b, pn, vis, apos); invisible(gc())

ate <- function(x, limite) as.integer(!is.na(x) & x <= limite)
coorte[, `:=`(
  y15     = ate(dias_d1, lim_15m),
  y_prazo = ate(dias_d1, lim_prazo),
  y18     = ate(dias_d1, lim_18m),
  y_livre = ate(dias_d1_livre, lim_15m),
  y_pneumo = ate(dias_pneumo, lim_15m),
  tem_18m = nasc + 548L <= data_fim,
  x       = as.integer(precoce),
  mes     = format(nasc, "%Y-%m"),
  sexo2   = fifelse(is.na(sexo), "sem", as.character(sexo)),
  doses6  = factor(pmin(doses_ate_6m, 15L)),
  raca2   = fifelse(is.na(raca) | grepl("SEM INF|IGNOR", raca), "SEM INFORMACAO", as.character(raca)))]
coorte[, celula := .GRP, by = .(municipio, mes)]
coorte[is.na(visita_apos_12m), visita_apos_12m := FALSE]
saveRDS(coorte, file.path(dir_tratados, "analise.rds"))

# Registro da data em que a D1 foi aberta
if (!any(grepl("D1 aberta", if (file.exists("LEIAME.md")) readLines("LEIAME.md", warn = FALSE) else "")))
  cat("\n- ", format(Sys.time(), "%d/%m/%Y %H:%M"), ": D1 aberta pelo script 07_analise_d1.R (codigo ",
      substr(tools::md5sum("scripts/07_analise_d1.R"), 1, 8), ").\n", sep = "", file = "LEIAME.md", append = TRUE)

# --- 3. Funcoes de analise ----------------------------------
ordem  <- c("AP", "RR", "PA", "PR", "SC")
ajuste <- "sexo2 + penta1_90d + vacina_nascer"

# Uma linha com risco relativo e diferenca em pontos percentuais
estima <- function(d, y, nome, fe = "celula + doses6", extra = "") {
  f  <- as.formula(paste(y, "~ x +", ajuste, extra, "|", fe))
  m1 <- tryCatch(fepois(f, d, cluster = ~municipio), error = function(e) NULL)
  m2 <- tryCatch(feols(f,  d, cluster = ~municipio), error = function(e) NULL)
  gl <- max(uniqueN(d$municipio) - 1L, 1L)       # correcao para poucos municipios
  t  <- qt(0.975, gl)
  pega <- function(m) if (is.null(m)) c(NA, NA) else c(coef(m)[["x"]], se(m)[["x"]])
  a <- pega(m1); b <- pega(m2) * 100
  data.table(analise = nome, com_dose = sum(d$x), comparacao = sum(1 - d$x),
             pct_com_dose   = round(100 * mean(d[[y]][d$x == 1]), 1),
             pct_comparacao = round(100 * mean(d[[y]][d$x == 0]), 1),
             RR = round(exp(a[1]), 3), RR_inf = round(exp(a[1] - t * a[2]), 3),
             RR_sup = round(exp(a[1] + t * a[2]), 3),
             dif_pp = round(b[1], 2), dif_inf = round(b[1] - t * b[2], 2),
             dif_sup = round(b[1] + t * b[2], 2))
}
mostra <- function(titulo, tab) { cat("\n", titulo, "\n", sep = ""); print(as.data.frame(tab)) }

# --- 4. A: proporcoes brutas --------------------------------
bruta <- function(d) d[, .(criancas = .N,
  D1_no_prazo = round(100 * mean(y_prazo), 1), D1_15m = round(100 * mean(y15), 1),
  D1_18m = round(100 * mean(y18[tem_18m]), 1), pneumo_15m = round(100 * mean(y_pneumo), 1)), keyby = grupo]
tab_a <- rbind(cbind(uf = "Total", bruta(coorte)),
               rbindlist(lapply(ordem, function(u) cbind(uf = u, bruta(coorte[uf == u])))))
mostra("A. Proporcoes brutas (%)", tab_a)

# --- 5. B: analise principal e secundarias ------------------
tab_b <- rbind(
  estima(coorte, "y15", "PRINCIPAL: D1 ate 15 meses"),
  estima(coorte, "y_prazo", "D1 no prazo (ate 394 dias)"),
  estima(coorte, "y_pneumo", "Controle negativo: pneumo ate 15 meses"))
mostra("B. Analise principal, secundaria e controle negativo", tab_b)

# D1 comparada com a pneumo, na mesma crianca (razao dos riscos relativos)
longo <- rbind(coorte[, .(municipio, celula, doses6, sexo2, penta1_90d, vacina_nascer, x, y = y15, sar = 1L)],
               coorte[, .(municipio, celula, doses6, sexo2, penta1_90d, vacina_nascer, x, y = y_pneumo, sar = 0L)])
m <- fepois(y ~ x + x:sar + sar:(sexo2 + penta1_90d + vacina_nascer) + sexo2 + penta1_90d + vacina_nascer |
              celula^sar + doses6^sar, longo, cluster = ~municipio)
k <- grep("^x:sar$|^sar:x$", names(coef(m))); z <- c(coef(m)[[k]], se(m)[[k]])
tab_c <- data.table(medida = "RR da D1 dividido pelo RR da pneumo",
                    razao = round(exp(z[1]), 3), inf = round(exp(z[1] - 1.96 * z[2]), 3),
                    sup = round(exp(z[1] + 1.96 * z[2]), 3))
rm(longo, m); invisible(gc())
mostra("C. A D1 mudou mais ou menos que a pneumo?", tab_c)

# --- 6. D: por estado, idade na dose e penta ----------------
tab_d <- rbind(
  rbindlist(lapply(ordem, function(u) estima(coorte[uf == u], "y15", paste("Estado:", u)))),
  estima(coorte[is.na(dias_precoce) | dias_precoce <= 273L], "y15", "Dose aos 6 a 8 meses"),
  estima(coorte[is.na(dias_precoce) | dias_precoce >= 274L], "y15", "Dose aos 9 a 11 meses"),
  estima(coorte[penta1_90d == TRUE],  "y15", "Primeira penta ate 90 dias"),
  estima(coorte[penta1_90d == FALSE], "y15", "Primeira penta atrasada ou ausente"))
mostra("D. D1 ate 15 meses por subgrupo (exploratoria)", tab_d)

# --- 7. E: analises de sensibilidade ------------------------
# S3: comparacao vacinada no mesmo municipio, mes e faixa de idade
doses <- le_doses()
v <- doses[id %in% coorte[x == 0L, id] & !vacina %in% v_sarampo, .(id, data)]
rm(doses); invisible(gc())
v <- v[coorte[x == 0L, .(id, nasc)], on = "id", nomatch = NULL]
v[, dias := as.integer(data - nasc)]
v <- v[dias >= 180L & dias <= 349L, .(id, mes_visita = format(data, "%Y-%m"), faixa = dias %/% 30L)]
v <- unique(v)
e <- coorte[x == 1L, .(id, mes_visita = format(data_precoce, "%Y-%m"), faixa = dias_precoce %/% 30L)]
s3 <- merge(rbind(v, e), coorte, by = "id")
s3[, celula := .GRP, by = .(municipio, mes_visita, faixa)]
s3 <- s3[celula %in% s3[x == 1L, unique(celula)]]
rm(v, e)

tab_e <- rbind(
  estima(coorte[x == 0L | codigo57], "y15", "1. So codigo 57"),
  estima(coorte[vacina_nascer == TRUE], "y15", "2. So com vacina ao nascer"),
  estima(s3, "y15", "3. Vacinados no mesmo municipio, mes e idade*"),
  estima(coorte[is.na(dias_precoce) | dias_precoce < 335L], "y15", "4. Sem dose a partir de 335 dias"),
  estima(coorte[visita_apos_12m == TRUE], "y15", "5. So com outra vacina apos 12 meses"),
  estima(coorte[tem_18m == TRUE], "y18", "6. D1 ate 18 meses"),
  estima(coorte, "y15", "7. Municipio e mes separados", fe = "municipio + mes + doses6"),
  estima(coorte, "y15", "8. Com ajuste por raca/cor", fe = "celula + doses6 + raca2"),
  estima(coorte, "y_livre", "9. Sem exigir 30 dias de intervalo"))
rm(s3); invisible(gc())
mostra("E. Analises de sensibilidade", tab_e)
cat("* Na analise 3, a mesma crianca da comparacao pode entrar mais de uma vez.\n")

# --- 8. F: quando a D1 acontece -----------------------------
# Comparacao com o mesmo peso de municipio e mes que o grupo com dose
coorte[, `:=`(n1 = sum(x), n0 = sum(1L - x)), by = celula]
par <- coorte[n1 > 0 & n0 > 0]
par[, peso := fifelse(x == 1L, 1, n1 / n0)]
idades <- c(365L, 379L, 394L, 409L, 424L, 439L, 455L)
tab_f <- rbindlist(lapply(idades, function(i) par[, .(ate_dias = i,
  com_dose   = round(100 * weighted.mean(ate(dias_d1, i)[x == 1L], peso[x == 1L]), 1),
  comparacao = round(100 * weighted.mean(ate(dias_d1, i)[x == 0L], peso[x == 0L]), 1))]))
tab_f[, diferenca := round(com_dose - comparacao, 1)]
mostra("F. D1 acumulada (%), comparacao no mesmo municipio e mes", tab_f)

# Cox por periodo, dentro de municipio e mes de nascimento
par[, `:=`(tempo = pmin(fifelse(is.na(dias_d1), 9999L, pmax(dias_d1, 366L)), as.integer(data_fim - nasc)))]
par[, evento := as.integer(!is.na(dias_d1) & pmax(dias_d1, 366L) <= as.integer(data_fim - nasc))]
cox <- function(ini, fim, nome) {
  d <- par[tempo > ini]
  d[, `:=`(t = pmin(tempo, fim) - ini, ev = as.integer(evento == 1L & tempo <= fim))]
  m <- coxph(Surv(t, ev) ~ x + sexo2 + penta1_90d + vacina_nascer + doses_ate_6m +
               strata(celula) + cluster(municipio), data = d)
  s <- summary(m)$coefficients["x", ]
  data.table(periodo = nome, em_risco = nrow(d), D1 = sum(d$ev), HR = round(exp(s[["coef"]]), 3),
             inf = round(exp(s[["coef"]] - 1.96 * s[["robust se"]]), 3),
             sup = round(exp(s[["coef"]] + 1.96 * s[["robust se"]]), 3))
}
tab_g <- rbind(cox(365L, 455L, "12 a 15 meses (todo o periodo)"),
               cox(365L, 394L, "Primeiros 30 dias"),
               cox(394L, 455L, "De 13 a 15 meses, quem ainda nao tinha D1"))
mostra("G. Velocidade da D1 (Cox)", tab_g)

# --- 9. Salva -----------------------------------------------
tabelas <- list(A_brutas = tab_a, B_principal = tab_b, C_razao = tab_c, D_subgrupos = tab_d,
                E_sensibilidade = tab_e, F_acumulada = tab_f, G_cox = tab_g)
cat("\nCONFERENCIA com a rodada anterior (maior diferenca em cada tabela)\n")
for (nome in names(tabelas)) {
  arq <- file.path(dir_saidas, paste0("passo7_", nome, ".csv"))
  if (file.exists(arq)) {
    ant <- fread(arq); num <- names(ant)[vapply(ant, is.numeric, logical(1))]
    dif <- if (nrow(ant) == nrow(tabelas[[nome]]))
      max(abs(as.matrix(ant[, ..num]) - as.matrix(tabelas[[nome]][, ..num])), na.rm = TRUE) else NA
    cat(sprintf("  %-16s %s\n", nome, format(dif)))
    file.copy(arq, sub("passo7_", "passo7_rodada1_", arq), overwrite = FALSE)
  }
  fwrite(tabelas[[nome]], arq)
}
cat("\nPronto. Me mande as tabelas de A a G.\n")
