# ============================================================
# PASSO 12. Segunda dose (D2) ate os 18 meses
#
# Definicoes escritas ANTES de olhar a D2 (28/12/2026):
# - D1 valida: a mesma do Passo 7.
# - D2 valida: vacina contra sarampo pelo menos 30 dias depois da D1 valida.
# - Desfecho: duas doses validas ate 547 dias (18 meses), so em criancas com
#   18 meses completos ate 31/10/2026. A dose precoce NAO conta.
# - Sensibilidade: ate 730 dias, em criancas com 24 meses completos.
# - Mesmos modelos e grupos das Tabelas 2 e 3. Nenhum subgrupo novo.
# - Se o registro com outro nome faz o servico contar a dose precoce como D1,
#   essas criancas devem ter menos D2 e, com mais frequencia, uma unica dose
#   apos 1 ano anotada como "2a dose".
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
data_fim  <- as.IDate("2026-10-31")
v_sarampo <- c(24L, 36L, 56L)

le <- function(arquivo) tryCatch(readRDS(arquivo),
  warning = function(w) stop("Arquivo danificado: ", basename(arquivo)),
  error   = function(e) stop("Nao consegui ler ", basename(arquivo)))
an    <- setDT(le(file.path(dir_tratados, "analise.rds")))
doses <- setDT(le(file.path(dir_tratados, "doses.rds")))[id %in% an$id]
mostra <- function(titulo, tab) { cat("\n", titulo, "\n", sep = ""); print(as.data.frame(tab)) }

# --- 1. D2 valida -------------------------------------------
sar <- doses[idade >= 1L & vacina %in% v_sarampo, .(id, data, vacina, dose)]
sar <- sar[an[!is.na(dias_d1), .(id, nasc, data_d1 = nasc + dias_d1)], on = "id", nomatch = NULL]
d2  <- sar[data - data_d1 >= 30L, .(dias_d2 = as.integer(min(data - nasc))), by = id]
an  <- merge(an, d2, by = "id", all.x = TRUE)
ate <- function(x, limite) as.integer(!is.na(x) & x <= limite)
an[, `:=`(d2_18 = ate(dias_d2, 547L), d2_24 = ate(dias_d2, 730L), pneumo18 = ate(dias_pneumo, 547L),
          tem_24m = nasc + 731L <= data_fim)]

# --- 2. Modelos ---------------------------------------------
linha <- function(d, y, grupo, medida) {
  t  <- qt(0.975, max(uniqueN(d$municipio) - 1L, 1L))
  f  <- as.formula(paste(y, "~ x + sexo2 + penta1_90d + vacina_nascer | celula + doses6"))
  ic <- function(m) if (is.null(m) || !"x" %in% names(coef(m))) rep(NA_real_, 3) else
    coef(m)[["x"]] + c(0, -1, 1) * t * se(m)[["x"]]
  dp <- 100 * ic(tryCatch(feols(f, d, cluster = ~municipio), error = function(e) NULL))
  rr <- exp(ic(tryCatch(fepois(f, d, cluster = ~municipio), error = function(e) NULL)))
  data.table(grupo, medida, com_dose = sum(d$x), comparacao = sum(d$x == 0L),
             pct_com_dose = round(100 * mean(d[[y]][d$x == 1L]), 1), pct_comparacao = round(100 * mean(d[[y]][d$x == 0L]), 1),
             RR = round(rr[1], 4), RR_inf = round(rr[2], 4), RR_sup = round(rr[3], 4),
             dif_pp = round(dp[1], 2), inf = round(dp[2], 2), sup = round(dp[3], 2))
}
b18 <- an[tem_18m == TRUE]
tab_a <- rbind(
  linha(b18, "d2_18", "Todas", "D2 ate 18 meses"),
  linha(b18, "pneumo18", "Todas", "Pneumo ate 18 meses"),
  linha(b18[y15 == 1L], "d2_18", "Com D1 ate 15 meses", "D2 ate 18 meses"),
  linha(an[tem_24m == TRUE], "d2_24", "Todas, 24 meses completos", "D2 ate 24 meses"))
mostra("A. Segunda dose, comparacao no mesmo municipio e mes de nascimento", tab_a)

# --- 3. Comparacao por visita (como na Tabela 3) ------------
v <- doses[id %in% b18[x == 0L, id] & !vacina %in% v_sarampo, .(id, data)]
v <- v[b18[x == 0L, .(id, nasc)], on = "id", nomatch = NULL]
v[, dias := as.integer(data - nasc)]
v <- unique(v[dias >= 180L & dias <= 349L, .(id, mes_visita = format(data, "%Y-%m"), faixa = dias %/% 30L)])
e <- b18[x == 1L, .(id, mes_visita = format(data_precoce, "%Y-%m"), faixa = dias_precoce %/% 30L)]
s <- merge(rbind(v, e), b18, by = "id")
s[, celula := .GRP, by = .(municipio, mes_visita, faixa)]
s <- s[celula %in% s[x == 1L, unique(celula)]]
rm(v, e); invisible(gc())
velho <- s[faixa >= 9L]
tab_b <- rbind(
  linha(s[faixa <= 8L], "d2_18", "180 a 269 dias", "D2 ate 18 meses"),
  linha(velho, "d2_18", "270 a 349 dias", "D2 ate 18 meses"),
  linha(velho[x == 0L | codigo57], "d2_18", "270 a 349, dose zero", "D2 ate 18 meses"),
  linha(velho[x == 0L | !codigo57], "d2_18", "270 a 349, outro nome", "D2 ate 18 meses"))
mostra("B. Segunda dose, comparacao por visita", tab_b)
rm(s, velho); invisible(gc())

# --- 4. Uma so dose apos 1 ano: como foi anotada? -----------
b18[, g := fcase(x == 0L, "Comparacao", dias_precoce <= 269L & codigo57, "180 a 269, dose zero",
                 dias_precoce <= 269L, "180 a 269, outro nome", codigo57, "270 a 349, dose zero",
                 default = "270 a 349, outro nome")]
nome <- sar[data == data_d1, .(anotada_d2 = any(dose == 2L, na.rm = TRUE) & !any(dose == 1L, na.rm = TRUE)), by = id]
b18 <- merge(b18, nome, by = "id", all.x = TRUE)
b18[, so_uma := !is.na(dias_d1) & dias_d1 <= 547L & d2_18 == 0L]
tab_c <- b18[, .(criancas = .N,
  pct_nenhuma  = round(100 * mean(is.na(dias_d1) | dias_d1 > 547L), 1),
  pct_so_uma   = round(100 * mean(so_uma), 1),
  pct_duas     = round(100 * mean(d2_18), 1),
  n_uma_como_d2   = sum(so_uma & anotada_d2 %in% TRUE),
  pct_uma_como_d2 = round(100 * mean(anotada_d2[so_uma] %in% TRUE), 1)), keyby = g]
mostra("C. Doses validas apos 1 ano, ate 18 meses", tab_c)
cat("pct_uma_como_d2: entre as que tem so uma dose, quantas estao anotadas como 2a dose\n")

tabelas <- list(A_total = tab_a, B_visita = tab_b, C_numero_doses = tab_c)
for (n in names(tabelas)) fwrite(tabelas[[n]], file.path(dir_tab, paste0("passo12_", n, ".csv")))
cat("\nPronto. Passo 12 terminado.\n")
