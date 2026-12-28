# ============================================================
# PASSO 9. A idade na dose precoce muda o resultado?
#
# ANALISE POSTERIOR: nao estava no protocolo. Foi decidida em 28/12/2026,
# depois de ver que a D1 caiu em quem tomou a dose dos 9 aos 11 meses.
# O artigo precisa dizer isso.
#
# Compara criancas vacinadas no mesmo municipio, mes e faixa de idade
# (30 dias): umas receberam a dose precoce, outras receberam outra vacina.
# ============================================================
for (p in c("data.table", "fixest", "ggplot2"))
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(data.table)
library(fixest)
library(ggplot2)
setFixest_notes(FALSE)
options(width = 200)
dir_tratados <- file.path("dados", "tratados")
dir_tab <- file.path("saidas", "tabelas")
dir_fig <- file.path("saidas", "figuras")
dir.create(dir_fig, recursive = TRUE, showWarnings = FALSE)
v_sarampo <- c(24L, 36L, 56L)

le <- function(arquivo) tryCatch(readRDS(arquivo),
  warning = function(w) stop("Arquivo danificado: ", basename(arquivo)),
  error   = function(e) stop("Nao consegui ler ", basename(arquivo)))
an    <- setDT(le(file.path(dir_tratados, "analise.rds")))
doses <- setDT(le(file.path(dir_tratados, "doses.rds")))

# --- 1. Comparacao por visita -------------------------------
v <- doses[id %in% an[x == 0L, id] & !vacina %in% v_sarampo, .(id, data)]
v <- v[an[x == 0L, .(id, nasc)], on = "id", nomatch = NULL]
v[, dias := as.integer(data - nasc)]
v <- unique(v[dias >= 180L & dias <= 349L, .(id, mes_visita = format(data, "%Y-%m"), faixa = dias %/% 30L)])
e <- an[x == 1L, .(id, mes_visita = format(data_precoce, "%Y-%m"), faixa = dias_precoce %/% 30L)]
s <- merge(rbind(v, e), an, by = "id")
s[, celula := .GRP, by = .(municipio, mes_visita, faixa)]
s <- s[celula %in% s[x == 1L, unique(celula)]]
s[, `:=`(menos_pneumo = y15 - y_pneumo, idade = fifelse(faixa <= 8L, "180 a 269 dias", "270 a 349 dias"))]
rm(v, e); invisible(gc())

# Diferenca ajustada em pontos percentuais
dif <- function(d, y, nome) {
  f <- as.formula(paste(y, "~ x + sexo2 + penta1_90d + vacina_nascer | celula + doses6"))
  m <- tryCatch(feols(f, d, cluster = ~municipio), error = function(e) NULL)
  r <- if (is.null(m) || !"x" %in% names(coef(m))) c(NA, NA) else 100 * c(coef(m)[["x"]], se(m)[["x"]])
  t <- qt(0.975, max(uniqueN(d$municipio) - 1L, 1L))
  data.table(medida = nome, com_dose = sum(d$x), pct_com_dose = round(100 * mean(d[[y]][d$x == 1L]), 1),
             pct_comparacao = round(100 * mean(d[[y]][d$x == 0L]), 1),
             dif_pp = round(r[1], 2), inf = round(r[1] - t * r[2], 2), sup = round(r[1] + t * r[2], 2))
}
bloco <- function(d, rotulo) cbind(grupo = rotulo, rbind(
  dif(d, "y_prazo", "D1 no prazo"), dif(d, "y15", "D1 ate 15 meses"),
  dif(d, "y_livre", "D1 ate 15 meses, sem exigir 30 dias"),
  dif(d[tem_18m == TRUE], "y18", "D1 ate 18 meses"),
  dif(d, "y_pneumo", "Pneumo ate 15 meses"),
  dif(d, "menos_pneumo", "D1 menos pneumo (15 meses)")))
mostra <- function(titulo, tab) { cat("\n", titulo, "\n", sep = ""); print(as.data.frame(tab)) }

# --- 2. A: por faixa de idade na dose -----------------------
tab_a <- rbind(bloco(s[idade == "180 a 269 dias"], "180 a 269 dias"),
               bloco(s[idade == "270 a 349 dias"], "270 a 349 dias"))
mostra("A. Diferencas por idade na dose", tab_a)

# --- 3. B: de 30 em 30 dias ---------------------------------
nomes <- c("6" = "180-209", "7" = "210-239", "8" = "240-269", "9" = "270-299", "10" = "300-329", "11" = "330-349")
tab_b <- rbindlist(lapply(6:11, function(k) { d <- s[faixa == k]
  cbind(dias = nomes[[as.character(k)]], rbind(dif(d, "y15", "D1 ate 15 meses"),
    dif(d[tem_18m == TRUE], "y18", "D1 ate 18 meses"), dif(d, "y_pneumo", "Pneumo ate 15 meses")))}))
mostra("B. Diferencas de 30 em 30 dias", tab_b)

# --- 4. C: dose de 270 a 349 dias, por registro e estado ----
t9 <- s[idade == "270 a 349 dias"]
umc <- function(d, rotulo) cbind(grupo = rotulo, rbind(dif(d, "y15", "D1 ate 15 meses"),
  dif(d[tem_18m == TRUE], "y18", "D1 ate 18 meses"), dif(d, "y_pneumo", "Pneumo ate 15 meses")))
tab_c <- rbind(umc(t9[x == 0L | codigo57], "Registrada como dose zero (57)"),
               umc(t9[x == 0L | !codigo57], "Registrada com outro nome"),
               rbindlist(lapply(c("AP", "RR", "PA", "PR", "SC"), function(u) umc(t9[uf == u], paste("Estado:", u)))))
mostra("C. Dose de 270 a 349 dias, por registro e por estado", tab_c)

# --- 5. D: qual vacina e qual nome teve a primeira dose apos 1 ano
pri <- doses[idade >= 1L & vacina %in% v_sarampo & id %in% an$id, .(id, data, vacina, dose)]
setorder(pri, id, data)
pri <- unique(pri, by = "id")
pri <- merge(pri, an[, .(id, nasc, x, dias_precoce)], by = "id")
pri[, grupo := fcase(x == 0L, "Comparacao", dias_precoce <= 269L, "Dose 180 a 269 dias", default = "Dose 270 a 349 dias")]
pri[, nome := fcase(vacina == 56L, "Tetraviral", dose == 1L, "Triplice/dupla: 1a dose",
                    dose == 2L, "Triplice/dupla: 2a dose", default = "Triplice/dupla: outro nome")]
tab_d <- dcast(pri[, .N, by = .(grupo, nome)][, pct := round(100 * N / sum(N), 1), by = grupo],
               nome ~ grupo, value.var = "pct", fill = 0)
mostra("D. Como foi registrada a primeira dose contra sarampo apos 1 ano (%)", tab_d)
rm(doses, pri); invisible(gc())

# --- 6. Figura 3 --------------------------------------------
cores <- c("D1 até 15 meses" = "#2a78d6", "Pneumo até 15 meses (controle)" = "#eb6834")
fg <- tab_b[medida != "D1 ate 18 meses" & !is.na(dif_pp)]
fg[, serie := factor(fifelse(medida == "D1 ate 15 meses", names(cores)[1], names(cores)[2]), levels = names(cores))]
fg[, dias := factor(dias, levels = nomes)]
pos <- position_dodge(width = 0.45)
fig3 <- ggplot(fg, aes(dias, dif_pp, colour = serie, shape = serie)) +
  geom_hline(yintercept = 0, colour = "#52514e", linewidth = 0.4) +
  geom_linerange(aes(ymin = inf, ymax = sup), position = pos, linewidth = 0.8) +
  geom_point(position = pos, size = 2.8) +
  scale_colour_manual(values = cores) + scale_shape_manual(values = c(16, 17)) +
  labs(x = "Idade na dose precoce (dias)", y = "Diferença ajustada (pontos percentuais)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#e1e0d9", linewidth = 0.3),
        axis.text = element_text(colour = "#52514e"), axis.title = element_text(colour = "#52514e"),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(dir_fig, "figura3_idade_na_dose.png"), fig3, width = 17, height = 11, units = "cm", dpi = 300)

tabelas <- list(A_idade = tab_a, B_30dias = tab_b, C_registro_uf = tab_c, D_primeira_dose = tab_d)
for (n in names(tabelas)) fwrite(tabelas[[n]], file.path(dir_tab, paste0("passo9_", n, ".csv")))
cat("\nPronto. Passo 9 terminado.\n")
