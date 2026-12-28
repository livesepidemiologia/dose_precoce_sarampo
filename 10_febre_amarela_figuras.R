# ============================================================
# PASSO 10. Ultimas conferencias e figuras em PDF para a revista
#
# A. Risco relativo principal com mais casas decimais
# B. Pneumo ate 18 meses (controle negativo que faltava)
# C e D. A febre amarela explica o atraso da D1?
#    Em menores de 2 anos, a triplice viral e a febre amarela tem intervalo
#    recomendado de 30 dias. Quem tomou a dose precoce perto dos 9 meses
#    pode ter adiado a febre amarela e, por isso, a D1.
# B, C e D sao ANALISES POSTERIORES, decididas em 28/12/2026.
# E. Figuras 1, 2 e suplementar 1 em PDF
#
# Nao altera nenhum resultado anterior.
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
v_pneumo  <- c(26L, 59L, 106L, 107L)
v_fa      <- 14L                       # febre amarela

le <- function(arquivo) tryCatch(readRDS(arquivo),
  warning = function(w) stop("Arquivo danificado: ", basename(arquivo)),
  error   = function(e) stop("Nao consegui ler ", basename(arquivo)))
an    <- setDT(le(file.path(dir_tratados, "analise.rds")))
doses <- setDT(le(file.path(dir_tratados, "doses.rds")))
mostra <- function(titulo, tab) { cat("\n", titulo, "\n", sep = ""); print(as.data.frame(tab)) }

# --- 1. A: risco relativo principal -------------------------
m  <- fepois(y15 ~ x + sexo2 + penta1_90d + vacina_nascer | celula + doses6, an, cluster = ~municipio)
tq <- qt(0.975, uniqueN(an$municipio) - 1L)
b  <- coef(m)[["x"]]; ep <- se(m)[["x"]]
tab_a <- data.table(medida = "RR da D1 ate 15 meses", RR = sprintf("%.5f", exp(b)),
                    inf = sprintf("%.5f", exp(b - tq * ep)), sup = sprintf("%.5f", exp(b + tq * ep)))
mostra("A. Risco relativo principal, com 5 casas", tab_a)

# --- 2. Primeira febre amarela e pneumo ate 18 meses --------
fa <- doses[vacina == v_fa & id %in% an$id, .(data_fa = min(data)), by = id]
an <- merge(an, fa, by = "id", all.x = TRUE)
an[, `:=`(dias_fa = as.integer(data_fa - nasc),
          y_pneumo18 = as.integer(!is.na(dias_pneumo) & dias_pneumo <= 547L))]
# Febre amarela no periodo que empurra a D1 para depois dos 12 meses
an[, fa_tarde := as.integer(!is.na(dias_fa) & dias_fa >= 336L & dias_fa <= 455L)]

# --- 3. Comparacao por visita -------------------------------
v <- doses[id %in% an[x == 0L, id] & !vacina %in% v_sarampo, .(id, data, vacina)]
rm(doses); invisible(gc())
v <- v[an[x == 0L, .(id, nasc)], on = "id", nomatch = NULL]
v[, dias := as.integer(data - nasc)]
v <- v[dias >= 180L & dias <= 349L,
       .(visita_fa = any(vacina == v_fa)), by = .(id, mes_visita = format(data, "%Y-%m"), faixa = dias %/% 30L)]
e <- an[x == 1L, .(id, visita_fa = NA, mes_visita = format(data_precoce, "%Y-%m"), faixa = dias_precoce %/% 30L)]
s <- merge(rbind(v, e, use.names = TRUE), an, by = "id")
s[, celula := .GRP, by = .(municipio, mes_visita, faixa)]
s <- s[celula %in% s[x == 1L, unique(celula)]]
rm(v, e); invisible(gc())
s[, idade := fifelse(faixa <= 8L, "180 a 269 dias", "270 a 349 dias")]

# Diferenca ajustada em pontos percentuais
dif <- function(d, y, nome) {
  d <- d[celula %in% intersect(d[x == 1L, unique(celula)], d[x == 0L, unique(celula)])]
  if (nrow(d) == 0L) return(data.table(medida = nome, com_dose = 0L, visitas_comparacao = 0L, pct_com_dose = NA_real_,
                                       pct_comparacao = NA_real_, dif_pp = NA_real_, inf = NA_real_, sup = NA_real_))
  f <- as.formula(paste(y, "~ x + sexo2 + penta1_90d + vacina_nascer | celula + doses6"))
  m <- tryCatch(feols(f, d, cluster = ~municipio), error = function(e) NULL)
  r <- if (is.null(m) || !"x" %in% names(coef(m))) c(NA, NA) else 100 * c(coef(m)[["x"]], se(m)[["x"]])
  t <- qt(0.975, max(uniqueN(d$municipio) - 1L, 1L))
  data.table(medida = nome, com_dose = sum(d$x), visitas_comparacao = sum(d$x == 0L),
             pct_com_dose = round(100 * mean(d[[y]][d$x == 1L]), 1),
             pct_comparacao = round(100 * mean(d[[y]][d$x == 0L]), 1),
             dif_pp = round(r[1], 2), inf = round(r[1] - t * r[2], 2), sup = round(r[1] + t * r[2], 2))
}
grupo <- function(d, rotulo, ...) cbind(grupo = rotulo, rbind(...))

# --- 4. B: pneumo ate 18 meses ------------------------------
dois <- function(d, rotulo) cbind(grupo = rotulo, rbind(
  dif(d[tem_18m == TRUE], "y18", "D1 ate 18 meses"),
  dif(d[tem_18m == TRUE], "y_pneumo18", "Pneumo ate 18 meses")))
velho <- s[idade == "270 a 349 dias"]
tab_b <- rbind(dois(s[idade == "180 a 269 dias"], "180 a 269 dias"), dois(velho, "270 a 349 dias"),
               dois(velho[x == 0L | codigo57], "270 a 349, dose zero"),
               dois(velho[x == 0L | !codigo57], "270 a 349, outro nome"))
mostra("B. D1 e pneumo ate 18 meses", tab_b)

# --- 5. C: quando foi a febre amarela -----------------------
corte <- c(-Inf, 269, 299, 335, 364, 394, 455, Inf)
rot   <- c("antes de 270 dias", "270 a 299", "300 a 335", "336 a 364", "365 a 394", "395 a 455", "depois de 455")
an[, momento_fa := fifelse(is.na(dias_fa), "sem registro", as.character(cut(dias_fa, corte, rot)))]
an[, g := fcase(x == 0L, "Comparacao", dias_precoce <= 269L, "Dose 180 a 269", default = "Dose 270 a 349")]
tab_c <- dcast(an[, .N, by = .(g, momento_fa)][, pct := round(100 * N / sum(N), 1), by = g],
               momento_fa ~ g, value.var = "pct", fill = 0)
tab_c <- tab_c[match(c(rot, "sem registro"), momento_fa)][!is.na(momento_fa)]
mostra("C. Idade na primeira febre amarela (%)", tab_c)
int <- an[x == 1L & !is.na(data_fa), as.integer(data_fa - data_precoce)]
gi  <- an[x == 1L & !is.na(data_fa), g]
tab_c2 <- data.table(grupo = gi, dif = int)[, .(criancas = .N,
  pct_fa_antes = round(100 * mean(dif < 0L), 1), pct_mesmo_dia = round(100 * mean(dif == 0L), 1),
  pct_1_a_29_dias_depois = round(100 * mean(dif %between% c(1L, 29L)), 1),
  pct_30_dias_ou_mais_depois = round(100 * mean(dif >= 30L), 1)), keyby = grupo]
mostra("C2. Febre amarela em relacao a dose precoce (%)", tab_c2)

# --- 6. D: a febre amarela explica o atraso? ----------------
# "Sem FA de 336 a 455 dias" usa informacao posterior a dose: serve so para
# descrever o caminho, nao para estimar efeito.
tres <- function(d, rotulo) cbind(grupo = rotulo, rbind(
  dif(d, "y15", "D1 ate 15 meses"), dif(d, "y_pneumo", "Pneumo ate 15 meses")))
tab_d <- rbind(
  cbind(grupo = "Todas, 180 a 269", dif(s[idade == "180 a 269 dias"], "fa_tarde", "Febre amarela de 336 a 455 dias")),
  cbind(grupo = "Todas, 270 a 349", dif(velho, "fa_tarde", "Febre amarela de 336 a 455 dias")),
  tres(velho, "Todas, 270 a 349"),
  tres(velho[x == 1L | visita_fa == TRUE],  "Comparacao em visita de febre amarela"),
  tres(velho[x == 1L | visita_fa == FALSE], "Comparacao em visita sem febre amarela"),
  tres(velho[fa_tarde == 0L], "Sem febre amarela de 336 a 455 dias"),
  tres(velho[fa_tarde == 1L], "Com febre amarela de 336 a 455 dias"))
mostra("D. Dose de 270 a 349 dias e febre amarela", tab_d)

tabelas <- list(A_rr = tab_a, B_pneumo18 = tab_b, C_idade_fa = tab_c, C2_intervalo_fa = tab_c2, D_fa_atraso = tab_d)
for (n in names(tabelas)) fwrite(tabelas[[n]], file.path(dir_tab, paste0("passo10_", n, ".csv")))
rm(s, velho); invisible(gc())

# --- 7. E: figuras em PDF -----------------------------------
virgula <- function(x, casas = 1) formatC(round(x, casas) + 0, format = "f", digits = casas, decimal.mark = ",")
cores <- c("Com dose precoce" = "#2a78d6", "Comparação" = "#eb6834")
tinta <- "#0b0b0b"; tinta2 <- "#52514e"; grade <- "#e1e0d9"
tema <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = grade, linewidth = 0.3),
        axis.text = element_text(colour = tinta2), axis.title = element_text(colour = tinta2),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
salva <- function(nome, fig, larg, alt) {
  ggsave(file.path(dir_fig, paste0(nome, ".pdf")), fig, width = larg, height = alt, units = "cm", device = cairo_pdf)
  ggsave(file.path(dir_fig, paste0(nome, ".png")), fig, width = larg, height = alt, units = "cm", dpi = 300)
}

curva <- fread(file.path(dir_tab, "artigo_figura1_dados.csv"), encoding = "UTF-8")
curva[, grupo := factor(grupo, levels = names(cores))]
fig1 <- ggplot(curva, aes(dia, pct, colour = grupo)) +
  geom_vline(xintercept = 394, linetype = "dashed", colour = tinta2, linewidth = 0.3) +
  annotate("text", x = 396, y = 4, label = "Fim do prazo (394 dias)", hjust = 0, size = 3.2, colour = tinta2) +
  geom_line(linewidth = 0.9) +
  geom_text(data = curva[dia == 455], aes(x = 457, label = paste0(virgula(pct), "%")), hjust = 0, colour = tinta,
            size = 3.4, show.legend = FALSE) +
  scale_colour_manual(values = cores) +
  scale_x_continuous(breaks = c(365, 395, 425, 455), labels = c("12", "13", "14", "15"),
                     limits = c(365, 464), expand = expansion(mult = c(0.01, 0))) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Idade estimada (meses)", y = "Crianças com a primeira dose de rotina (%)") + tema
salva("ress_figura1", fig1, 17, 11)

p7 <- function(nome) fread(file.path(dir_tab, paste0("passo7_", nome, ".csv")))
b1 <- p7("B_principal"); d1 <- p7("D_subgrupos"); s1 <- p7("E_sensibilidade")
bloco <- function(tab, linhas, nomes, titulo) cbind(tab[linhas, .(dif_pp, dif_inf, dif_sup)], nome = nomes, bloco = titulo)
fl <- rbind(
  bloco(b1, 1:3, c("Primeira dose até 15 meses", "Primeira dose no prazo", "Reforço pneumocócico (controle)"), "Desfechos"),
  bloco(d1, c(1, 3, 4, 2, 5), c("Amapá", "Pará", "Paraná", "Roraima", "Santa Catarina"), "Por estado"),
  bloco(d1, 6:7, c("Dose precoce aos 6 a 8 meses", "Dose precoce aos 9 a 11 meses"), "Por idade na dose precoce"),
  bloco(s1, 1:9, c("Só registradas como dose zero", "Só com vacina ao nascer", "Vacinadas no mesmo município, mês e idade",
    "Sem dose precoce a partir de 335 dias", "Só com outra vacina após 12 meses", "Primeira dose até 18 meses",
    "Município e mês separados", "Com ajuste por raça/cor", "Sem exigir 30 dias de intervalo"), "Análises de sensibilidade"))
fl[, `:=`(bloco = factor(bloco, levels = unique(bloco)), nome = factor(nome, levels = rev(unique(nome))))]
fl[, rotulo := paste0(virgula(dif_pp, 2), " (", virgula(dif_inf, 2), "; ", virgula(dif_sup, 2), ")")]
x_txt <- max(fl$dif_sup) + 0.8
fig2 <- ggplot(fl, aes(dif_pp, nome)) +
  geom_vline(xintercept = 0, colour = tinta2, linewidth = 0.4) +
  geom_vline(xintercept = 2, colour = tinta2, linewidth = 0.3, linetype = "dashed") +
  geom_segment(aes(x = dif_inf, xend = dif_sup, yend = nome), colour = cores[[1]], linewidth = 0.7) +
  geom_point(colour = cores[[1]], size = 2.4) +
  geom_text(aes(x = x_txt, label = rotulo), hjust = 0, size = 3, colour = tinta) +
  facet_grid(bloco ~ ., scales = "free_y", space = "free_y", switch = "y", labeller = labeller(bloco = label_wrap_gen(16))) +
  scale_x_continuous(breaks = seq(-10, floor(max(fl$dif_sup)), 2), limits = c(min(0, fl$dif_inf) - 0.3, x_txt * 1.55)) +
  labs(x = "Diferença ajustada em pontos percentuais (IC95%)\nLinha tracejada: limite de relevância de 2 pontos", y = NULL) +
  tema + theme(panel.grid.major.y = element_blank(), strip.placement = "outside",
               strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold", colour = tinta),
               panel.spacing = unit(0.5, "lines"))
salva("ress_figura2", fig2, 20, 16)

fg <- fread(file.path(dir_tab, "passo9_B_30dias.csv"), encoding = "UTF-8")[medida != "D1 ate 18 meses" & !is.na(dif_pp)]
series <- c("Primeira dose de rotina" = "#2a78d6", "Reforço pneumocócico (controle)" = "#eb6834")
fg[, serie := factor(fifelse(medida == "D1 ate 15 meses", names(series)[1], names(series)[2]), levels = names(series))]
fg[, dias := factor(gsub("-", " a ", dias), levels = gsub("-", " a ", unique(dias)))]
pos <- position_dodge(width = 0.45)
fig3 <- ggplot(fg, aes(dias, dif_pp, colour = serie, shape = serie)) +
  geom_hline(yintercept = 0, colour = tinta2, linewidth = 0.4) +
  geom_linerange(aes(ymin = inf, ymax = sup), position = pos, linewidth = 0.8) +
  geom_point(position = pos, size = 2.8) +
  scale_colour_manual(values = series) + scale_shape_manual(values = c(16, 17)) +
  labs(x = "Idade na dose precoce (dias)", y = "Diferença ajustada até 15 meses (pontos percentuais)") + tema
salva("ress_figura_suplementar1", fig3, 17, 11)

cat("\nPronto. Passo 10 terminado.\n")
