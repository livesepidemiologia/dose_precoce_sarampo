# ============================================================
# PASSO 8. Tabelas e figuras do artigo
#
# Usa os resultados do Passo 7. Nenhuma regra da analise muda.
# Acrescenta UMA analise que nao estava no protocolo (tabela 3):
# o controle negativo (pneumo) dentro da comparacao por visita.
# Ela deve aparecer no artigo como analise posterior ao resultado.
# ============================================================

# --- 1. Pacotes e leitura -----------------------------------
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

le <- function(arquivo) tryCatch(readRDS(arquivo),
  warning = function(w) stop("Arquivo danificado: ", basename(arquivo), ". Rode o Passo 7 de novo."),
  error   = function(e) stop("Nao consegui ler ", basename(arquivo), ". Rode o Passo 7 de novo."))
an <- setDT(le(file.path(dir_tratados, "analise.rds")))
p7 <- function(nome) fread(file.path(dir_tab, paste0("passo7_", nome, ".csv")))
virgula <- function(x, casas = 1) formatC(round(x, casas) + 0, format = "f", digits = casas, decimal.mark = ",")
milhar  <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")

# --- 2. Tabela 1: caracteristicas ---------------------------
nomes_uf <- c(AP = "Amapá", RR = "Roraima", PA = "Pará", PR = "Paraná", SC = "Santa Catarina")
g1 <- an$x == 1L
linha <- function(grupo, categoria, v) {          # v: TRUE/FALSE por crianca
  a <- mean(v[g1]); b <- mean(v[!g1])
  dp <- sqrt((a * (1 - a) + b * (1 - b)) / 2)
  data.table(caracteristica = grupo, categoria = categoria,
             dose_n = milhar(sum(v[g1])), dose_pct = virgula(100 * a),
             comp_n = milhar(sum(v[!g1])), comp_pct = virgula(100 * b),
             dif_padronizada = virgula(if (dp > 0) (a - b) / dp else 0, 2))
}
raca <- an$raca2
tab1 <- rbind(
  rbindlist(lapply(names(nomes_uf), function(u) linha("Estado", nomes_uf[[u]], an$uf == u))),
  linha("Sexo", "Feminino", an$sexo2 == "F"), linha("Sexo", "Masculino", an$sexo2 == "M"),
  linha("Raça/cor", "Branca", raca == "BRANCA"), linha("Raça/cor", "Parda", raca == "PARDA"),
  linha("Raça/cor", "Preta", raca == "PRETA"), linha("Raça/cor", "Amarela", raca == "AMARELA"),
  linha("Raça/cor", "Indígena", grepl("IND", raca)),
  linha("Raça/cor", "Sem informação", raca == "SEM INFORMACAO"),
  linha("Vacinação antes dos 6 meses", "BCG ou hepatite B registrada", an$vacina_nascer),
  linha("Vacinação antes dos 6 meses", "Primeira penta até 90 dias", an$penta1_90d))
m <- an[, .(m = mean(doses_ate_6m), s = sd(doses_ate_6m)), by = x]
ms <- function(k) paste0(virgula(m[x == k, m]), " (", virgula(m[x == k, s]), ")")
tab1 <- rbind(tab1, data.table(
  caracteristica = "Vacinação antes dos 6 meses", categoria = "Número de doses, média (DP)",
  dose_n = ms(1L), dose_pct = "", comp_n = ms(0L), comp_pct = "",
  dif_padronizada = virgula((m[x == 1L, m] - m[x == 0L, m]) / sqrt(mean(m$s^2)), 2)))
fwrite(tab1, file.path(dir_tab, "artigo_tabela1.csv"), bom = TRUE, sep = ";")
cat("\nTABELA 1. Com dose precoce:", milhar(sum(g1)), "| Comparacao:", milhar(sum(!g1)), "\n")
print(as.data.frame(tab1))

# --- 3. Tabela 2: desfechos ---------------------------------
arruma <- function(d) d[, .(analise, pct_com_dose = virgula(pct_com_dose), pct_comparacao = virgula(pct_comparacao),
  RR_IC95 = paste0(virgula(RR, 2), " (", virgula(RR_inf, 2), " a ", virgula(RR_sup, 2), ")"),
  diferenca_IC95 = paste0(virgula(dif_pp), " (", virgula(dif_inf), " a ", virgula(dif_sup), ")"))]
tab2 <- arruma(p7("B_principal"))
fwrite(tab2, file.path(dir_tab, "artigo_tabela2.csv"), bom = TRUE, sep = ";")
cat("\nTABELA 2. Desfechos\n"); print(as.data.frame(tab2))

# --- 4. Tabela 3: analise posterior ao resultado ------------
doses <- setDT(le(file.path(dir_tratados, "doses.rds")))
v <- doses[id %in% an[x == 0L, id] & !vacina %in% c(24L, 36L, 56L), .(id, data)]
rm(doses); invisible(gc())
v <- v[an[x == 0L, .(id, nasc)], on = "id", nomatch = NULL]
v[, dias := as.integer(data - nasc)]
v <- unique(v[dias >= 180L & dias <= 349L, .(id, mes_visita = format(data, "%Y-%m"), faixa = dias %/% 30L)])
e <- an[x == 1L, .(id, mes_visita = format(data_precoce, "%Y-%m"), faixa = dias_precoce %/% 30L)]
s3 <- merge(rbind(v, e), an, by = "id")
s3[, celula := .GRP, by = .(municipio, mes_visita, faixa)]
s3 <- s3[celula %in% s3[x == 1L, unique(celula)]]
rm(v, e)
um <- function(d, y, nome) {
  f <- as.formula(paste(y, "~ x + sexo2 + penta1_90d + vacina_nascer | celula + doses6"))
  t <- qt(0.975, uniqueN(d$municipio) - 1L)
  a <- fepois(f, d, cluster = ~municipio); b <- feols(f, d, cluster = ~municipio)
  ea <- c(coef(a)[["x"]], se(a)[["x"]]); eb <- 100 * c(coef(b)[["x"]], se(b)[["x"]])
  data.table(analise = nome, pct_com_dose = 100 * mean(d[[y]][d$x == 1L]), pct_comparacao = 100 * mean(d[[y]][d$x == 0L]),
             RR = exp(ea[1]), RR_inf = exp(ea[1] - t * ea[2]), RR_sup = exp(ea[1] + t * ea[2]),
             dif_pp = eb[1], dif_inf = eb[1] - t * eb[2], dif_sup = eb[1] + t * eb[2])
}
tab3n <- rbind(
  um(s3, "y15", "D1 até 15 meses, comparação por visita"),
  um(s3, "y_pneumo", "Pneumo até 15 meses, comparação por visita"),
  um(s3[faixa <= 8L], "y15", "D1, visita de 180 a 269 dias"),
  um(s3[faixa <= 8L], "y_pneumo", "Pneumo, visita de 180 a 269 dias"),
  um(s3[faixa >= 9L], "y15", "D1, visita de 270 a 349 dias"),
  um(s3[faixa >= 9L], "y_pneumo", "Pneumo, visita de 270 a 349 dias"))
tab3 <- arruma(copy(tab3n))
fwrite(tab3, file.path(dir_tab, "artigo_tabela3_posterior.csv"), bom = TRUE, sep = ";")
rm(s3); invisible(gc())
cat("\nTABELA 3. Analise posterior: vacinados no mesmo municipio, mes e idade\n"); print(as.data.frame(tab3))

# --- 5. Figura 1: D1 acumulada dia a dia --------------------
cores <- c("Com dose precoce" = "#2a78d6", "Comparação" = "#eb6834")
tinta <- "#0b0b0b"; tinta2 <- "#52514e"; grade <- "#e1e0d9"
tema <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = grade, linewidth = 0.3),
        axis.text = element_text(colour = tinta2), axis.title = element_text(colour = tinta2),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
an[, `:=`(n1 = sum(x), n0 = sum(1L - x)), by = .(municipio, mes)]
par <- an[n1 > 0 & n0 > 0]
par[, peso := fifelse(x == 1L, 1, n1 / n0)]
curva <- rbindlist(lapply(365:455, function(i) par[, .(dia = i,
  pct = 100 * sum(peso * (!is.na(dias_d1) & dias_d1 <= i)) / sum(peso)), by = x]))
curva[, grupo := factor(fifelse(x == 1L, names(cores)[1], names(cores)[2]), levels = names(cores))]
fwrite(curva[, .(grupo, dia, pct = round(pct, 2))], file.path(dir_tab, "artigo_figura1_dados.csv"), bom = TRUE, sep = ";")
fim <- curva[dia == 455]
fig1 <- ggplot(curva, aes(dia, pct, colour = grupo)) +
  geom_vline(xintercept = 394, linetype = "dashed", colour = tinta2, linewidth = 0.3) +
  annotate("text", x = 396, y = 4, label = "Fim do prazo (394 dias)", hjust = 0, size = 3.2, colour = tinta2) +
  geom_line(linewidth = 0.9) +
  geom_text(data = fim, aes(x = 457, label = paste0(virgula(pct), "%")), hjust = 0, colour = tinta,
            size = 3.4, show.legend = FALSE) +
  scale_colour_manual(values = cores) +
  scale_x_continuous(breaks = c(365, 395, 425, 455), labels = c("12", "13", "14", "15"),
                     limits = c(365, 464), expand = expansion(mult = c(0.01, 0))) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Idade estimada (meses)", y = "Crianças com D1 válida (%)") + tema
ggsave(file.path(dir_fig, "figura1_d1_acumulada.png"), fig1, width = 17, height = 11, units = "cm", dpi = 300)

# --- 6. Figura 2: diferencas em pontos percentuais ----------
b <- p7("B_principal"); d <- p7("D_subgrupos"); s <- p7("E_sensibilidade")
bloco <- function(tab, linhas, nomes, titulo) cbind(tab[linhas, .(dif_pp, dif_inf, dif_sup)], nome = nomes, bloco = titulo)
fl <- rbind(
  bloco(b, 1:3, c("D1 até 15 meses", "D1 no prazo", "Pneumo até 15 meses (controle)"), "Desfechos"),
  bloco(d, 1:5, unname(nomes_uf), "D1 até 15 meses, por estado"),
  bloco(d, 6:7, c("Dose aos 6 a 8 meses", "Dose aos 9 a 11 meses"), "D1 até 15 meses, por idade na dose"),
  bloco(s, 1:9, c("Só código 57", "Só com vacina ao nascer", "Vacinados no mesmo município, mês e idade",
    "Sem dose a partir de 335 dias", "Só com outra vacina após 12 meses", "D1 até 18 meses",
    "Município e mês separados", "Com ajuste por raça/cor", "Sem exigir 30 dias de intervalo"), "Análises de sensibilidade"))
fl[, bloco := factor(bloco, levels = unique(bloco))]
fl[, nome := factor(nome, levels = rev(unique(nome)))]
fl[, rotulo := paste0(virgula(dif_pp), " (", virgula(dif_inf), " a ", virgula(dif_sup), ")")]
x_txt <- max(fl$dif_sup) + 0.8
fig2 <- ggplot(fl, aes(dif_pp, nome)) +
  geom_vline(xintercept = 0, colour = tinta2, linewidth = 0.4) +
  geom_vline(xintercept = 2, colour = tinta2, linewidth = 0.3, linetype = "dashed") +
  geom_segment(aes(x = dif_inf, xend = dif_sup, yend = nome), colour = cores[[1]], linewidth = 0.7) +
  geom_point(colour = cores[[1]], size = 2.4) +
  geom_text(aes(x = x_txt, label = rotulo), hjust = 0, size = 3, colour = tinta) +
  facet_grid(bloco ~ ., scales = "free_y", space = "free_y", switch = "y",
             labeller = labeller(bloco = label_wrap_gen(20))) +
  scale_x_continuous(breaks = seq(-10, floor(max(fl$dif_sup)), 2), limits = c(min(0, fl$dif_inf) - 0.3, x_txt + 0.45 * x_txt)) +
  labs(x = "Diferença ajustada em pontos percentuais (IC95%)\nLinha tracejada: limite de relevância de 2 pontos", y = NULL) +
  tema + theme(panel.grid.major.y = element_blank(), strip.placement = "outside",
               strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold", colour = tinta),
               panel.spacing = unit(0.5, "lines"))
ggsave(file.path(dir_fig, "figura2_diferencas.png"), fig2, width = 20, height = 16, units = "cm", dpi = 300)

cat("\nFiguras em saidas/figuras: figura1_d1_acumulada.png e figura2_diferencas.png\n")
cat("Pronto. Me mande as tabelas 1, 2 e 3 e as duas figuras.\n")
