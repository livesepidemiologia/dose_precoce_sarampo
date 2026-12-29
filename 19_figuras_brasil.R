# ============================================================
# PASSO 19. Figuras e mapas do artigo
#
# Figura 1. Uso da dose precoce no tempo (A e B)
# Figura 2. Mapas por municipio (A a D), com uma so legenda
# Figura 3. Retorno a D1 e a D2 e sinais de confusao (A a D)
# Salva em saidas/figuras, em PDF (para a revista) e PNG (para ver).
# Precisa de internet uma vez, para baixar a malha do IBGE pelo pacote geobr.
# ============================================================
for (p in c("data.table", "ggplot2", "patchwork", "sf", "geobr", "scales"))
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(data.table)
library(ggplot2)
library(patchwork)
library(sf)
options(width = 200)
dir_gr  <- file.path("dados", "tratados", "brasil_grupos")
dir_tab <- file.path("saidas", "tabelas")
dir_fig <- file.path("saidas", "figuras")
dir.create(dir_fig, recursive = TRUE, showWarnings = FALSE)
arq     <- function(tipo) file.path(dir_gr, sprintf("%s_%02d.rds", tipo, 0:39))
le_tab  <- function(nome) { a <- file.path(dir_tab, nome); if (!file.exists(a)) stop("Falta a tabela ", nome); fread(a, encoding = "UTF-8") }
if (!all(file.exists(arq("coorte")))) stop("Rode o script 16 antes.")

# --- 1. Contagens que faltavam ------------------------------
cat("Contando as doses por mes e por municipio...\n")
regioes <- c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")
cont <- lapply(arq("coorte"), function(a) {
  d <- setDT(readRDS(a)); d[, g := as.integer(grupo)]
  list(mes = d[g > 1L, .(n = .N), by = .(mes = format(as.Date(data_precoce, origin = "1970-01-01"), "%Y-%m"), g)],
       nasc = d[, .(n = .N, p = sum(g > 1L)), by = .(regiao = municipio %/% 100000L, mes_nasc)],
       mun = d[g > 1L, .(precoce = .N, primeira = sum(g == 4L)), by = municipio]) })
junta <- function(v, por) rbindlist(lapply(cont, `[[`, v))[, lapply(.SD, sum), by = por]
f1a <- junta("mes", c("mes", "g")); f1b <- junta("nasc", c("regiao", "mes_nasc")); nome1a <- junta("mun", "municipio")
rm(cont); invisible(gc())
fwrite(f1a[order(mes, g)], file.path(dir_tab, "passo19_f1a_mes_nome.csv"))
fwrite(f1b[order(regiao, mes_nasc)], file.path(dir_tab, "passo19_f1b_regiao_nascimento.csv"))
fwrite(nome1a[order(municipio)], file.path(dir_tab, "passo19_f2d_municipio_nome.csv"))

# --- 2. Estilo ----------------------------------------------
tinta <- "#191919"; apoio <- "#666666"
tema <- theme_minimal(base_size = 9) + theme(
  text = element_text(colour = tinta), axis.text = element_text(colour = apoio, size = 8), axis.title = element_text(colour = apoio, size = 8.5),
  panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#e7e7e7", linewidth = 0.3),
  legend.position = "top", legend.justification = "left", legend.title = element_blank(), legend.text = element_text(size = 8),
  legend.key.size = unit(0.35, "cm"), legend.margin = margin(0, 0, 0, 0), plot.margin = margin(4, 8, 4, 4),
  plot.tag = element_text(face = "bold", size = 11))
azul <- "#257de0"; laranja <- "#f47230"
virg <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
pct  <- function(x) paste0(x, "%")
salva <- function(fig, nome, larg, alt) {
  ggsave(file.path(dir_fig, paste0(nome, ".pdf")), fig, width = larg, height = alt, units = "cm", device = cairo_pdf)
  ggsave(file.path(dir_fig, paste0(nome, ".png")), fig, width = larg, height = alt, units = "cm", dpi = 300, bg = "white")
  cat("Pronta:", nome, "\n")
}
rotulo_g <- c("2" = "Dose zero", "3" = "\u201cDose\u201d", "4" = "\u201c1\u00aa dose\u201d", "5" = "Outro nome")

# --- 3. Figura 1 --------------------------------------------
f1a[, `:=`(data = as.Date(paste0(mes, "-01")), nome = factor(rotulo_g[as.character(g)], levels = rotulo_g))]
f1a <- f1a[mes >= "2021-02" & mes <= "2026-07"]
cor_g <- setNames(c(azul, "#b8bfc7", laranja, "#6a4ce2"), rotulo_g)
p1a <- ggplot(f1a, aes(data, n / 1000, fill = nome)) + geom_col(width = 26) +
  scale_fill_manual(values = cor_g) + scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(0.01)) +
  scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(x = "M\u00eas da dose precoce", y = "Doses (milhares)") + tema + theme(panel.grid.major.x = element_blank())
f1b[, `:=`(data = as.Date(paste0(mes_nasc %/% 100, "-", mes_nasc %% 100, "-01")), pp = 100 * p / n, nome = factor(regioes[regiao], levels = regioes))]
f1b <- f1b[mes_nasc < 202508]           # agosto de 2025 so tem um dia
cor_r <- setNames(c("#00b894", laranja, azul, "#6a4ce2", "#f2a600"), regioes)
p1b <- ggplot(f1b, aes(data, pp, colour = nome, linetype = nome)) + geom_line(linewidth = 0.7) +
  scale_colour_manual(values = cor_r) + scale_linetype_manual(values = setNames(c("solid", "22", "solid", "42", "12"), regioes)) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(0.01)) +
  scale_y_continuous(limits = c(0, NA), labels = pct, expand = expansion(c(0, 0.05))) +
  labs(x = "M\u00eas de nascimento", y = "Crian\u00e7as com dose precoce") + tema + theme(legend.key.width = unit(0.8, "cm"))
salva(p1a / p1b + plot_annotation(tag_levels = "A"), "Figura1_uso", 17, 15)

# --- 4. Figura 2, mapas -------------------------------------
if (!exists("malha")) malha <- function() {
  for (ano in c(2024, 2022, 2020)) {
    m <- tryCatch(suppressMessages(geobr::read_municipality(year = ano, code_muni = "all", showProgress = FALSE)), error = function(e) NULL)
    e <- tryCatch(suppressMessages(geobr::read_state(year = ano, code_state = "all", showProgress = FALSE)), error = function(e) NULL)
    if (inherits(m, "sf") && inherits(e, "sf")) {
      cat("Malha municipal do IBGE de", ano, "\n")
      return(list(mun = st_sf(municipio = as.integer(substr(as.character(m$code_muni), 1, 6)), geometry = st_geometry(m)),
                  est = st_sf(geometry = st_geometry(e)))) }
  }
  stop("Nao consegui baixar a malha do IBGE. Confira a internet e rode de novo.")
}
cat("Baixando e preparando a malha dos municipios...\n")
geo <- lapply(malha(), st_transform, crs = 5880)
mun <- merge(le_tab("passo17_J_municipios.csv"), nome1a, by = "municipio", all.x = TRUE)
mun[, `:=`(A = fifelse(criancas >= 30, 100 * com_precoce / criancas, NA_real_),
           B = fifelse(criancas >= 30, 100 * d1_15 / criancas, NA_real_),
           C = fifelse(criancas24 >= 30, 100 * comp24 / criancas24, NA_real_),
           D = fifelse(!is.na(precoce) & precoce >= 30, 100 * primeira / precoce, NA_real_))]
sem_malha <- setdiff(mun$municipio, geo$mun$municipio)
if (length(sem_malha)) cat("Municipios com dados e sem malha:", paste(sem_malha, collapse = ", "), "\n")
mapa <- merge(geo$mun, as.data.frame(mun)[, c("municipio", "A", "B", "C", "D")], by = "municipio", all.x = TRUE)
classes <- c("0 a 4", "5 a 19", "20 a 39", "40 a 59", "60 a 79", "80 a 100")
cor_m   <- setNames(c("#eaf3fd", "#b6d5f8", "#84b9f3", "#338ced", "#1757ac", "#0a2a59"), classes)
caixa <- st_bbox(st_transform(st_as_sfc(st_bbox(c(xmin = -74.2, ymin = -34, xmax = -34.6, ymax = 5.5), crs = 4674)), 5880))
um_mapa <- function(v) {
  mapa$classe <- cut(mapa[[v]], c(0, 5, 20, 40, 60, 80, 100.001), right = FALSE, labels = classes)
  x0 <- caixa[["xmin"]] + 2.5e5; y0 <- caixa[["ymin"]] + 2.2e5; nx <- caixa[["xmax"]] - 4.5e5; ny <- caixa[["ymax"]] - 7e5
  ggplot(mapa) + geom_sf(aes(fill = classe, colour = classe), linewidth = 0.03, show.legend = TRUE) +
    geom_sf(data = geo$est, fill = NA, colour = "#4d4d4d", linewidth = 0.18) +
    scale_fill_manual(values = cor_m, drop = FALSE, na.value = "#d0d0d0", breaks = classes, name = "%") +
    scale_colour_manual(values = cor_m, drop = FALSE, na.value = "#d0d0d0", breaks = classes, name = "%") +
    annotate("segment", x = x0, xend = x0 + 1e6, y = y0, yend = y0, linewidth = 0.8, colour = tinta) +
    annotate("text", x = x0 + 5e5, y = y0 + 1.6e5, label = "1.000 km", size = 2.4, colour = tinta) +
    annotate("segment", x = nx, xend = nx, y = ny, yend = ny + 3.6e5, linewidth = 0.5, colour = tinta,
             arrow = arrow(length = unit(0.18, "cm"), type = "closed")) +
    annotate("text", x = nx, y = ny - 1.3e5, label = "N", size = 2.8, fontface = "bold", colour = tinta) +
    coord_sf(xlim = caixa[c("xmin", "xmax")], ylim = caixa[c("ymin", "ymax")], crs = 5880, datum = NA, expand = FALSE) +
    theme_void(base_size = 9) + theme(plot.tag = element_text(face = "bold", size = 11), legend.position = "bottom",
      legend.title = element_text(size = 8.5), legend.text = element_text(size = 8), legend.key.size = unit(0.4, "cm"))
}
salva(wrap_plots(lapply(c("A", "B", "C", "D"), um_mapa), ncol = 2) + plot_layout(guides = "collect") +
        plot_annotation(tag_levels = "A") & theme(legend.position = "bottom"), "Figura2_mapas", 17, 18)
resumo <- rbindlist(lapply(c("A", "B", "C", "D"), function(v) { x <- mun[[v]]
  data.table(mapa = v, municipios = sum(!is.na(x)), em_cinza = sum(is.na(x)), p25 = round(quantile(x, .25, na.rm = TRUE), 1),
             mediana = round(median(x, na.rm = TRUE), 1), p75 = round(quantile(x, .75, na.rm = TRUE), 1), acima_de_80 = sum(x >= 80, na.rm = TRUE)) }))
cat("\nResumo dos mapas (A dose precoce; B D1 ate 15 meses; C D1 e D2 ate 24 meses; D '1a dose' entre as doses precoces)\n")
print(as.data.frame(resumo), row.names = FALSE); fwrite(resumo, file.path(dir_tab, "passo19_resumo_mapas.csv"))

# --- 5. Figura 3 --------------------------------------------
ordem <- c("Dose zero", "\u201cDose\u201d", "\u201c1\u00aa dose\u201d", "Outro nome", "Sem dose precoce")
troca <- function(x) { x[x == "Dose"] <- ordem[2]; x[x == "1a dose"] <- ordem[3]; factor(x, levels = rev(ordem)) }
s <- le_tab("passo17_A_situacao.csv")[grupo != "Qualquer dose precoce"]
s <- melt(s, id.vars = "grupo", measure.vars = c("nenhuma", "so_uma", "duas"))
s[, `:=`(grupo = troca(grupo), quantas = factor(variable, levels = c("duas", "so_uma", "nenhuma"), labels = c("Duas doses", "Uma dose", "Nenhuma")))]
p3a <- ggplot(s, aes(value, grupo, fill = quantas)) + geom_col(width = 0.68, colour = "white", linewidth = 0.4, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(value >= 8, virg(value), ""), colour = quantas), position = position_stack(vjust = 0.5, reverse = TRUE), size = 2.6, show.legend = FALSE) +
  scale_fill_manual(values = c("#1b64be", "#9dc8f7", "#d0d0d0")) + scale_colour_manual(values = c("white", tinta, tinta)) +
  scale_x_continuous(labels = pct, expand = expansion(c(0, 0.02))) + labs(x = "Crian\u00e7as aos 24 meses", y = NULL) + tema + theme(panel.grid.major.y = element_blank())
floresta <- function(d, x, cores) ggplot(d, aes(dif_pp, y, colour = medida, shape = medida)) + geom_vline(xintercept = 0, colour = "#8a8a8a", linewidth = 0.4) +
  geom_errorbar(aes(xmin = dif_inf, xmax = dif_sup), width = 0, linewidth = 0.6, position = position_dodge(0.55), orientation = "y") +
  geom_point(size = 2, position = position_dodge(0.55)) + scale_colour_manual(values = cores) + scale_shape_manual(values = c(16, 17)) +
  labs(x = x, y = NULL) + guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
  tema + theme(panel.grid.major.y = element_blank())
n3 <- le_tab("passo17_C_nome.csv")[analise == "Todas"]
n3[, `:=`(y = factor(troca(grupo), levels = rev(ordem[1:4])), medida = factor(desfecho, levels = c("D1 e D2 ate 24 meses", "D1 ate 15 meses"),
         labels = c("Duas doses at\u00e9 24 meses", "D1 at\u00e9 15 meses")))]
p3b <- floresta(n3, "Diferen\u00e7a para quem n\u00e3o teve dose\nprecoce (pontos percentuais)", c("#1b64be", "#00a07f"))
r3 <- rbind(le_tab("passo18_A_primeira_x_dose.csv")[analise == "Todas"][, analise := "Brasil"], le_tab("passo18_C_regiao.csv"))
r3[, `:=`(y = factor(analise, levels = rev(c("Brasil", regioes))), medida = factor(desfecho, levels = c("D1 e D2 ate 24 meses", "Pneumo ate 24 meses (controle)"),
         labels = c("Duas doses at\u00e9 24 meses", "Refor\u00e7o da pneumoc\u00f3cica")))]
p3c <- floresta(r3, "Diferen\u00e7a entre \u201c1\u00aa dose\u201d e \u201cDose\u201d\n(pontos percentuais)", c("#1b64be", laranja))
d3 <- le_tab("passo18_E_anotada_2a.csv")[analise == "Brasil"][, `:=`(y = troca(grupo), destaque = grupo == "1a dose")]
p3d <- ggplot(d3, aes(pct, y, fill = destaque)) + geom_col(width = 0.62) + geom_text(aes(label = virg(pct)), hjust = -0.2, size = 2.7, colour = tinta) +
  scale_fill_manual(values = c("#9aa3ad", laranja), guide = "none") + scale_x_continuous(labels = pct, limits = c(0, 40), expand = expansion(c(0, 0))) +
  labs(x = "\u00danica dose ap\u00f3s 1 ano\nregistrada como 2\u00aa dose", y = NULL) + tema + theme(panel.grid.major.y = element_blank())
salva((p3a | p3b) / (p3c | p3d) + plot_annotation(tag_levels = "A"), "Figura3_retorno_confusao", 18, 15)
cat("\nPronto. Passo 19 terminado. Me diga 'terminou' que eu vejo as figuras na sua pasta.\n")
