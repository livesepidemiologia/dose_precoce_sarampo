# ============================================================
# PASSO 16. Monta os grupos de criancas de todo o Brasil
#
# Nascidos de 01/08/2020 a 01/08/2025. Mesmas regras do protocolo:
# - nascimento estimado: BCG ou hepatite B, ou 1a dose das vacinas de 2 meses
#   menos 60 dias (vale a data mais antiga);
# - dose precoce: vacina contra sarampo de 180 a 349 dias de vida;
# - entra quem recebeu outra vacina na mesma idade, de 180 a 349 dias.
# Novo: a dose precoce e separada pelo nome que recebeu no registro.
#
# NAO mostra a D1 nem a D2. As doses depois de 1 ano sao guardadas em arquivos
# separados, que so serao abertos no Passo 17.
# Trabalha em 40 partes para caber na memoria. Se parar, rode de novo: continua.
# ============================================================
if (!requireNamespace("data.table", quietly = TRUE)) install.packages("data.table")
library(data.table)
options(width = 200)
if (grepl("OneDrive", getwd(), ignore.case = TRUE)) stop("Abra o projeto fora do OneDrive.")

# --- 1. Preparacao ------------------------------------------
dir_br  <- file.path("dados", "brutos", "sipni", "brasil")
dir_tmp <- file.path("dados", "tratados", "brasil_partes")
dir_gr  <- file.path("dados", "tratados", "brasil_grupos")
dir_tab <- file.path("saidas", "tabelas")
for (p in c(dir_tmp, dir_gr, dir_tab)) dir.create(p, recursive = TRUE, showWarnings = FALSE)

n_partes  <- 40L
v_sarampo <- c(24L, 36L, 56L)
v_nascer  <- c(15L, 9L)
v_2meses  <- c(22L, 42L, 43L, 29L, 45L, 65L, 26L, 59L, 106L, 107L)
v_penta   <- c(42L, 43L, 29L)
nasc_ini  <- as.integer(as.Date("2020-08-01"))
nasc_fim  <- as.integer(as.Date("2025-08-01"))
data_ini  <- nasc_ini
data_fim  <- as.integer(as.Date("2026-10-31"))
dia_ini   <- 180L
dia_fim   <- 349L
ufs <- c("11" = "RO", "12" = "AC", "13" = "AM", "14" = "RR", "15" = "PA", "16" = "AP", "17" = "TO",
         "21" = "MA", "22" = "PI", "23" = "CE", "24" = "RN", "25" = "PB", "26" = "PE", "27" = "AL",
         "28" = "SE", "29" = "BA", "31" = "MG", "32" = "ES", "33" = "RJ", "35" = "SP", "41" = "PR",
         "42" = "SC", "43" = "RS", "50" = "MS", "51" = "MT", "52" = "GO", "53" = "DF")
regioes <- c("1" = "Norte", "2" = "Nordeste", "3" = "Sudeste", "4" = "Sul", "5" = "Centro-Oeste")
nomes_grupo <- c("Sem dose precoce", "Dose zero", "Dose", "1a dose", "Outro nome")
campos <- c("id", "data", "idade", "vacina", "dose", "estrategia", "municipio", "sexo", "raca")

le <- function(a) tryCatch(readRDS(a),
  warning = function(w) stop("Arquivo danificado: ", basename(a)),
  error   = function(e) stop("Nao consegui ler ", basename(a)))
grava <- function(d, a) {                     # grava, rele e confere
  parte <- paste0(a, ".parte")
  for (tentativa in 1:3) {
    igual <- tryCatch({ saveRDS(d, parte, compress = FALSE)
      r <- readRDS(parte)
      identical(names(r), names(d)) && all(vapply(names(d), function(v) identical(r[[v]], d[[v]]), logical(1)))
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (igual) break
  }
  if (!igual || !file.rename(parte, a)) stop("Nao consegui gravar ", basename(a), ". Rode de novo.")
}
falta_min <- function(inicio, i, n) round(as.numeric(difftime(Sys.time(), inicio, units = "mins")) / i * (n - i))

# --- 2. Reparte as doses por crianca ------------------------
arqs <- list.files(dir_br, "^[A-Z]{2}_[0-9]{4}_(T[1-4]|M5)\\.rds$", full.names = TRUE)
if (length(arqs) != 703) stop("Esperava 703 arquivos e achei ", length(arqs), ". Rode o Passo 15 de novo.")
lotes  <- split(arqs, sub("^[A-Z]{2}_(.*)\\.rds$", "\\1", basename(arqs)))
arq_parte <- function(k, lote) file.path(dir_tmp, sprintf("p%02d_%s.rds", k, lote))
marca     <- function(lote) file.path(dir_tmp, paste0("ok_", lote, ".txt"))
arq_coorte   <- file.path(dir_gr, sprintf("coorte_%02d.rds", 0:(n_partes - 1L)))
arq_desfecho <- file.path(dir_gr, sprintf("desfecho_%02d.rds", 0:(n_partes - 1L)))
arq_resumo   <- file.path(dir_gr, sprintf("resumo_%02d.rds", 0:(n_partes - 1L)))
partes_prontas <- file.exists(arq_resumo)

if (!all(partes_prontas)) {
  fazer <- names(lotes)[!file.exists(marca(names(lotes)))]
  cat("ETAPA 1 de 2. Repartindo as doses por crianca:", length(lotes) - length(fazer), "de", length(lotes), "trimestres prontos\n")
  inicio <- Sys.time()
  for (i in seq_along(fazer)) {
    l <- fazer[i]
    d <- rbindlist(lapply(lotes[[l]], function(a) setDT(le(a))[, ..campos]))
    d <- d[data >= data_ini & data <= data_fim]
    d[, k := as.integer(id %% n_partes)]
    setkey(d, k)
    for (kk in 0:(n_partes - 1L)) grava(d[.(kk), ..campos, nomatch = NULL], arq_parte(kk, l))
    writeLines(as.character(nrow(d)), marca(l))
    cat(sprintf("[%d/%d] %s - %s doses | faltam cerca de %d min\n", i, length(fazer), l,
                format(nrow(d), big.mark = ".", decimal.mark = ","), falta_min(inicio, i, length(fazer))))
    rm(d); invisible(gc())
  }
}

# --- 3. Uma linha por crianca -------------------------------
monta <- function(k) {
  doses <- rbindlist(lapply(names(lotes), function(l) setDT(le(arq_parte(k, l)))))
  lidas <- nrow(doses)
  doses <- unique(doses)
  setkey(doses, id, data)
  base <- doses[!(vacina %in% v_sarampo & (is.na(idade) | idade >= 1L))]   # sem o desfecho

  a <- base[vacina %in% v_nascer & idade == 0L, .(nasc_a = min(data)), by = id]
  b <- base[vacina %in% v_2meses & dose == 1L & idade == 0L, .(nasc_b = min(data) - 60L), by = id]
  nasc <- merge(a, b, by = "id", all = TRUE)
  nasc[, nasc := pmin(nasc_a, nasc_b, na.rm = TRUE)]
  nasc <- nasc[nasc >= nasc_ini & nasc <= nasc_fim, .(id, nasc, vacina_nascer = !is.na(nasc_a))]
  base <- base[nasc, on = "id", nomatch = NULL]
  base[, dias := data - nasc]
  base <- base[dias >= 0L]
  base[, sarampo := vacina %in% v_sarampo]
  setorder(base, id, data)

  crianca <- nasc
  junta <- function(x) crianca <<- merge(crianca, x, by = "id", all.x = TRUE)
  junta(base[dias <= dia_fim & !is.na(municipio), .(municipio = last(municipio)), by = id])
  junta(base[!is.na(sexo), .(sexo = first(sexo)), by = id])
  junta(base[!is.na(raca), .(raca = first(raca)), by = id])
  janela <- base[sarampo == TRUE & dias >= dia_ini & dias <= dia_fim]
  junta(janela[, .(data_precoce = first(data), dias_precoce = first(dias), vacina_precoce = first(vacina),
                   estrategia_precoce = first(estrategia), dose_precoce = first(dose),
                   n_precoces = uniqueN(data)), by = id])
  junta(janela[dose == 57L, .(codigo57 = TRUE), by = id])
  junta(base[sarampo == TRUE & (dias < dia_ini | dias > dia_fim), .(sarampo_fora = TRUE), by = id])
  junta(base[sarampo == FALSE & dias >= dia_ini & dias <= dia_fim, .(visita_6a11 = TRUE), by = id])
  junta(unique(base[sarampo == FALSE & dias < dia_ini, .(id, vacina, dose)])[, .(doses_ate_6m = .N), by = id])
  junta(base[vacina %in% v_penta & dose == 1L & dias <= 90L, .(penta1_90d = TRUE), by = id])
  for (v in c("codigo57", "sarampo_fora", "visita_6a11", "penta1_90d"))
    set(crianca, which(is.na(crianca[[v]])), v, FALSE)
  crianca[is.na(doses_ate_6m), doses_ate_6m := 0L]
  crianca[, precoce := !is.na(data_precoce)]
  crianca[, uf := unname(ufs[as.character(municipio %/% 10000L)])]
  crianca[, grupo := factor(fcase(!precoce, nomes_grupo[1], codigo57, nomes_grupo[2],
    dose_precoce %in% 8L, nomes_grupo[3], dose_precoce %in% 1L, nomes_grupo[4],
    default = nomes_grupo[5]), levels = nomes_grupo)]
  crianca[, motivo := fcase(
    is.na(municipio) | is.na(uf), "1. Sem municipio de residencia valido",
    sarampo_fora,                 "2. Sarampo antes de 1 ano, fora da janela",
    !visita_6a11,                 "3. Sem outra vacina de 180 a 349 dias",
    default =                     "4. Elegivel")]
  coorte <- crianca[motivo == "4. Elegivel"][, c("motivo", "sarampo_fora", "visita_6a11") := NULL]
  coorte[, `:=`(ano_nasc = year(as.IDate(nasc)), mes_nasc = year(as.IDate(nasc)) * 100L + month(as.IDate(nasc)))]

  desfecho <- doses[idade >= 1L & id %in% coorte$id, .(id, data, vacina, dose)]
  grava(as.data.frame(coorte), arq_coorte[k + 1L])
  grava(as.data.frame(desfecho), arq_desfecho[k + 1L])
  rm(doses, base, desfecho, janela)

  conta <- function(d) d[, .(n = .N, menina = sum(sexo %in% 1L), com_sexo = sum(!is.na(sexo)),
    branca = sum(raca %in% 1L), preta = sum(raca %in% 2L), parda = sum(raca %in% 3L), amarela = sum(raca %in% 4L),
    indigena = sum(raca %in% 5L), com_raca = sum(!is.na(raca)), ao_nascer = sum(vacina_nascer),
    doses6 = sum(doses_ate_6m), penta90 = sum(penta1_90d)), by = .(uf, ano_nasc, grupo)]
  pr <- coorte[precoce == TRUE]
  resumo <- list(lidas = lidas,
    fluxo = crianca[, .(criancas = .N, com_dose_precoce = sum(precoce)), by = motivo],
    perfil = conta(coorte),
    dose = pr[, .(n = .N, soma_dias = sum(dias_precoce), m6a8 = sum(dias_precoce <= 269L), dupla = sum(vacina_precoce == 36L),
      rotina = sum(estrategia_precoce %in% 1L), bloqueio = sum(estrategia_precoce %in% 3L),
      intens = sum(estrategia_precoce %in% 4L), cod5 = sum(estrategia_precoce %in% 5L),
      duas_ou_mais = sum(n_precoces >= 2L)), by = .(ano_nasc, grupo)],
    mes = pr[, .(n = .N), by = .(mes = year(as.IDate(data_precoce)) * 100L + month(as.IDate(data_precoce)))],
    celula = coorte[, .(p = sum(precoce), c = sum(!precoce)), by = .(uf, municipio, mes_nasc, ano_nasc)])
  saveRDS(resumo, arq_resumo[k + 1L])
  nrow(coorte)
}
fazer <- which(!partes_prontas) - 1L
if (length(fazer) > 0) {
  cat("\nETAPA 2 de 2. Montando as criancas:", sum(partes_prontas), "de", n_partes, "partes prontas\n")
  inicio <- Sys.time()
  for (i in seq_along(fazer)) {
    n <- monta(fazer[i]); invisible(gc())
    cat(sprintf("[%d/%d] parte %d - %s criancas | faltam cerca de %d min\n", i, length(fazer), fazer[i] + 1L,
                format(n, big.mark = ".", decimal.mark = ","), falta_min(inicio, i, length(fazer))))
  }
}

# --- 4. Tabelas, sem D1 nem D2 ------------------------------
res  <- lapply(arq_resumo, le)
soma <- function(nome, por) rbindlist(lapply(res, `[[`, nome))[, lapply(.SD, sum), by = por]
esperado <- if (all(file.exists(marca(names(lotes))))) sum(as.numeric(unlist(lapply(marca(names(lotes)), readLines)))) else NA
lidas    <- sum(vapply(res, function(r) as.numeric(r$lidas), 0))
cat("\nDoses repartidas:", format(esperado, big.mark = ".", decimal.mark = ","), "| doses lidas nas partes:",
    format(lidas, big.mark = ".", decimal.mark = ","), "\n")
if (!is.na(esperado) && esperado != lidas) stop("As contagens nao batem. Me mande esta mensagem.")
mostra <- function(titulo, nome, tab) {
  cat("\n", titulo, "\n", sep = ""); print(as.data.frame(tab), row.names = FALSE)
  fwrite(tab, file.path(dir_tab, paste0("passo16_", nome, ".csv")))
}
pc <- function(a, b) round(100 * a / b, 1)

mostra("A. Fluxo de selecao, nascidos de 01/08/2020 a 01/08/2025", "A_fluxo", soma("fluxo", "motivo")[order(motivo)])

perfil <- soma("perfil", c("uf", "ano_nasc", "grupo"))
perfil[, regiao := regioes[substr(names(ufs)[match(uf, ufs)], 1, 1)]]
largo <- function(d, por) {
  t <- dcast(d, as.formula(paste(por, "~ grupo")), value.var = "n", fun.aggregate = sum, drop = c(TRUE, FALSE))
  t[, total := rowSums(.SD), .SDcols = nomes_grupo]
  t[, pct_precoce := pc(total - `Sem dose precoce`, total)][]
}
nas_ordem <- names(ufs)[order(as.integer(names(ufs)))]
tb <- largo(perfil, "uf")[match(ufs[nas_ordem], uf)][!is.na(uf)]
tr <- largo(perfil, "regiao")[match(regioes, regiao)][!is.na(regiao)]; setnames(tr, "regiao", "uf")
br <- largo(copy(perfil)[, uf := "BRASIL"], "uf")
mostra("B. Grupos por estado, regiao e Brasil", "B_grupos", rbind(tb, tr, br))
mostra("C. Grupos por ano de nascimento", "C_ano", largo(perfil, "ano_nasc"))

s <- soma("perfil", c("uf", "ano_nasc", "grupo"))[, lapply(.SD, sum), by = grupo, .SDcols = -c("uf", "ano_nasc")][order(grupo)]
mostra("D. Caracteristicas de cada grupo (%)", "D_perfil", s[, .(grupo, criancas = n, menina = pc(menina, com_sexo),
  branca = pc(branca, com_raca), preta = pc(preta, com_raca), parda = pc(parda, com_raca), amarela = pc(amarela, com_raca),
  indigena = pc(indigena, com_raca), raca_sem_info = pc(n - com_raca, n), vacina_ao_nascer = pc(ao_nascer, n),
  media_doses_6m = round(doses6 / n, 2), penta1_ate_90d = pc(penta90, n))])

dose <- soma("dose", c("ano_nasc", "grupo"))
rs <- function(d) d[, .(criancas = n, idade_media_dias = round(soma_dias / n), de_180_a_269_dias = pc(m6a8, n),
  dupla_viral = pc(dupla, n), rotina = pc(rotina, n), bloqueio = pc(bloqueio, n), intensificacao = pc(intens, n),
  estrategia_5 = pc(cod5, n), duas_ou_mais_doses = pc(duas_ou_mais, n))]
por <- function(v) { x <- dose[, lapply(.SD, sum), by = v, .SDcols = -setdiff(c("ano_nasc", "grupo"), v)]; setorderv(x, v)
  cbind(quem = as.character(x[[v]]), rs(x)) }
mostra("E. Como foi a dose precoce, por nome no registro e por ano de nascimento (%)", "E_dose", rbind(por("grupo"), por("ano_nasc")))
mostra("F. Dose precoce por mes de aplicacao", "F_mes", soma("mes", "mes")[order(mes)])

cel <- soma("celula", c("uf", "municipio", "mes_nasc", "ano_nasc"))
mostra("G. Ha comparacao no mesmo municipio e mes de nascimento?", "G_pares", cel[, .(
  precoce_com_par = sum(p[c > 0]), precoce_sem_par = sum(p[c == 0]),
  comparacao_com_par = sum(c[p > 0]), comparacao_sem_par = sum(c[p == 0])), keyby = ano_nasc])
mun <- cel[, .(criancas = sum(p + c), precoce = sum(p)), by = .(uf, municipio)]
fwrite(mun, file.path(dir_tab, "passo16_H_municipios.csv"))
mostra("H. Municipios", "H_resumo", mun[, .(municipios = .N, com_30_criancas = sum(criancas >= 30),
  com_alguma_dose_precoce = sum(precoce > 0), com_30_doses_precoces = sum(precoce >= 30))])

# As partes temporarias ja cumpriram seu papel
if (all(file.exists(arq_resumo)) && !is.na(esperado)) unlink(dir_tmp, recursive = TRUE)
cat("\nPronto. Passo 16 terminado. Me mande as tabelas de A a H.\n")
