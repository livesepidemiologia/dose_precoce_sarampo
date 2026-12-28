# ============================================================
# PASSO 6. Junta os cinco estados e monta os grupos do protocolo
#
# Entrada: dados/brutos/sipni/mensal (Passo 5)
# Saida:   dados/tratados/doses.rds   (uma linha por dose, compacta)
#          dados/tratados/coorte.rds  (uma linha por crianca elegivel)
#
# NAO olha a D1. Doses contra sarampo com 1 ano ou mais ficam no arquivo
# de doses, mas sao retiradas de todas as contas deste script.
# ============================================================

# --- 1. Pacotes e regras do protocolo -----------------------
if (!requireNamespace("data.table", quietly = TRUE)) install.packages("data.table")
library(data.table)
options(timeout = 7200)
# Versao 2: confere se o arquivo de doses esta integro. Se estiver danificado,
# refaz a partir dos arquivos mensais e compara a coorte nova com a anterior.
# As regras do protocolo sao as mesmas.

dir_mes      <- file.path("dados", "brutos", "sipni", "mensal")
dir_tratados <- file.path("dados", "tratados")
dir_saidas   <- file.path("saidas", "tabelas")
dir.create(dir_tratados, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_saidas,   recursive = TRUE, showWarnings = FALSE)
arq_doses    <- file.path(dir_tratados, "doses.rds")
arq_coorte   <- file.path(dir_tratados, "coorte.rds")

ufs        <- c("16" = "AP", "14" = "RR", "15" = "PA", "41" = "PR", "42" = "SC")
v_sarampo  <- c(24L, 36L, 56L)
v_nascer   <- c(15L, 9L)
v_2meses   <- c(22L, 42L, 43L, 29L, 45L, 65L, 26L, 59L, 106L, 107L)
v_penta    <- c(42L, 43L, 29L)
nasc_ini   <- as.IDate("2023-08-01")
nasc_fim   <- as.IDate("2025-08-01")   # completam 15 meses ate 31/10/2026
dia_ini    <- 180L                     # janela da dose precoce
dia_fim    <- 349L

# Le um arquivo e trata qualquer aviso de leitura como erro
le <- function(arquivo) tryCatch(readRDS(arquivo),
  warning = function(w) stop("Arquivo danificado: ", basename(arquivo), " (", conditionMessage(w), ")"),
  error   = function(e) stop("Nao consegui ler ", basename(arquivo), " (", conditionMessage(e), ")"))
# Resumo do conteudo, calculado na memoria, para comparar depois de ler
digital <- function(d) paste(c(nrow(d), vapply(c("id", "data", "idade", "vacina", "dose"), function(v)
  sprintf("%.0f", sum((as.numeric(d[[v]]) + 1) * (seq_len(nrow(d)) %% 97), na.rm = TRUE)), "")), collapse = "|")
grava <- function(d, arquivo) {        # grava, rele e confere
  parte <- paste0(arquivo, ".parte")
  for (comprime in c(FALSE, TRUE)) {
    igual <- tryCatch({
      saveRDS(d, parte, compress = comprime)
      r <- le(parte)
      nrow(r) == nrow(d) && all(vapply(names(d), function(v) identical(r[[v]], d[[v]]), logical(1)))
    }, error = function(e) FALSE)
    if (igual) break
  }
  if (!igual) stop("Nao consegui gravar ", basename(arquivo))
  if (!file.rename(parte, arquivo)) stop("Nao consegui renomear ", basename(arquivo))
}

# --- 2. Le os arquivos e compacta ---------------------------
arquivos <- list.files(dir_mes, "\\.rds$", full.names = TRUE)
if (length(arquivos) != 230) stop("Esperava 230 arquivos e achei ", length(arquivos),
                                  ". Rode o Passo 5 de novo.")

codigo <- function(x) suppressWarnings(as.integer(sub("\\.0$", "", trimws(x))))

arq_digital <- file.path(dir_tratados, "doses_digital.txt")
doses_ok <- file.exists(arq_doses) && file.exists(arq_digital) && tryCatch(
  identical(digital(le(arq_doses)), readLines(arq_digital)[1]), error = function(e) FALSE)
if (!doses_ok) {
  cat("Montando o arquivo de doses a partir dos", length(arquivos), "arquivos mensais...\n")
  pacientes <- character(0)
  partes <- vector("list", length(arquivos))
  for (i in seq_along(arquivos)) {
    d <- as.data.table(le(arquivos[i]))
    d <- d[!is.na(co_paciente) & trimws(co_paciente) != ""]
    d <- unique(d, by = "co_documento")
    novos <- setdiff(d$co_paciente, pacientes)
    pacientes <- c(pacientes, novos)
    partes[[i]] <- d[, .(
      id     = match(co_paciente, pacientes),
      data   = as.IDate(substr(dt_vacina, 1, 10)),
      idade  = codigo(nu_idade_paciente),
      vacina = codigo(co_vacina),
      dose   = codigo(co_dose_vacina),
      estrategia = codigo(co_estrategia_vacinacao),
      municipio  = codigo(substr(trimws(co_municipio_paciente), 1, 6)),
      sexo   = toupper(trimws(tp_sexo_paciente)),
      raca   = toupper(trimws(no_raca_cor_paciente)))]
    if (i %% 23 == 0) { cat("Lidos", i, "de", length(arquivos), "arquivos\n"); gc(verbose = FALSE) }
  }
  doses <- rbindlist(partes); rm(partes, d); gc(verbose = FALSE)
  doses[, `:=`(sexo = factor(sexo), raca = factor(raca))]
  doses <- unique(doses[!is.na(data)])      # mesma dose enviada duas vezes
  setkey(doses, id, data)
  cat("Gravando", nrow(doses), "doses de", length(pacientes), "codigos de paciente...\n")
  rm(pacientes); gc(verbose = FALSE)
  writeLines(digital(doses), arq_digital)
  grava(doses, arq_doses)
} else {
  cat("Usando o arquivo de doses ja pronto.\n")
  doses <- le(arq_doses); setDT(doses); setkey(doses, id, data)
}

# Daqui em diante, sem o desfecho
base <- doses[!(vacina %in% v_sarampo & (is.na(idade) | idade >= 1L))]
rm(doses); gc(verbose = FALSE)

# --- 3. Nascimento estimado ---------------------------------
a <- base[vacina %in% v_nascer & idade == 0L, .(nasc_a = min(data)), by = id]
b <- base[vacina %in% v_2meses & dose == 1L & idade == 0L, .(nasc_b = min(data) - 60L), by = id]
nasc <- merge(a, b, by = "id", all = TRUE)
nasc[, nasc := pmin(nasc_a, nasc_b, na.rm = TRUE)]
nasc[, vacina_nascer := !is.na(nasc_a)]
rm(a, b)

base <- base[nasc[, .(id, nasc, vacina_nascer)], on = "id", nomatch = NULL]
base[, dias := as.integer(data - nasc)]
base <- base[nasc >= nasc_ini & nasc <= nasc_fim & dias >= 0L]
base[, sarampo := vacina %in% v_sarampo]

# --- 4. Uma linha por crianca -------------------------------
crianca <- unique(base[, .(id, nasc, vacina_nascer)], by = "id")
junta <- function(x) { crianca <<- merge(crianca, x, by = "id", all.x = TRUE) }

# Municipio: ultimo registro com municipio preenchido ate 349 dias
setorder(base, id, data)
junta(base[dias <= dia_fim & !is.na(municipio), .(municipio = last(municipio)), by = id])
junta(base[!is.na(sexo) & sexo %in% c("F", "M"), .(sexo = first(sexo)), by = id])
junta(base[!is.na(raca) & raca != "", .(raca = first(raca)), by = id])

janela <- base[sarampo == TRUE & dias >= dia_ini & dias <= dia_fim]
junta(janela[, .(data_precoce = first(data), dias_precoce = first(dias),
                 vacina_precoce = first(vacina), estrategia_precoce = first(estrategia)), by = id])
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

# Exclusoes, nesta ordem
crianca[, motivo := fcase(
  is.na(municipio),        "1. Sem municipio de residencia",
  is.na(uf),               "2. Reside fora dos cinco estados",
  sarampo_fora,            "3. Sarampo antes de 1 ano, fora da janela",
  !visita_6a11,            "4. Sem outra vacina de 180 a 349 dias",
  default =                "5. Elegivel")]
coorte <- crianca[motivo == "5. Elegivel"]
coorte[, grupo := fifelse(precoce, "Dose precoce", "Comparacao")]
if (file.exists(arq_coorte)) {
  antiga <- tryCatch(le(arq_coorte), error = function(e) NULL)
  igual  <- !is.null(antiga) && isTRUE(all.equal(as.data.frame(antiga), as.data.frame(coorte)))
  cat("\nCONFERENCIA: coorte nova igual a anterior?", if (igual) "SIM" else "NAO", "\n")
}
grava(coorte, arq_coorte)

# --- 5. Tabelas ---------------------------------------------
ordem <- c("AP", "RR", "PA", "PR", "SC")
pct   <- function(x) round(100 * mean(x), 1)

# A. Fluxo
tab_a <- crianca[, .(codigos = .N, com_dose_precoce = sum(precoce)), keyby = motivo]
cat("\nA. Fluxo de selecao (codigos nascidos de 01/08/2023 a 01/08/2025)\n")
print(as.data.frame(tab_a))

# B. Grupos por estado
tab_b <- coorte[, .(comparacao = sum(!precoce), dose_precoce = sum(precoce),
                    so_codigo57 = sum(codigo57),
                    municipios = uniqueN(municipio),
                    municipios_com_dose = uniqueN(municipio[precoce])), by = uf]
tab_b <- rbind(tab_b[match(ordem, uf)][!is.na(uf)],
               tab_b[, c(.(uf = "Total"), lapply(.SD, sum)), .SDcols = -"uf"])
tab_b[, pct_precoce := round(100 * dose_precoce / (dose_precoce + comparacao), 1)]
cat("\nB. Grupos por estado\n"); print(as.data.frame(tab_b))

# C. Caracteristicas antes dos 6 meses
raca_ok <- function(x) !is.na(x) & !grepl("SEM INF|IGNOR", x)
tab_c <- coorte[, .(
  criancas = .N, pct_menina = pct(sexo == "F" & !is.na(sexo)),
  pct_branca = round(100 * sum(raca == "BRANCA", na.rm = TRUE) / sum(raca_ok(raca)), 1),
  pct_indigena = round(100 * sum(grepl("IND", raca)) / sum(raca_ok(raca)), 1),
  pct_raca_sem_info = pct(!raca_ok(raca)),
  pct_vacina_nascer = pct(vacina_nascer), media_doses_6m = round(mean(doses_ate_6m), 2),
  pct_penta1_90d = pct(penta1_90d)), by = .(uf, grupo)]
tab_c <- tab_c[order(match(uf, ordem), grupo)]
cat("\nC. Caracteristicas dos grupos, por estado\n"); print(as.data.frame(tab_c))

# D. Dose precoce por trimestre e estado
tab_d <- dcast(coorte[precoce == TRUE, .N, by = .(
  trimestre = paste0(year(data_precoce), " T", quarter(data_precoce)), uf)],
  trimestre ~ uf, value.var = "N", fill = 0L)
cat("\nD. Dose precoce por trimestre de aplicacao\n"); print(as.data.frame(tab_d))

# E. Idade, vacina e estrategia da dose precoce
tab_e <- coorte[precoce == TRUE, .(
  doses = .N, pct_codigo57 = pct(codigo57),
  pct_6a8m = pct(dias_precoce <= 273L), pct_335dias_ou_mais = pct(dias_precoce >= 335L),
  pct_dupla_viral = pct(vacina_precoce == 36L),
  pct_bloqueio = pct(estrategia_precoce %in% 3L),
  pct_intensificacao = pct(estrategia_precoce %in% 4L),
  pct_rotina = pct(estrategia_precoce %in% 1L)), by = uf][match(ordem, uf)][!is.na(uf)]
cat("\nE. Como foi a dose precoce\n"); print(as.data.frame(tab_e))

# F. Criancas elegiveis x nascidos vivos de 2024
nv <- rbindlist(lapply(names(ufs), function(u) {
  s <- tryCatch(suppressMessages(healthbR::sinasc_data(year = 2024, uf = ufs[[u]], vars = "CODMUNRES")),
                error = function(e) NULL)
  data.table(uf = ufs[[u]],
             nascidos_vivos = if (is.null(s)) NA_integer_ else
               sum(substr(as.character(s$CODMUNRES), 1, 2) == u, na.rm = TRUE))
}))
tab_f <- merge(nv, coorte[year(nasc) == 2024L, .(elegiveis = .N, precoce = sum(precoce)), by = uf],
               by = "uf", all.x = TRUE)[match(ordem, uf)]
tab_f[, `:=`(elegiveis_por_100nv = round(100 * elegiveis / nascidos_vivos, 1),
             cobertura_precoce_pct = round(100 * precoce / nascidos_vivos, 1))]
cat("\nF. Nascidos em 2024: elegiveis e cobertura da dose precoce\n"); print(as.data.frame(tab_f))

# G. Ha comparacao no mesmo municipio e mes de nascimento?
cel <- coorte[, .(p = sum(precoce), c = sum(!precoce)),
              by = .(uf, municipio, mes = format(nasc, "%Y-%m"))]
tab_g <- cel[, .(precoce_com_par = sum(p[c > 0]), precoce_sem_par = sum(p[c == 0]),
                 comparacao_com_par = sum(c[p > 0]), comparacao_sem_par = sum(c[p == 0])),
             by = uf][match(ordem, uf)][!is.na(uf)]
cat("\nG. Comparacao no mesmo municipio e mes de nascimento\n"); print(as.data.frame(tab_g))

tabelas <- list(A_fluxo = tab_a, B_grupos = tab_b, C_caracteristicas = tab_c,
                D_trimestre = tab_d, E_dose = tab_e, F_nascidos = tab_f, G_pares = tab_g)
for (nome in names(tabelas))
  fwrite(tabelas[[nome]], file.path(dir_saidas, paste0("passo6_", nome, ".csv")))
cat("\nPronto. Me mande as tabelas de A a G.\n")
