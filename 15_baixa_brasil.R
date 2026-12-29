# ============================================================
# PASSO 15. Baixa as doses de todo o Brasil, agosto/2020 a outubro/2026
#
# Vacinas usadas para estimar o nascimento, a dose precoce, a D1, a D2, os
# controles e as visitas dos 15 meses. Cada trimestre de cada estado vira um
# arquivo pequeno, so com numeros.
#
# - O codigo do paciente, ja anonimizado na fonte, vira um numero para ocupar menos espaco.
# - Maio de 2025 vem do arquivo do Ministerio baixado no Passo 4.
# - NAO mostra a D1 nem a D2 por grupo.
# Demora horas. Se parar, rode de novo: continua de onde estava.
# ============================================================
library(healthbR)
library(dplyr)
library(readr)
options(timeout = 7200, width = 200)
if (grepl("OneDrive", getwd(), ignore.case = TRUE)) stop("Abra o projeto fora do OneDrive.")

# --- 1. Preparacao ------------------------------------------
ufs <- c("AC", "AL", "AM", "AP", "BA", "CE", "DF", "ES", "GO", "MA", "MG", "MS", "MT", "PA",
         "PB", "PE", "PI", "PR", "RJ", "RN", "RO", "RR", "RS", "SC", "SE", "SP", "TO")
v_sarampo <- c(24, 36, 56)
v_idade0  <- c(v_sarampo, 15, 9, 22, 42, 43, 29, 45, 65, 26, 59, 106, 107, 41, 74, 14, 33)
v_idade1  <- c(v_sarampo, 26, 59, 106, 107, 41, 74, 14,     # 12 meses
               42, 43, 46, 47, 55, 34)                      # 15 meses: DTP, hepatite A, varicela
campos <- c("co_paciente", "tp_sexo_paciente", "no_raca_cor_paciente", "co_municipio_paciente", "co_vacina",
            "co_dose_vacina", "co_estrategia_vacinacao", "co_origem_registro", "dt_vacina", "nu_idade_paciente")
meses <- expand.grid(mes = 1:12, ano = 2020:2026) |>
  filter(ano * 100 + mes >= 202008, ano * 100 + mes <= 202610, !(ano == 2025 & mes == 5)) |>
  mutate(tri = (mes + 2) %/% 3)

dir_br  <- file.path("dados", "brutos", "sipni", "brasil")
dir_tab <- file.path("saidas", "tabelas")
for (p in c(dir_br, dir_tab)) dir.create(p, recursive = TRUE, showWarnings = FALSE)
dir_zip <- tools::R_user_dir("dose_zero_sarampo", "cache")
arq_zip <- file.path(dir_zip, "vacinacao_mai_2025_csv.zip")
if (!file.exists(arq_zip)) stop("Nao achei o arquivo de maio de 2025. Rode o Passo 4 antes.")

if (.Platform$OS.type == "windows") {
  ps <- function(x) suppressWarnings(as.numeric(sub(",", ".", system2("powershell",
          c("-NoProfile", "-Command", shQuote(x, type = "cmd")), stdout = TRUE)[1])))
  livre   <- tryCatch(ps("[math]::Round((Get-PSDrive C).Free/1GB,1)"), error = function(e) NA)
  memoria <- tryCatch(ps("[math]::Round((Get-CimInstance Win32_ComputerSystem).TotalPhysicalMemory/1GB,1)"),
                      error = function(e) NA)
  cat("Espaco livre no disco C:", livre, "GB | Memoria do computador:", memoria, "GB\n")
  if (!is.na(livre) && livre < 25) stop("Libere espaco: sao necessarios cerca de 25 GB livres.")
}

variantes <- function(v) unique(c(as.character(v), paste0(v, ".0"), sprintf("%02d", as.integer(v)),
                                  sprintf("%03d", as.integer(v))))
numero <- function(x) suppressWarnings(as.integer(sub("\\.0$", "", trimws(x))))
le <- function(a) tryCatch(suppressWarnings(readRDS(a)), error = function(e) NULL)
salva <- function(d, arquivo) {                      # grava, rele e confere
  parte <- paste0(arquivo, ".parte"); igual <- FALSE
  for (comprime in c(TRUE, FALSE)) {
    igual <- tryCatch({ saveRDS(d, parte, compress = comprime); identical(readRDS(parte), d) },
                      error = function(e) FALSE)
    if (igual) break
  }
  if (!igual || !file.rename(parte, arquivo)) stop("nao consegui gravar ", basename(arquivo))
}
# Codigo do paciente: os 13 ultimos digitos hexadecimais viram um numero
id_numero <- function(x) {
  u <- unique(x); h <- gsub("-", "", trimws(u), fixed = TRUE); n <- nchar(h)
  ok <- grepl("^[0-9a-fA-F]+$", h) & n >= 13
  if (length(u) > 100 && mean(ok) < 0.99) stop("codigo do paciente em formato inesperado, por exemplo com ", n[!ok][1], " caracteres")
  v <- rep(NA_real_, length(u))
  v[ok] <- strtoi(substr(h[ok], n[ok] - 12, n[ok] - 7), 16L) * 2^28 + strtoi(substr(h[ok], n[ok] - 6, n[ok]), 16L)
  v[match(x, u)]
}
compacta <- function(d) {
  d <- d[!is.na(d$co_paciente) & trimws(d$co_paciente) != "", ]
  raca <- toupper(substr(trimws(d$no_raca_cor_paciente), 1, 3))
  sexo <- toupper(substr(trimws(d$tp_sexo_paciente), 1, 1))
  r <- data.frame(
    id = id_numero(d$co_paciente),
    data = as.integer(as.Date(substr(d$dt_vacina, 1, 10))),
    idade = numero(d$nu_idade_paciente), vacina = numero(d$co_vacina), dose = numero(d$co_dose_vacina),
    estrategia = numero(d$co_estrategia_vacinacao), origem = numero(d$co_origem_registro),
    municipio = numero(substr(trimws(d$co_municipio_paciente), 1, 6)),
    sexo = match(sexo, c("F", "M")),
    raca = match(raca, c("BRA", "PRE", "PAR", "AMA", "IND")))
  r <- distinct(r[!is.na(r$id) & !is.na(r$data), ])
  rownames(r) <- NULL
  r
}
escolhe <- function(d) {                             # mesma regra da consulta, para maio de 2025
  i <- numero(d$nu_idade_paciente); v <- numero(d$co_vacina)
  d[(i %in% 0L & v %in% v_idade0) | (i %in% 1L & v %in% v_idade1) | (i %in% 2L & v %in% v_sarampo), ]
}

# --- 2. Download, por estado e trimestre --------------------
b0 <- variantes(v_idade0); b1 <- variantes(v_idade1); b2 <- variantes(v_sarampo)
i0 <- c("0", "0.0", "00", "000"); i1 <- c("1", "1.0", "01", "001"); i2 <- c("2", "2.0", "02", "002")
base <- NULL
abre <- function() {
  cat("Abrindo a base na internet. Pode levar alguns minutos...\n")
  b <- suppressMessages(suppressWarnings(sipni_data(year = 2020:2026, month = 1:12, lazy = TRUE)))
  if (!all(c("ano", "mes", "uf", campos) %in% names(b))) stop("a base abriu sem todas as colunas esperadas")
  base <<- b
}
baixa <- function(estado, um_ano, varios_meses) {
  if (is.null(base)) abre()
  um_ano <- as.character(um_ano); varios_meses <- sprintf("%02d", as.integer(varios_meses))
  base |>
    filter(uf == !!estado, ano == !!um_ano, mes %in% !!varios_meses,
           (nu_idade_paciente %in% !!i0 & co_vacina %in% !!b0) |
           (nu_idade_paciente %in% !!i1 & co_vacina %in% !!b1) |
           (nu_idade_paciente %in% !!i2 & co_vacina %in% !!b2)) |>
    select(all_of(campos)) |> collect() |>
    mutate(across(everything(), as.character)) |> as.data.frame()
}
lotes <- merge(data.frame(uf = ufs), distinct(meses, ano, tri)) |> arrange(ano, tri, uf)
lotes$arquivo <- file.path(dir_br, sprintf("%s_%d_T%d.rds", lotes$uf, lotes$ano, lotes$tri))
pronto <- vapply(lotes$arquivo, function(a) file.exists(a) && !is.null(le(a)), logical(1))
falta  <- lotes[!pronto, ]
cat("Arquivos prontos:", sum(pronto), "de", nrow(lotes), "\n")
erros <- character(0)
if (nrow(falta) > 0) {
  e <- tryCatch({ abre(); NULL }, error = function(e) conditionMessage(e))
  if (!is.null(e)) stop("Nao consegui abrir a base: ", e, ". Rode de novo.")
}
inicio <- Sys.time()
for (i in seq_len(nrow(falta))) {
  l <- falta[i, ]; m <- meses$mes[meses$ano == l$ano & meses$tri == l$tri]
  for (tentativa in 1:3) {
    d <- tryCatch(baixa(l$uf, l$ano, m), error = function(e) e)
    if (!inherits(d, "error")) break
    base <- NULL; Sys.sleep(5 * tentativa)
  }
  if (!inherits(d, "error")) d <- tryCatch({
    if (nrow(d) == 0) stop("veio vazio")
    d <- compacta(d); salva(d, l$arquivo); nrow(d) }, error = function(e) e)
  rotulo <- sprintf("%s %d T%d", l$uf, l$ano, l$tri)
  if (inherits(d, "error")) {
    erros <- c(erros, paste0(rotulo, ": ", substr(conditionMessage(d), 1, 150)))
    if (length(erros) >= 5 && length(erros) == i) stop("As 5 primeiras consultas falharam. Me mande esta mensagem: ", erros[1])
  }
  gasto <- as.numeric(difftime(Sys.time(), inicio, units = "mins"))
  cat(sprintf("[%d/%d] %s - %s | faltam cerca de %.0f min\n", i, nrow(falta), rotulo,
              if (inherits(d, "error")) "FALHOU" else paste(format(d, big.mark = "."), "doses"),
              gasto / i * (nrow(falta) - i)))
  if (i %% 20 == 0) invisible(gc(verbose = FALSE))
}

# --- 3. Maio de 2025, pais inteiro --------------------------
arq_maio <- file.path(dir_br, "BR_2025_M5.rds")
filtrado <- file.path(dir_zip, "maio2025_brasil.csv")
separa_maio <- function() {
  padroes <- file.path(dir_zip, "padroes_brasil.txt"); parte <- paste0(filtrado, ".parte")
  caminho <- function(x) normalizePath(x, winslash = "\\", mustWork = FALSE)
  v <- unique(c(v_idade0, v_idade1)); v <- c(v, paste0(v, ".0"))
  writeLines(c("co_documento", paste0(";", v, ";"), paste0(";\"", v, "\";")), padroes)
  cat("Maio de 2025: separando as doses. A tela fica parada por varios minutos; espere...\n")
  if (.Platform$OS.type == "windows") {
    sis <- file.path(Sys.getenv("SystemRoot"), "System32", fsep = "\\")
    bat <- file.path(dir_zip, "separa_brasil.bat")
    writeLines(c("@echo off", paste0("\"", sis, "\\tar.exe\" -xOf \"", caminho(arq_zip), "\" | \"", sis,
      "\\findstr.exe\" /I /L /G:\"", caminho(padroes), "\" > \"", caminho(parte), "\"")), bat)
    status <- system2(Sys.getenv("COMSPEC"), c("/c", shQuote(caminho(bat), type = "cmd")))
  } else status <- system(paste("unzip -p", shQuote(arq_zip), "| LC_ALL=C grep -a -F -f",
                                shQuote(padroes), ">", shQuote(parte)))
  if (status != 0 || !file.exists(parte) || file.size(parte) == 0) stop("nao consegui separar maio")
  if (!file.rename(parte, filtrado)) stop("nao consegui gravar maio separado")
}
le_maio <- function() {
  if (!file.exists(filtrado)) separa_maio()
  con <- file(filtrado, open = "rb"); on.exit(close(con))
  nomes <- gsub('"', "", strsplit(sub("\r$", "", sub("^\xef\xbb\xbf", "", readLines(con, 1, warn = FALSE),
                                                    useBytes = TRUE)), ";", fixed = TRUE)[[1]])
  if (!all(campos %in% nomes)) stop("maio: cabecalho diferente do esperado")
  partes <- list(); total <- 0
  repeat {
    l <- readLines(con, n = 200000, warn = FALSE, skipNul = TRUE)
    if (length(l) == 0) break
    total <- total + length(l)
    l <- sub("\r$", "", l, useBytes = TRUE); Encoding(l) <- "latin1"
    x <- I(paste(c(paste(nomes, collapse = ";"), enc2utf8(l)), collapse = "\n"))
    d <- suppressWarnings(read_delim(x, delim = ";", progress = FALSE, col_types = cols(.default = "c"),
                                     col_select = all_of(campos)))
    if (nrow(d) != length(l))
      d <- suppressWarnings(read_delim(x, delim = ";", progress = FALSE, quote = "", col_types = cols(.default = "c"),
                                       col_select = all_of(campos))) |>
        mutate(across(everything(), ~ gsub('"', "", .x, fixed = TRUE)))
    partes[[length(partes) + 1]] <- compacta(as.data.frame(escolhe(d)))
    if (length(partes) %% 5 == 0) cat("Maio de 2025, linhas lidas:", round(total / 1e6, 1), "milhoes\n")
  }
  distinct(bind_rows(partes))
}
if (is.null(le(arq_maio)))
  tryCatch({ salva(le_maio(), arq_maio); unlink(filtrado) },
           error = function(e) erros <<- c(erros, paste("Maio de 2025:", conditionMessage(e))))

# --- 4. Conferencia, sem olhar a D1 -------------------------
cat("\nConferindo os arquivos...\n")
arqs <- list.files(dir_br, "^[A-Z]{2}_[0-9]{4}_(T[1-4]|M5)\\.rds$", full.names = TRUE)
conta <- bind_rows(lapply(arqs, function(a) {
  d <- le(a); if (is.null(d)) { erros <<- c(erros, paste("Arquivo com defeito:", basename(a))); return(NULL) }
  d |> group_by(mes = format(as.Date(data, origin = "1970-01-01"), "%Y-%m")) |>
    summarise(doses = n(), penta_1a = sum(vacina == 42L & dose %in% 1L & idade == 0L),
              visita_15m = sum(vacina %in% c(46L, 47L, 55L, 34L) & idade == 1L),
              sem_municipio = sum(is.na(municipio)), .groups = "drop")
}))
tab <- conta |> filter(mes >= "2020-08", mes <= "2026-10") |> group_by(mes) |>
  summarise(across(everything(), sum), .groups = "drop") |>
  mutate(pct_sem_municipio = round(100 * sem_municipio / doses, 1)) |> select(-sem_municipio)
cat("\nA. Doses por mes, Brasil\n"); print(as.data.frame(tab), row.names = FALSE)
cat("\nTotal de doses:", format(sum(tab$doses), big.mark = "."), "| Tamanho dos arquivos:",
    round(sum(file.size(arqs)) / 1e9, 2), "GB\n")
write_csv(tab, file.path(dir_tab, "passo15_doses_mes.csv"))
if (length(erros) > 0) {
  cat("\nATENCAO, faltou:\n"); cat(paste("-", erros), sep = "\n")
  cat("\nRode este script de novo: ele baixa so o que falta.\n")
} else cat("\nPronto. Passo 15 terminado. Me mande a tabela A.\n")
