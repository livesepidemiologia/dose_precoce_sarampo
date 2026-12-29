# ============================================================
# PASSO 13. Onde e quando a dose precoce foi aplicada no Brasil
#
# Conta as vacinas contra sarampo em criancas menores de 1 ano, em todos
# os estados, por municipio de residencia, de janeiro de 2020 a julho de
# 2026. Os microdados por crianca comecam em 2020.
#
# Tambem conta a primeira dose da penta em junho de cada ano, para ver se
# o registro dos anos antigos e completo o bastante para o estudo.
#
# Serve para definir o periodo e os municipios do estudo ampliado.
# NAO olha a D1 nem a D2 e NAO altera arquivos dos passos anteriores.
#
# - AP, RR, PA, PR e SC de 2023 em diante: usa os arquivos do Passo 5.
# - O resto e baixado, mas so as doses que interessam.
# - Maio de 2025: usa o arquivo do Ministerio baixado no Passo 4.
# Se a internet cair ou voce parar, rode de novo: continua de onde parou.
# ============================================================
library(healthbR)
library(dplyr)
library(tidyr)
library(readr)
options(timeout = 7200, width = 200)
if (grepl("OneDrive", getwd(), ignore.case = TRUE)) stop("Abra o projeto fora do OneDrive.")

cinco  <- c("AP", "RR", "PA", "PR", "SC")
outros <- c("AC", "RO", "TO", "SE", "MS", "AL", "RN", "PI", "DF", "PB", "ES", "MT", "AM",
            "MA", "GO", "CE", "PE", "BA", "RS", "RJ", "MG", "SP")   # do menor para o maior
cod_uf <- c("11" = "RO", "12" = "AC", "13" = "AM", "14" = "RR", "15" = "PA", "16" = "AP", "17" = "TO",
            "21" = "MA", "22" = "PI", "23" = "CE", "24" = "RN", "25" = "PB", "26" = "PE", "27" = "AL",
            "28" = "SE", "29" = "BA", "31" = "MG", "32" = "ES", "33" = "RJ", "35" = "SP", "41" = "PR",
            "42" = "SC", "43" = "RS", "50" = "MS", "51" = "MT", "52" = "GO", "53" = "DF")
meses <- expand.grid(mes = 1:12, ano = 2020:2026) |>
  filter(ano * 100 + mes <= 202607)
v_sarampo <- c("24", "36", "56")
campos <- c("co_documento", "co_paciente", "co_municipio_paciente", "co_vacina",
            "co_dose_vacina", "co_estrategia_vacinacao", "dt_vacina", "nu_idade_paciente")

dir_cinco <- file.path("dados", "brutos", "sipni", "mensal")
dir_br    <- file.path("dados", "brutos", "sipni", "brasil_menor1")   # arquivos novos
dir_tab   <- file.path("saidas", "tabelas")
for (p in c(dir_br, dir_tab)) dir.create(p, recursive = TRUE, showWarnings = FALSE)
dir_zip   <- tools::R_user_dir("dose_zero_sarampo", "cache")
arq_zip   <- file.path(dir_zip, "vacinacao_mai_2025_csv.zip")

limpa_codigo <- function(x) sub("^0+(?=.)", "", sub("\\.0$", "", trimws(x)), perl = TRUE)
texto <- function(x) { r <- paste0(x); r[is.na(x)] <- NA_character_; r }
le <- function(a) tryCatch(suppressWarnings(readRDS(a)), error = function(e) NULL)
salva <- function(d, arquivo) {                      # grava, rele e confere
  d <- as.data.frame(lapply(d, texto), stringsAsFactors = FALSE)
  parte <- paste0(arquivo, ".parte")
  for (comprime in c(TRUE, FALSE)) {
    igual <- tryCatch({ saveRDS(d, parte, compress = comprime); identical(readRDS(parte), d) },
                      error = function(e) FALSE)
    if (igual) break
  }
  if (!igual || !file.rename(parte, arquivo)) stop("nao consegui gravar ", basename(arquivo))
}
# Doses contra sarampo com 0 ano e, em junho, a primeira dose da penta
so_menor1 <- function(d) d |>
  filter(limpa_codigo(co_vacina) %in% v_sarampo |
           (limpa_codigo(co_vacina) == "42" & limpa_codigo(co_dose_vacina) == "1" & substr(dt_vacina, 6, 7) == "06"),
         suppressWarnings(as.integer(nu_idade_paciente)) == 0L) |>
  select(any_of(campos))

# --- 1. Baixa o que falta, menos maio de 2025 ------------------
# Versao 2: a versao anterior abria a base inteira a cada mes, e isso levava
# mais de um minuto por arquivo. Agora a base e aberta uma vez so, e cada
# consulta traz um estado e um ano completos.
busca_v <- unique(c(v_sarampo, paste0(v_sarampo, ".0")))
busca_p <- c("42", "42.0")
busca_i <- c("0", "0.0", "00", "000")
base <- NULL
abre <- function() {
  cat("Abrindo a base na internet. Pode levar alguns minutos...\n")
  b <- suppressMessages(suppressWarnings(sipni_data(year = 2020:2026, month = 1:12, lazy = TRUE)))
  if (!all(c("ano", "mes", "uf") %in% names(b))) stop("a base abriu sem as colunas ano, mes e uf")
  base <<- b
}
baixa <- function(estado, um_ano, varios_meses) {
  if (is.null(base)) abre()
  um_ano <- as.character(um_ano); varios_meses <- sprintf("%02d", as.integer(varios_meses))
  base |>
    filter(uf == !!estado, ano == !!um_ano, mes %in% !!varios_meses,
           nu_idade_paciente %in% !!busca_i,
           co_vacina %in% !!busca_v | (mes == "06" & co_vacina %in% !!busca_p)) |>
    select(any_of(c(campos, "mes"))) |> collect() |>
    mutate(across(everything(), as.character))
}
fila <- merge(data.frame(uf = c(cinco, outros)), meses) |>
  filter(!(ano == 2025 & mes == 5), !(uf %in% cinco & ano >= 2023)) |>
  arrange(ano, match(uf, c(cinco, outros)), mes)
fila$arquivo <- file.path(dir_br, sprintf("%s_%d_%02d.rds", fila$uf, fila$ano, fila$mes))
pronto <- vapply(fila$arquivo, function(a) file.exists(a) && !is.null(le(a)), logical(1))
falta  <- fila[!pronto, ]
cat("Arquivos prontos:", sum(pronto), "de", nrow(fila), "\n")
erros <- character(0)
lotes <- distinct(falta, uf, ano)
if (nrow(lotes) > 0) {
  t_abre <- tryCatch({ abre(); NULL }, error = function(e) conditionMessage(e))
  if (!is.null(t_abre)) stop("Nao consegui abrir a base: ", t_abre, ". Rode de novo.")
}
inicio <- Sys.time()
for (i in seq_len(nrow(lotes))) {
  l <- lotes[i, ]; f <- falta[falta$uf == l$uf & falta$ano == l$ano, ]
  for (tentativa in 1:3) {
    d <- tryCatch(baixa(l$uf, l$ano, f$mes), error = function(e) e)
    if (!inherits(d, "error")) break
    base <- NULL; Sys.sleep(5 * tentativa)           # abre a base de novo
  }
  if (!inherits(d, "error") && !all(c("co_documento", "co_municipio_paciente", "mes") %in% names(d)))
    d <- simpleError("veio sem as colunas esperadas")
  if (!inherits(d, "error")) d <- tryCatch({
    for (k in seq_len(nrow(f)))
      salva(d[d$mes == sprintf("%02d", f$mes[k]), setdiff(names(d), "mes")], f$arquivo[k])
    d }, error = function(e) e)
  if (inherits(d, "error")) erros <- c(erros, sprintf("%s %d: %s", l$uf, l$ano, substr(conditionMessage(d), 1, 150)))
  gasto <- as.numeric(difftime(Sys.time(), inicio, units = "mins"))
  cat(sprintf("[%d/%d] %s %d - %s | faltam cerca de %.0f min\n", i, nrow(lotes), l$uf, l$ano,
              if (inherits(d, "error")) "FALHOU" else paste(nrow(d), "doses"),
              gasto / i * (nrow(lotes) - i)))
}

# --- 2. Maio de 2025, pais inteiro --------------------------
arq_maio <- file.path(dir_br, "BR_2025_05.rds")
le_maio <- function() {
  filtrado <- file.path(dir_zip, "maio2025_sarampo_brasil.csv")
  padroes  <- file.path(dir_zip, "padroes_sarampo.txt")
  caminho  <- function(x) normalizePath(x, winslash = "\\", mustWork = FALSE)
  if (!file.exists(filtrado)) {
    cat("Maio de 2025: separando as doses. A tela fica parada; espere...\n")
    writeLines(c("co_documento", paste0(";", busca_v, ";"), paste0(";\"", busca_v, "\";")), padroes)
    parte <- paste0(filtrado, ".parte")
    if (.Platform$OS.type == "windows") {
      sis <- file.path(Sys.getenv("SystemRoot"), "System32", fsep = "\\")
      bat <- file.path(dir_zip, "separa_sarampo.bat")
      writeLines(c("@echo off", paste0("\"", sis, "\\tar.exe\" -xOf \"", caminho(arq_zip), "\" | \"", sis,
        "\\findstr.exe\" /I /L /G:\"", caminho(padroes), "\" > \"", caminho(parte), "\"")), bat)
      status <- system2(Sys.getenv("COMSPEC"), c("/c", shQuote(caminho(bat), type = "cmd")))
    } else status <- system(paste("unzip -p", shQuote(arq_zip), "| LC_ALL=C grep -a -F -f",
                                  shQuote(padroes), ">", shQuote(parte)))
    if (status != 0 || !file.exists(parte) || file.size(parte) == 0) stop("nao consegui separar maio")
    if (!file.rename(parte, filtrado)) stop("nao consegui gravar maio separado")
  }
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
    d <- suppressWarnings(read_delim(x, delim = ";", progress = FALSE, col_types = cols(.default = "c")))
    if (nrow(d) != length(l))
      d <- suppressWarnings(read_delim(x, delim = ";", progress = FALSE, quote = "",
                                       col_types = cols(.default = "c"))) |>
        mutate(across(everything(), ~ gsub('"', "", .x, fixed = TRUE)))
    partes[[length(partes) + 1]] <- so_menor1(d)
    cat("Maio de 2025, linhas lidas:", round(total / 1e6, 1), "milhoes\n")
  }
  bind_rows(partes)
}
if (is.null(le(arq_maio))) {
  if (!file.exists(arq_zip)) erros <- c(erros, "Maio de 2025: arquivo do Passo 4 nao encontrado") else
    tryCatch(salva(le_maio(), arq_maio), error = function(e)
      erros <<- c(erros, paste("Maio de 2025:", conditionMessage(e))))
}

# --- 3. Junta tudo ------------------------------------------
arq_cinco <- merge(data.frame(uf = cinco), meses) |> filter(ano >= 2023, !(ano == 2025 & mes == 5))
arq_cinco <- file.path(dir_cinco, sprintf("%s_%d_%02d.rds", arq_cinco$uf, arq_cinco$ano, arq_cinco$mes))
sem <- arq_cinco[!file.exists(arq_cinco)]
if (length(sem) > 0) erros <- c(erros, paste("Falta arquivo do Passo 5:", basename(sem)))
le_menor1 <- function(a) {
  d <- le(a)
  if (is.null(d)) { erros <<- c(erros, paste("Arquivo com defeito:", basename(a))); return(NULL) }
  if (nrow(d) == 0) return(NULL)
  so_menor1(d)
}
vazios <- sum(vapply(fila$arquivo[file.exists(fila$arquivo)], function(a) NROW(le(a)) == 0L, logical(1)))
if (vazios > 0) cat("Meses sem nenhuma dose registrada:", vazios, "de", nrow(fila), "\n")
todos <- c(arq_cinco[file.exists(arq_cinco)], fila$arquivo[file.exists(fila$arquivo)],
           arq_maio[file.exists(arq_maio)])
d <- bind_rows(lapply(todos, le_menor1)) |>
  distinct(co_documento, .keep_all = TRUE) |>
  mutate(municipio = substr(trimws(co_municipio_paciente), 1, 6),
         uf = unname(cod_uf[substr(municipio, 1, 2)]),
         mes = substr(dt_vacina, 1, 7), ano = substr(dt_vacina, 1, 4),
         sarampo = limpa_codigo(co_vacina) %in% v_sarampo,
         dose_zero = limpa_codigo(co_dose_vacina) %in% "57",
         sem_codigo = is.na(co_paciente) | trimws(co_paciente) == "") |>
  filter(mes >= "2020-01", mes <= "2026-07")
penta <- filter(d, !sarampo)
d     <- filter(d, sarampo)
cat("\nDoses contra sarampo em menores de 1 ano:", nrow(d), "| sem UF de residencia:", sum(is.na(d$uf)),
    "| sem codigo do paciente:", sum(d$sem_codigo), "\n")
d <- filter(d, !is.na(uf))

# --- 4. Tabelas ---------------------------------------------
mostra <- function(titulo, t) { cat("\n", titulo, "\n", sep = ""); print(as.data.frame(t), row.names = FALSE) }
por_ano <- function(t) pivot_wider(t, names_from = ano, values_from = n, values_fill = 0L, names_sort = TRUE)
total   <- function(t) bind_rows(t, summarise(t, uf = "BRASIL", across(where(is.numeric), sum)))

tab_a <- total(por_ano(count(d, uf, ano)))
mostra("A. Doses contra sarampo em menores de 1 ano, por estado de residencia e ano", tab_a)
tab_b <- d |> group_by(ano) |>
  summarise(doses = n(), pct_como_dose_zero = round(100 * mean(dose_zero), 1),
            pct_cinco_estados = round(100 * mean(uf %in% cinco), 1),
            municipios_com_dose = n_distinct(municipio), .groups = "drop")
mostra("B. Resumo por ano", tab_b)
tab_c <- count(d, uf, municipio, ano, name = "doses")
mostra("C. Municipios, por numero de doses no ano",
  tab_c |> mutate(faixa = cut(doses, c(0, 9, 29, 99, 499, Inf), c("1 a 9", "10 a 29", "30 a 99", "100 a 499", "500 ou mais"))) |>
    count(faixa, ano) |> por_ano())
tab_d <- total(por_ano(count(filter(penta, !is.na(uf)), uf, ano)))
mostra("D. Primeira dose da penta em junho (serve para ver se o registro antigo e completo)", tab_d)
mostra("E. Penta de junho sem codigo do paciente ou sem municipio (%)",
  penta |> group_by(ano) |> summarise(sem_codigo = round(100 * mean(sem_codigo), 1),
                                      sem_municipio = round(100 * mean(is.na(uf)), 1), .groups = "drop"))
write_csv(tab_a, file.path(dir_tab, "passo13_A_estado_ano.csv"))
write_csv(tab_b, file.path(dir_tab, "passo13_B_ano.csv"))
write_csv(tab_c, file.path(dir_tab, "passo13_C_municipio_ano.csv"))
write_csv(tab_d, file.path(dir_tab, "passo13_D_penta_junho.csv"))

if (length(erros) > 0) {
  cat("\nATENCAO, faltou:\n"); cat(paste("-", erros), sep = "\n")
  cat("\nAs tabelas acima estao incompletas. Rode este script de novo: ele baixa so o que falta.\n")
} else cat("\nPronto. Passo 13 terminado. Me mande esta saida.\n")
