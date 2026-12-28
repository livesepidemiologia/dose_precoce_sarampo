# ============================================================
# PASSO 5. Baixa os dados dos cinco estados da analise principal
#          Amapa, Roraima, Para, Parana e Santa Catarina
#
# - Guarda um arquivo por estado e mes. Se a internet cair, rode de
#   novo: ele continua de onde parou.
# - Maio de 2025 vem do arquivo do Ministerio que o Passo 4 ja baixou.
#   Versao 2: o Windows separa antes as linhas dos cinco estados, porque
#   ler o arquivo compactado direto pelo RStudio e muito lento.
# - Versao 3: abre cada arquivo pronto. O que estiver com defeito e
#   baixado de novo.
# - Versao 4: transforma tudo em texto simples antes de gravar, rele o
#   arquivo e, se nao ficar identico, tenta outros modos de gravacao.
# - So traz criancas de ate 2 anos e as vacinas do protocolo.
# - NAO olha a D1. No fim, mostra so a contagem de doses por mes.
#
# Antes: projeto fora do OneDrive e aberto pelo arquivo .Rproj.
# ============================================================

# --- 1. Pacotes e pastas ------------------------------------
library(healthbR)
library(dplyr)
library(tidyr)
library(readr)
options(timeout = 7200)

if (grepl("OneDrive", getwd(), ignore.case = TRUE)) {
  stop("O projeto ainda esta no OneDrive. Abra a copia em uma pasta local.")
}

ufs        <- c("AP", "RR", "SC", "PA", "PR")   # do menor para o maior
periodo    <- expand.grid(mes = 1:12, ano = 2023:2026) |>
  filter(!(ano == 2026 & mes > 10), !(ano == 2025 & mes == 5))
dir_mes    <- file.path("dados", "brutos", "sipni", "mensal")
dir_saidas <- file.path("saidas", "tabelas")
dir.create(dir_mes,    recursive = TRUE, showWarnings = FALSE)
dir.create(dir_saidas, recursive = TRUE, showWarnings = FALSE)
arq_zip    <- file.path(tools::R_user_dir("dose_zero_sarampo", "cache"),
                        "vacinacao_mai_2025_csv.zip")

vacinas <- c("24", "36", "56",                         # contra sarampo
             "15", "9",                                # BCG, hepatite B
             "22", "42", "43", "29", "45", "65",       # vacinas dos 2 meses
             "26", "59", "106", "107",                 # pneumococicas
             "41", "74", "14", "33")                   # meningo, febre amarela, gripe

campos <- c("co_documento", "co_paciente", "tp_sexo_paciente",
            "no_raca_cor_paciente", "co_municipio_paciente",
            "co_municipio_estabelecimento", "co_vacina", "co_dose_vacina",
            "co_estrategia_vacinacao", "co_origem_registro",
            "dt_vacina", "nu_idade_paciente")

limpa_codigo  <- function(x) sub("^0+(?=.)", "", sub("\\.0$", "", trimws(x)), perl = TRUE)
nome_arquivo  <- function(uf, ano, mes) file.path(dir_mes, sprintf("%s_%d_%02d.rds", uf, ano, mes))
# Copia de verdade cada coluna; arrow e readr entregam colunas "preguicosas"
texto_simples <- function(x) {
  r <- paste0(x)
  r[is.na(x)] <- NA_character_
  r
}
salva <- function(d, arquivo) {          # so vale depois de gravado e relido
  d     <- as.data.frame(lapply(d, texto_simples), stringsAsFactors = FALSE)
  parte <- paste0(arquivo, ".parte")
  modos <- list(
    function() saveRDS(d, parte),
    function() saveRDS(d, parte, compress = FALSE),
    function() saveRDS(d, parte, ascii = TRUE, compress = FALSE))
  for (m in seq_along(modos)) {
    igual <- tryCatch({ modos[[m]](); identical(readRDS(parte), d) },
                      error = function(e) FALSE)
    if (igual) break
    cat("  Gravacao com defeito em", basename(arquivo), "- tentando outro modo\n")
  }
  if (!igual) stop("nao consegui gravar ", basename(arquivo))
  if (!file.rename(parte, arquivo)) stop("nao consegui renomear ", basename(arquivo))
}

conta <- function(arquivo) {
  d <- readRDS(arquivo)
  v <- limpa_codigo(d$co_vacina)
  tibble(uf = substr(basename(arquivo), 1, 2),
         mes = gsub("_", "-", substr(basename(arquivo), 4, 10)),
         linhas = nrow(d), bcg = sum(v == "15"), penta = sum(v == "42"),
         triplice = sum(v == "24"),
         estranhas = sum(!v %in% vacinas |
                           !suppressWarnings(as.integer(d$nu_idade_paciente)) %in% 0:2),
         sem_data = sum(is.na(suppressWarnings(
           as.Date(substr(d$dt_vacina, 1, 10), format = "%Y-%m-%d")))),
         sem_municipio = sum(is.na(d$co_municipio_paciente) |
                               trimws(d$co_municipio_paciente) == ""),
         campos_faltando = paste(setdiff(campos, names(d)), collapse = " "))
}

# Abre cada arquivo e guarda a contagem. Com defeito, volta para a fila
contagem <- list()
confere <- function(arquivos) {
  for (a in arquivos) {
    r <- tryCatch(suppressWarnings(conta(a)), error = function(e) NULL)
    if (is.null(r) || r$linhas == 0 || r$estranhas > 0 || r$campos_faltando != "") {
      cat("Com defeito, vai refazer:", basename(a), "\n")
    } else contagem[[basename(a)]] <<- r
  }
}
esta_bom <- function(arquivos) basename(arquivos) %in% names(contagem)

existentes <- list.files(dir_mes, "\\.rds$", full.names = TRUE)
cat("Conferindo", length(existentes), "arquivos. Pode levar alguns minutos...\n")
confere(existentes)

# --- 2. Todos os meses, menos maio de 2025 ------------------
codigos_busca <- unique(c(vacinas, paste0(vacinas, ".0"), sprintf("%02d", as.integer(vacinas))))
idades_busca  <- c(as.character(0:2), paste0(0:2, ".0"), sprintf("%02d", 0:2), sprintf("%03d", 0:2))

baixa_mes <- function(uf, ano, mes) {
  suppressMessages(suppressWarnings(
    sipni_data(year = ano, uf = uf, month = mes, lazy = TRUE) |>
      filter(co_vacina %in% codigos_busca, nu_idade_paciente %in% idades_busca) |>
      select(any_of(campos)) |>
      collect())) |>
    mutate(across(everything(), as.character))
}

fila <- merge(data.frame(uf = ufs), periodo) |>
  arrange(match(uf, ufs), ano, mes)
fila$arquivo <- mapply(nome_arquivo, fila$uf, fila$ano, fila$mes)
falta <- fila[!esta_bom(fila$arquivo), ]
cat("Arquivos prontos:", nrow(fila) - nrow(falta), "de", nrow(fila), "\n")

erros <- character(0)
for (i in seq_len(nrow(falta))) {
  f <- falta[i, ]
  rotulo <- sprintf("%s %02d/%d", f$uf, f$mes, f$ano)
  for (tentativa in 1:3) {
    d <- tryCatch(baixa_mes(f$uf, f$ano, f$mes), error = function(e) e)
    if (!inherits(d, "error")) break
    Sys.sleep(10 * tentativa)
  }
  if (inherits(d, "error") || nrow(d) == 0) {
    motivo <- if (inherits(d, "error")) conditionMessage(d) else "veio vazio"
    erros  <- c(erros, paste0(rotulo, ": ", substr(motivo, 1, 200)))
    cat("[", i, "/", nrow(falta), "]", rotulo, "FALHOU\n")
  } else {
    ok <- tryCatch({ salva(d, f$arquivo); TRUE }, error = function(e) {
      erros <<- c(erros, paste0(rotulo, ": ", conditionMessage(e))); FALSE })
    cat("[", i, "/", nrow(falta), "]", rotulo, "-", nrow(d), "linhas",
        if (ok) "\n" else "NAO GRAVOU\n")
  }
}

# --- 3. Maio de 2025, pelo arquivo do Ministerio ------------
arq_filtrado <- file.path(dirname(arq_zip), "maio2025_cinco_estados.csv")
arq_padroes  <- file.path(dirname(arq_zip), "padroes.txt")
no_windows   <- .Platform$OS.type == "windows"
caminho      <- function(x) normalizePath(x, winslash = "\\", mustWork = FALSE)

# Separa as linhas dos cinco estados fora do R
separa_maio <- function() {
  cat("Maio de 2025: separando os cinco estados. A tela fica parada; espere...\n")
  # "co_documento" faz o cabecalho vir junto, na primeira linha
  writeLines(c("co_documento", paste0(";", ufs, ";"), paste0(";\"", ufs, "\";")), arq_padroes)
  parte <- paste0(arq_filtrado, ".parte")
  inicio <- Sys.time()
  if (no_windows) {
    sis <- file.path(Sys.getenv("SystemRoot"), "System32", fsep = "\\")
    bat <- file.path(dirname(arq_zip), "separa_maio.bat")
    writeLines(c("@echo off", paste0(
      "\"", sis, "\\tar.exe\" -xOf \"", caminho(arq_zip), "\" | \"",
      sis, "\\findstr.exe\" /I /L /G:\"", caminho(arq_padroes), "\" > \"",
      caminho(parte), "\"")), bat)
    status <- system2(Sys.getenv("COMSPEC"), c("/c", shQuote(caminho(bat), type = "cmd")))
  } else {
    status <- system(paste("unzip -p", shQuote(arq_zip), "| LC_ALL=C grep -a -F -f",
                           shQuote(arq_padroes), ">", shQuote(parte)))
  }
  if (status != 0 || !file.exists(parte) || file.size(parte) == 0) {
    stop("Nao consegui separar os estados (codigo ", status, ").")
  }
  if (!file.rename(parte, arq_filtrado)) stop("Nao consegui gravar o arquivo separado.")
  cat("Separado em", round(as.numeric(difftime(Sys.time(), inicio, units = "mins")), 1),
      "minutos:", round(file.size(arq_filtrado) / 1e9, 2), "GB\n")
}

le_maio <- function(ufs_ler) {
  if (!file.exists(arq_filtrado)) separa_maio()
  con <- file(arq_filtrado, open = "rb")
  aberto <- TRUE
  on.exit(if (aberto) close(con))
  cabecalho <- sub("^\xef\xbb\xbf", "", readLines(con, n = 1, warn = FALSE), useBytes = TRUE)
  nomes  <- gsub('"', "", strsplit(sub("\r$", "", cabecalho), ";", fixed = TRUE)[[1]])
  col_uf <- intersect(c("sg_uf_estabelecimento", "sigla_uf_estabelecimento",
                        "uf_estabelecimento"), nomes)[1]
  if (is.na(col_uf)) stop("Nao achei a coluna de UF no arquivo de maio.")

  partes <- list(); total <- 0
  repeat {
    linhas <- readLines(con, n = 200000, warn = FALSE, skipNul = TRUE)
    if (length(linhas) == 0) break
    total  <- total + length(linhas)
    linhas <- sub("\r$", "", linhas, useBytes = TRUE)
    Encoding(linhas) <- "latin1"
    texto <- I(paste(c(paste(nomes, collapse = ";"), enc2utf8(linhas)), collapse = "\n"))
    d <- suppressWarnings(read_delim(texto, delim = ";", progress = FALSE,
                                     col_types = cols(.default = "c")))
    # Aspas sem par fazem a leitura engolir linhas; nesse caso, le sem aspas
    if (nrow(d) != length(linhas)) {
      d <- suppressWarnings(read_delim(texto, delim = ";", progress = FALSE, quote = "",
                                       col_types = cols(.default = "c"))) |>
        mutate(across(everything(), ~ gsub('"', "", .x, fixed = TRUE)))
    }
    d$uf_arquivo <- toupper(d[[col_uf]])
    partes[[length(partes) + 1]] <- d |>
      filter(uf_arquivo %in% ufs_ler, limpa_codigo(co_vacina) %in% vacinas,
             suppressWarnings(as.integer(nu_idade_paciente)) <= 2) |>
      select(any_of(c("uf_arquivo", campos)))
    cat("Maio de 2025, linhas lidas:", round(total / 1e6, 1), "milhoes\n")
  }
  close(con); aberto <- FALSE
  maio <- bind_rows(partes)

  # Confere com o Amapa do Passo 4, que leu o arquivo inteiro
  arq_ap <- file.path("dados", "brutos", "sipni", "maio2025_AP.rds")
  if ("AP" %in% ufs_ler && file.exists(arq_ap)) {
    antes <- nrow(readRDS(arq_ap)); agora <- sum(maio$uf_arquivo == "AP")
    cat("Conferencia do Amapa em maio: Passo 4 =", antes, "| agora =", agora, "\n")
    if (agora != antes) {
      file.remove(arq_filtrado)
      stop("O Amapa nao bateu com o Passo 4. Nada de maio foi gravado.")
    }
  }
  maio
}

falta_maio <- ufs[!esta_bom(nome_arquivo(ufs, 2025L, 5L))]
if (length(falta_maio) > 0) {
  if (!file.exists(arq_zip)) {
    erros <- c(erros, "Maio de 2025: arquivo nao encontrado. Rode antes o 04_maio_2025.R")
  } else {
    maio <- tryCatch(le_maio(falta_maio), error = function(e) {
      erros <<- c(erros, paste("Maio de 2025:", conditionMessage(e))); NULL })
    if (!is.null(maio)) for (u in falta_maio) {
      d <- maio |> filter(uf_arquivo == u) |> select(-uf_arquivo)
      if (nrow(d) == 0) erros <- c(erros, paste("Maio de 2025 vazio em", u)) else
        tryCatch(salva(d, nome_arquivo(u, 2025L, 5L)), error = function(e)
          erros <<- c(erros, paste0("Maio de 2025 ", u, ": ", conditionMessage(e))))
    }
  }
}

# --- 4. Confere: doses por mes (sem separar por grupo) ------
prontos <- list.files(dir_mes, "\\.rds$", full.names = TRUE)
confere(prontos[!esta_bom(prontos)])
ruins <- basename(prontos[!esta_bom(prontos)])
if (length(ruins) > 0) erros <- c(erros, paste("Arquivo com defeito:", ruins))
tab_a <- bind_rows(contagem) |> arrange(match(uf, ufs), mes)
write_csv(tab_a, file.path(dir_saidas, "passo5_A_doses_mes.csv"))

tab_b <- tab_a |> group_by(uf) |>
  summarise(meses = n(), linhas = sum(linhas), mediana_penta = median(penta),
            menor_penta = min(penta), mes_menor_penta = mes[which.min(penta)],
            sem_data = sum(sem_data),
            pct_sem_municipio = round(100 * sum(sem_municipio) / sum(linhas), 1),
            campos_faltando = paste(unique(campos_faltando[campos_faltando != ""]),
                                    collapse = " | "), .groups = "drop")
cat("\nB. Resumo por estado (esperado: 46 meses em cada um)\n")
print(as.data.frame(tab_b))

# Meses com menos da metade da mediana de penta do estado
tab_c <- tab_a |> group_by(uf) |> filter(penta < 0.5 * median(penta)) |> ungroup() |>
  select(uf, mes, linhas, bcg, penta, triplice)
cat("\nC. Meses suspeitos de falha\n")
if (nrow(tab_c) == 0) cat("Nenhum\n") else print(as.data.frame(tab_c))
write_csv(tab_b, file.path(dir_saidas, "passo5_B_resumo.csv"))

if (length(erros) > 0) {
  cat("\nFaltou baixar:\n"); cat(paste("-", erros), sep = "\n")
  cat("\nRode este script de novo. Ele baixa so o que falta.\n")
} else {
  cat("\nPronto. Me mande as tabelas B e C.\n")
}
