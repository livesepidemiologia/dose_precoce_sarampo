# ============================================================
# PASSO 4. Completa maio de 2025 sem usar o healthbR
#
# O healthbR instalado nao reconhece a coluna de UF do arquivo novo do
# Ministerio e devolve uma tabela vazia. Aqui lemos o arquivo direto.
#
# O arquivo (cerca de 1,4 GB) fica fora do OneDrive e e lido compactado,
# aos poucos, sem ocupar o disco com a versao aberta.
#
# Este script tambem NAO olha a D1.
# ============================================================

# --- 1. Pacotes e caminhos ----------------------------------
library(dplyr)
library(tidyr)
library(readr)
options(timeout = 7200)

uf_teste   <- "AP"
cod_uf     <- "16"
data_fim   <- as.Date("2026-10-31")
url_maio   <- paste0("https://s3.sa-east-1.amazonaws.com/ckan.saude.gov.br/",
                     "PNI/csv/vacinacao_mai_2025_csv.zip")

dir_dados  <- file.path("dados", "brutos", "sipni")
dir_saidas <- file.path("saidas", "tabelas")
dir_zip    <- tools::R_user_dir("dose_zero_sarampo", "cache")
dir.create(dir_zip, recursive = TRUE, showWarnings = FALSE)
arq_zip    <- file.path(dir_zip, "vacinacao_mai_2025_csv.zip")
arq_passo2 <- file.path(dir_dados, paste0("passo2_", uf_teste, ".rds"))
arq_maio   <- file.path(dir_dados, paste0("maio2025_", uf_teste, ".rds"))
arq_base   <- file.path(dir_dados, paste0("base_", uf_teste, ".rds"))
if (!file.exists(arq_passo2)) stop("Rode antes o 02_teste_nascimento_grupos.R")

v_sarampo <- c("24", "36", "56")
v_nascer  <- c("15", "9")
v_2meses  <- c("22", "42", "43", "29", "45", "65", "26", "59", "106", "107")
v_outras  <- c("41", "74", "14", "33")
vacinas   <- c(v_sarampo, v_nascer, v_2meses, v_outras)

limpa_codigo <- function(x) sub("^0+(?=.)", "", sub("\\.0$", "", trimws(x)), perl = TRUE)
bruto  <- readRDS(arq_passo2)
campos <- names(bruto)

# --- 2. Baixa o arquivo do Ministerio (uma vez so) ----------
if (!file.exists(arq_maio) && !file.exists(arq_zip)) {
  cat("Baixando maio de 2025 (cerca de 1,4 GB)...\n")
  parte <- paste0(arq_zip, ".parte")
  if (download.file(url_maio, parte, mode = "wb") != 0) stop("O download falhou.")
  file.rename(parte, arq_zip)
}

# --- 3. Le aos poucos e guarda so a UF ----------------------
le_maio <- function() {
  cat("Tamanho do arquivo:", round(file.size(arq_zip) / 1e9, 2), "GB\n")
  zip <- normalizePath(arq_zip)
  comando <- if (.Platform$OS.type == "windows") {
    paste(file.path(Sys.getenv("SystemRoot"), "System32", "tar.exe", fsep = "\\"),
          "-xOf", shQuote(zip, type = "cmd"))
  } else paste("unzip -p", shQuote(zip))

  con <- pipe(comando, open = "rb")
  on.exit(close(con))
  cabecalho <- readLines(con, n = 1, warn = FALSE)
  if (length(cabecalho) == 0) stop("Nao consegui abrir o arquivo compactado.")
  cabecalho <- sub("^\xef\xbb\xbf", "", cabecalho, useBytes = TRUE)
  nomes  <- gsub('"', "", strsplit(cabecalho, ";", fixed = TRUE)[[1]])
  col_uf <- intersect(c("sg_uf_estabelecimento", "sigla_uf_estabelecimento",
                        "uf_estabelecimento"), nomes)[1]
  falta <- setdiff(campos, nomes)
  if (is.na(col_uf) || length(falta) > 0) {
    cat("Colunas do arquivo:\n"); print(nomes)
    stop("Colunas diferentes do esperado. Me mande esta lista.")
  }

  padrao <- paste0('[;"]', uf_teste, '[;"]')
  partes <- list(); total <- 0
  repeat {
    linhas <- readLines(con, n = 200000, warn = FALSE, skipNul = TRUE)
    if (length(linhas) == 0) break
    total  <- total + length(linhas)
    linhas <- linhas[grepl(padrao, linhas, useBytes = TRUE)]
    if (length(linhas) > 0) {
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
      d <- d[toupper(d[[col_uf]]) %in% uf_teste, campos]
      d <- d |> filter(limpa_codigo(co_vacina) %in% vacinas,
                       suppressWarnings(as.integer(nu_idade_paciente)) <= 2)
      partes[[length(partes) + 1]] <- d
    }
    if (total %% 2e6 == 0) cat("Linhas lidas:", total / 1e6, "milhoes\n")
  }
  cat("Total de linhas do arquivo nacional:", total,
      "(esperado: perto de 32,7 milhoes)\n")
  bind_rows(partes)
}

if (file.exists(arq_maio)) {
  maio <- readRDS(arq_maio)
} else {
  maio <- le_maio()
  if (nrow(maio) == 0) stop("Nenhuma linha da UF. Me mande esta mensagem.")
  saveRDS(maio, arq_maio)
}
cat("Linhas de maio na UF (ate 2 anos):", nrow(maio), "\n")

# --- 4. Junta e confere -------------------------------------
completo <- bind_rows(bruto, maio) |> distinct(co_documento, .keep_all = TRUE)
saveRDS(completo, arq_base)

prepara <- function(d) {
  d |>
    mutate(across(c(co_vacina, co_dose_vacina), limpa_codigo),
           data  = as.Date(substr(dt_vacina, 1, 10)),
           idade = suppressWarnings(as.integer(nu_idade_paciente))) |>
    filter(!is.na(data), !is.na(co_paciente), trimws(co_paciente) != "")
}
conhecidos <- unique(bruto$co_paciente[substr(bruto$dt_vacina, 1, 7) != "2025-05"])

conta_mes <- function(d, nome, mes) {
  d <- prepara(d) |> filter(format(data, "%Y-%m") == mes)
  tibble(versao = nome, mes = mes, total = nrow(d),
         bcg = sum(d$co_vacina == "15"), penta = sum(d$co_vacina == "42"),
         triplice = sum(d$co_vacina == "24"),
         pct_codigo_conhecido = round(100 * mean(d$co_paciente %in% conhecidos), 1))
}
tab_a <- bind_rows(conta_mes(bruto, "antes", "2025-05"),
                   conta_mes(completo, "depois", "2025-05"),
                   conta_mes(completo, "vizinho", "2025-04"),
                   conta_mes(completo, "vizinho", "2025-06"))
cat("\nA. Maio de 2025, antes e depois\n"); print(as.data.frame(tab_a))

# --- 5. Grupos com a regra nova -----------------------------
# Retira o desfecho: dose contra sarampo com 1 ano ou mais
base <- prepara(completo) |> filter(!(co_vacina %in% v_sarampo & idade >= 1))

pista_a <- base |> filter(co_vacina %in% v_nascer, idade == 0) |>
  group_by(co_paciente) |> summarise(nasc_a = min(data), .groups = "drop")
pista_b <- base |>
  filter(co_vacina %in% v_2meses, co_dose_vacina == "1", idade == 0) |>
  group_by(co_paciente) |> summarise(nasc_b = min(data) - 60, .groups = "drop")
nasc <- full_join(pista_a, pista_b, by = "co_paciente") |>
  mutate(nasc = pmin(nasc_a, nasc_b, na.rm = TRUE), tem_nascer = !is.na(nasc_a))

residentes <- base |> filter(substr(co_municipio_paciente, 1, 2) == cod_uf) |>
  distinct(co_paciente)

grupos <- base |>
  semi_join(residentes, by = "co_paciente") |>
  inner_join(select(nasc, co_paciente, nasc, tem_nascer), by = "co_paciente") |>
  filter(nasc >= as.Date("2023-08-01"), nasc + 456 <= data_fim) |>
  mutate(dias = as.integer(data - nasc), sar = co_vacina %in% v_sarampo) |>
  group_by(co_paciente) |>
  summarise(tem_nascer = first(tem_nascer),
            d57     = any(sar & co_dose_vacina == "57" & between(dias, 180, 349)),
            precoce = any(sar & between(dias, 180, 349)),
            sar_fora = any(sar & !between(dias, 180, 349)),
            visita  = any(!sar & between(dias, 180, 349)), .groups = "drop") |>
  mutate(grupo = case_when(
    d57      ~ "1. Dose precoce, codigo 57",
    precoce  ~ "2. Dose precoce, outro nome",
    sar_fora ~ "3. Excluida: sarampo antes de 1 ano, idade incerta",
    visita   ~ "4. Comparacao",
    TRUE     ~ "5. Excluida: sem vacina de 6 a 11 meses"))

tab_b <- grupos |> group_by(grupo) |>
  summarise(criancas = n(),
            pct_com_vacina_ao_nascer = round(100 * mean(tem_nascer), 1),
            pct_outra_vacina_6a11m   = round(100 * mean(visita), 1), .groups = "drop")
cat("\nB. Grupos com 15 meses completos\n"); print(as.data.frame(tab_b))

# --- 6. Salva -----------------------------------------------
write_csv(tab_a, file.path(dir_saidas, "passo4_A_maio.csv"))
write_csv(tab_b, file.path(dir_saidas, "passo4_B_grupos.csv"))
cat("\nPronto. Me mande tudo a partir de 'Tamanho do arquivo'.\n")
