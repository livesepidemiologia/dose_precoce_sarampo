# ============================================================
# PASSO 14. Com que nome a dose precoce foi registrada, e desde quando o
#           registro e completo
#
# Parte 1 (rapida, sem internet): usa os arquivos do Passo 13 e mostra o
# nome dado a dose em cada ano, a estrategia e as repeticoes.
# Parte 2 (internet): conta a primeira dose da penta mes a mes, de julho de
# 2020 a junho de 2021, para escolher o primeiro mes de nascimento.
#
# NAO olha a D1 nem a D2. Pode ser rodado de novo a qualquer momento.
# ============================================================
library(healthbR)
library(dplyr)
library(tidyr)
library(readr)
options(timeout = 7200, width = 200)
dir_br    <- file.path("dados", "brutos", "sipni", "brasil_menor1")
dir_cinco <- file.path("dados", "brutos", "sipni", "mensal")
dir_tab   <- file.path("saidas", "tabelas")
v_sarampo <- c("24", "36", "56")
limpa_codigo <- function(x) sub("^0+(?=.)", "", sub("\\.0$", "", trimws(x)), perl = TRUE)
mostra <- function(titulo, t) { cat("\n", titulo, "\n", sep = ""); print(as.data.frame(t), row.names = FALSE) }
nome_dose <- c("1" = "1a dose", "2" = "2a dose", "3" = "3a dose", "8" = "Dose", "9" = "Unica",
               "36" = "Dose inicial", "37" = "Dose adicional", "38" = "Reforco", "57" = "Dose zero")

# --- 1. Nome da dose, com os arquivos ja baixados -----------
arq <- list.files(dir_br, "^[A-Z]{2}_[0-9]{4}_[0-9]{2}\\.rds$", full.names = TRUE)
cin <- list.files(dir_cinco, "^(AP|RR|PA|PR|SC)_202[3-6]_[0-9]{2}\\.rds$", full.names = TRUE)
cin <- cin[!grepl("_2025_05", cin) & !grepl("_2026_(08|09|10|11|12)", cin)]
if (length(arq) < 1890) stop("Rode antes o Passo 13 ate o fim.")
cat("Lendo", length(arq) + length(cin), "arquivos...\n")
le <- function(a) {
  d <- readRDS(a)
  if (nrow(d) == 0) return(NULL)
  d |> filter(limpa_codigo(co_vacina) %in% v_sarampo, suppressWarnings(as.integer(nu_idade_paciente)) == 0L) |>
    transmute(co_documento, co_paciente, uf_mun = substr(trimws(co_municipio_paciente), 1, 2),
              dose = limpa_codigo(co_dose_vacina), estrategia = limpa_codigo(co_estrategia_vacinacao),
              data = substr(dt_vacina, 1, 10))
}
d <- bind_rows(lapply(c(arq, cin), le)) |> distinct(co_documento, .keep_all = TRUE) |>
  mutate(ano = substr(data, 1, 4)) |> filter(ano >= "2020", ano <= "2026")

nome_est <- c("1" = "Rotina", "3" = "Bloqueio", "4" = "Intensificacao", "9" = "Monitoramento")

pct_ano <- function(x) x |> group_by(ano) |> mutate(pct = round(100 * n / sum(n), 1)) |> ungroup()
rot <- function(x) ifelse(is.na(nome_dose[x]), paste("codigo", x), nome_dose[x])
a <- d |> mutate(dose = unname(rot(dose))) |> count(ano, dose) |> pct_ano()
mostra("A. Nome da dose precoce no registro, por ano (%)",
  a |> select(-n) |> pivot_wider(names_from = ano, values_from = pct, values_fill = 0) |> arrange(desc(`2021`)))
mostra("A2. O mesmo, so em Sao Paulo (%)",
  d |> filter(uf_mun == "35") |> mutate(dose = unname(rot(dose))) |> count(ano, dose) |> pct_ano() |>
    select(-n) |> pivot_wider(names_from = ano, values_from = pct, values_fill = 0) |> arrange(desc(`2021`)))
mostra("B. Estrategia de vacinacao, por ano (%)",
  d |> mutate(estrategia = unname(ifelse(is.na(nome_est[estrategia]), paste("codigo", estrategia), nome_est[estrategia]))) |>
    count(ano, estrategia) |> pct_ano() |> filter(pct >= 0.5) |> select(-n) |>
    pivot_wider(names_from = ano, values_from = pct, values_fill = 0))
mostra("C. Criancas e repeticoes",
  d |> group_by(ano) |> summarise(registros = n(), criancas = n_distinct(co_paciente),
    mesma_crianca_mesmo_dia = sum(duplicated(paste(co_paciente, data))), .groups = "drop"))
mostra("D. Numero de doses contra sarampo antes de 1 ano, por crianca",
  d |> distinct(co_paciente, data) |> count(co_paciente, name = "doses") |>
    mutate(doses = pmin(doses, 4L)) |> count(doses, name = "criancas"))
write_csv(a, file.path(dir_tab, "passo14_A_nome_dose.csv"))

# --- 2. Penta mes a mes, 2020 e 2021 ------------------------
cat("\nAbrindo a base na internet. Pode levar alguns minutos...\n")
base <- suppressMessages(suppressWarnings(sipni_data(year = 2020:2021, month = 1:12, lazy = TRUE)))
meses <- data.frame(ano = c(rep("2020", 6), rep("2021", 6)), mes = sprintf("%02d", c(7:12, 1:6)))
res <- NULL
for (i in seq_len(nrow(meses))) {
  um_ano <- meses$ano[i]; um_mes <- meses$mes[i]
  x <- tryCatch(suppressWarnings(base |>
      filter(ano == !!um_ano, mes == !!um_mes, co_vacina %in% !!c("42", "42.0"),
             nu_idade_paciente %in% !!c("0", "0.0", "00", "000")) |>
      select(any_of(c("co_documento", "co_dose_vacina", "co_paciente"))) |> collect()), error = function(e) e)
  if (inherits(x, "error")) { cat(um_ano, um_mes, "FALHOU:", substr(conditionMessage(x), 1, 100), "\n"); next }
  x <- filter(x, limpa_codigo(as.character(co_dose_vacina)) == "1")
  res <- bind_rows(res, data.frame(mes = paste0(um_ano, "-", um_mes), penta_1a_dose = n_distinct(x$co_documento)))
  cat("Penta", um_ano, um_mes, "-", n_distinct(x$co_documento), "\n")
}
if (!is.null(res)) {
  mostra("E. Primeira dose da penta, por mes (em junho de 2021 a 2026: 183 a 197 mil)", res)
  write_csv(res, file.path(dir_tab, "passo14_E_penta_mes.csv"))
}
cat("\nPronto. Passo 14 terminado. Me mande esta saida.\n")
