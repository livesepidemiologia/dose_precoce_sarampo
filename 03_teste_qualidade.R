# ============================================================
# PASSO 3. Corrige maio de 2025 e testa a qualidade do registro
#
# Perguntas:
#  A) O arquivo do Ministerio completa maio de 2025?
#  B) Ha mais codigos de paciente do que nascidos vivos?
#     (se sim, a mesma crianca pode ter mais de um codigo)
#  C) As criancas continuam aparecendo depois dos 12 meses?
#  D) Com que idade foi a dose lancada com outro nome?
#
# Este script tambem NAO olha a D1.
# Antes, rode o Passo 2 (ele salva o arquivo que usamos aqui).
#
# Maio de 2025: baixa um arquivo nacional de cerca de 1,4 GB, uma vez so.
# ============================================================

# --- 1. Pacotes e caminhos ----------------------------------
library(healthbR)
library(dplyr)
library(tidyr)
library(readr)
options(timeout = 7200)

uf_teste   <- "AP"
cod_uf     <- "16"
data_fim   <- as.Date("2026-10-31")
dir_dados  <- file.path("dados", "brutos", "sipni")
dir_saidas <- file.path("saidas", "tabelas")
arq_passo2 <- file.path(dir_dados, paste0("passo2_", uf_teste, ".rds"))
arq_maio   <- file.path(dir_dados, paste0("maio2025_", uf_teste, ".rds"))
if (!file.exists(arq_passo2)) stop("Rode antes o 02_teste_nascimento_grupos.R")

v_sarampo <- c("24", "36", "56")
v_nascer  <- c("15", "9")
v_2meses  <- c("22", "42", "43", "29", "45", "65", "26", "59", "106", "107")
v_outras  <- c("41", "74", "14", "33")
vacinas   <- c(v_sarampo, v_nascer, v_2meses, v_outras)

limpa_codigo <- function(x) sub("^0+(?=.)", "", sub("\\.0$", "", trimws(x)), perl = TRUE)

bruto  <- readRDS(arq_passo2)
campos <- names(bruto)

# --- 2. Maio de 2025 pelo arquivo do Ministerio -------------
if (!file.exists(arq_maio)) {
  cat("Baixando maio de 2025. Pode demorar bastante...\n")
  maio <- tryCatch(
    sipni_data(year = 2025, uf = uf_teste, month = 5,
               vars = campos, source = "datasus", parse = FALSE) |>
      select(any_of(campos)) |>
      mutate(across(everything(), as.character)) |>
      filter(limpa_codigo(co_vacina) %in% vacinas,
             suppressWarnings(as.integer(nu_idade_paciente)) <= 2),
    error = function(e) {
      cat("\nNao consegui baixar maio de 2025. Mensagem:\n", conditionMessage(e), "\n")
      NULL
    })
  if (!is.null(maio) && nrow(maio) > 0) saveRDS(maio, arq_maio)
} else {
  maio <- readRDS(arq_maio)
}
tem_maio <- !is.null(maio) && nrow(maio) > 0

prepara <- function(d) {
  d |>
    mutate(across(c(co_vacina, co_dose_vacina), limpa_codigo),
           data  = as.Date(substr(dt_vacina, 1, 10)),
           idade = suppressWarnings(as.integer(nu_idade_paciente))) |>
    filter(!is.na(data), !is.na(co_paciente), trimws(co_paciente) != "")
}

antes <- prepara(bruto)
base  <- if (tem_maio) bind_rows(antes, prepara(maio)) else antes
base  <- distinct(base, co_documento, .keep_all = TRUE)

# Tabela A: maio de 2025 antes e depois
conta_maio <- function(d, nome) {
  d <- distinct(d, co_documento, .keep_all = TRUE) |>
    filter(format(data, "%Y-%m") == "2025-05")
  tibble(versao = nome, total = nrow(d),
         bcg = sum(d$co_vacina == "15"), penta = sum(d$co_vacina == "42"),
         triplice = sum(d$co_vacina == "24"),
         codigos_ja_conhecidos_pct = round(100 * mean(
           d$co_paciente %in% antes$co_paciente[format(antes$data, "%Y-%m") != "2025-05"]), 1))
}
tab_a <- bind_rows(conta_maio(antes, "antes"), conta_maio(base, "depois"))
cat("\nA. Maio de 2025\n"); print(as.data.frame(tab_a))

# Retira o desfecho: dose contra sarampo com 1 ano ou mais
base <- base |> filter(!(co_vacina %in% v_sarampo & idade >= 1))

# --- 3. Nascimento estimado (mesma regra do Passo 2) --------
pista_a <- base |>
  filter(co_vacina %in% v_nascer, idade == 0) |>
  group_by(co_paciente) |> summarise(nasc_a = min(data), .groups = "drop")
pista_b <- base |>
  filter(co_vacina %in% v_2meses, co_dose_vacina == "1", idade == 0) |>
  group_by(co_paciente) |> summarise(nasc_b = min(data) - 60, .groups = "drop")
nasc <- full_join(pista_a, pista_b, by = "co_paciente") |>
  mutate(nasc = pmin(nasc_a, nasc_b, na.rm = TRUE),
         pista = case_when(is.na(nasc_b) ~ "so vacina ao nascer",
                           is.na(nasc_a) ~ "so vacina dos 2 meses",
                           TRUE          ~ "as duas"))

residencia <- base |>
  filter(substr(co_municipio_paciente, 1, 2) == cod_uf) |>
  arrange(data) |> distinct(co_paciente) 

doses <- base |>
  inner_join(select(nasc, co_paciente, nasc), by = "co_paciente") |>
  mutate(dias = as.integer(data - nasc))

criancas <- doses |>
  group_by(co_paciente) |>
  summarise(
    d0        = any(co_vacina %in% v_sarampo & co_dose_vacina == "57" & between(dias, 180, 364)),
    outro     = any(co_vacina %in% v_sarampo & co_dose_vacina != "57" & between(dias, 180, 364)),
    sar_antes = any(co_vacina %in% v_sarampo),
    visita    = any(!co_vacina %in% v_sarampo & between(dias, 180, 364)),
    apos_12m  = any(!co_vacina %in% v_sarampo & dias >= 365),
    n_doses   = n(), .groups = "drop") |>
  inner_join(nasc, by = "co_paciente") |>
  semi_join(residencia, by = "co_paciente") |>
  mutate(situacao = case_when(
    d0 | outro | sar_antes ~ "Sarampo antes de 1 ano",
    visita                 ~ "Comparacao",
    TRUE                   ~ "Sem vacina de 6 a 11 meses"))

# --- 4. Tabela B: codigos x nascidos vivos (SINASC 2024) ----
sinasc <- tryCatch(sinasc_data(year = 2024, uf = uf_teste, vars = "CODMUNRES"),
                   error = function(e) { cat("SINASC:", conditionMessage(e), "\n"); NULL })
nv <- if (is.null(sinasc)) NA else sum(substr(sinasc$CODMUNRES, 1, 2) == cod_uf, na.rm = TRUE)

c24 <- criancas |> filter(format(nasc, "%Y") == "2024")
tab_b <- tibble(nascidos_vivos_2024 = nv, codigos_nascidos_2024 = nrow(c24),
                codigos_por_100_nv = round(100 * nrow(c24) / nv, 1))
cat("\nB. Codigos de paciente x nascidos vivos, 2024\n"); print(as.data.frame(tab_b))

# Tabela B2: que pistas cada codigo tem
tab_b2 <- c24 |> count(situacao, pista) |>
  pivot_wider(names_from = pista, values_from = n, values_fill = 0)
cat("\nB2. Origem do nascimento estimado, por situacao\n"); print(as.data.frame(tab_b2))

# --- 5. Tabela C: continuam aparecendo depois de 12 meses? --
# Outras vacinas, nunca a de sarampo. So quem ja completou 18 meses.
tab_c <- criancas |>
  filter(nasc >= as.Date("2023-08-01"), nasc + 548 <= data_fim) |>
  mutate(situacao = if_else(situacao == "Sem vacina de 6 a 11 meses",
                            situacao, "Com vacina de 6 a 11 meses")) |>
  group_by(situacao) |>
  summarise(codigos = n(), mediana_doses = median(n_doses),
            pct_so_1_ou_2_doses = round(100 * mean(n_doses <= 2), 1),
            pct_outra_vacina_apos_12m = round(100 * mean(apos_12m), 1),
            .groups = "drop")
cat("\nC. Presenca nos dados depois dos 12 meses\n"); print(as.data.frame(tab_c))

# --- 6. Tabela D: idade da dose lancada com outro nome ------
tab_d <- doses |>
  semi_join(residencia, by = "co_paciente") |>
  filter(co_vacina %in% v_sarampo, nasc >= as.Date("2023-08-01"),
         between(dias, 180, 364)) |>
  mutate(registro = if_else(co_dose_vacina == "57", "codigo_57", "outro_nome"),
         faixa = cut(dias, c(179, 273, 334, 349, 364),
                     labels = c("6 a 8 meses", "9 a 10 meses",
                                "11 meses, ate 349 dias", "350 a 364 dias"))) |>
  count(faixa, registro) |>
  pivot_wider(names_from = registro, values_from = n, values_fill = 0)
cat("\nD. Idade na dose antes de 1 ano, por tipo de registro\n"); print(as.data.frame(tab_d))

# Tabela D2: quais nomes foram usados
tab_d2 <- doses |>
  filter(co_vacina %in% v_sarampo, co_dose_vacina != "57",
         nasc >= as.Date("2023-08-01"), between(dias, 180, 364)) |>
  count(co_vacina, co_dose_vacina, co_estrategia_vacinacao, sort = TRUE) |>
  slice_head(n = 15)
cat("\nD2. Outros nomes usados (codigo da dose e estrategia)\n"); print(as.data.frame(tab_d2))

# --- 7. Salva tudo ------------------------------------------
tabelas <- list(A_maio = tab_a, B_nascidos = tab_b, B2_pistas = tab_b2,
                C_presenca = tab_c, D_idade = tab_d, D2_nomes = tab_d2)
for (nome in names(tabelas)) {
  write_csv(tabelas[[nome]], file.path(dir_saidas, paste0("passo3_", nome, ".csv")))
}
cat("\nPronto. Me mande as tabelas de A a D2.\n")
