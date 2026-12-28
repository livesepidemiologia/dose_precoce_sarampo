# ============================================================
# PASSO 2. Da para estimar o nascimento e montar os dois grupos?
#
# Os dados trazem a idade em anos completos. Para saber se a D1
# saiu na idade certa, precisamos estimar a data de nascimento.
#
# Duas pistas:
#  A) primeira BCG ou hepatite B (dadas ao nascer)
#  B) primeira dose das vacinas de 2 meses, menos 60 dias
# Vacina costuma atrasar, entao usamos a data mais antiga das duas.
#
# Este script NAO olha a D1. As doses contra sarampo aplicadas com
# 1 ano ou mais sao retiradas de proposito na secao 4.
#
# Rode com o projeto dose_zero_sarampo aberto no RStudio.
# ============================================================

# --- 1. Pacotes ---------------------------------------------
library(healthbR)
library(dplyr)
library(tidyr)
library(readr)

# --- 2. O que baixar (mude aqui) ----------------------------
uf_teste  <- "AP"
cod_uf    <- "16"   # codigo IBGE da UF, para ficar so com residentes
periodo   <- list("2023" = 1:12, "2024" = 1:12, "2025" = 1:12, "2026" = 1:10)
data_fim  <- as.Date("2026-10-31")

v_sarampo <- c("24", "36", "56")              # triplice, dupla, tetraviral
v_nascer  <- c("15", "9")                     # BCG, hepatite B
v_2meses  <- c("22", "42", "43", "29", "45", "65", "26", "59", "106", "107")
                                              # VIP, penta, hexa, rota, pneumo
v_outras  <- c("41", "74", "14", "33")        # meningo C, ACWY, febre amarela, gripe
vacinas   <- c(v_sarampo, v_nascer, v_2meses, v_outras)

campos <- c("co_documento", "co_paciente", "co_municipio_paciente",
            "co_vacina", "co_dose_vacina", "co_estrategia_vacinacao",
            "co_origem_registro", "dt_vacina", "nu_idade_paciente")

dir_dados  <- file.path("dados", "brutos", "sipni")
dir_saidas <- file.path("saidas", "tabelas")
dir.create(dir_dados,  recursive = TRUE, showWarnings = FALSE)
dir.create(dir_saidas, recursive = TRUE, showWarnings = FALSE)
arquivo <- file.path(dir_dados, paste0("passo2_", uf_teste, ".rds"))

# --- 3. Download (so na primeira vez) -----------------------
codigos_busca <- unique(c(vacinas, paste0(vacinas, ".0"),
                          sprintf("%02d", as.integer(vacinas))))

baixa_ano <- function(ano) {
  cat("Baixando", ano, "...\n")
  sipni_data(year = as.integer(ano), uf = uf_teste,
             month = periodo[[ano]], lazy = TRUE) |>
    filter(co_vacina %in% codigos_busca) |>
    select(all_of(campos)) |>
    collect() |>
    mutate(across(everything(), as.character)) |>
    filter(suppressWarnings(as.integer(nu_idade_paciente)) <= 2)
}

if (file.exists(arquivo)) {
  bruto <- readRDS(arquivo)
} else {
  bruto <- bind_rows(lapply(names(periodo), baixa_ano))
  saveRDS(bruto, arquivo)
}
cat("Linhas (criancas ate 2 anos):", nrow(bruto), "\n")

# --- 4. Limpeza ---------------------------------------------
limpa_codigo <- function(x) sub("^0+(?=.)", "", sub("\\.0$", "", trimws(x)), perl = TRUE)

base <- bruto |>
  mutate(across(c(co_vacina, co_dose_vacina), limpa_codigo),
         data  = as.Date(substr(dt_vacina, 1, 10)),
         idade = as.integer(nu_idade_paciente)) |>
  filter(!is.na(data), !is.na(co_paciente), trimws(co_paciente) != "") |>
  distinct(co_documento, .keep_all = TRUE)

# Tabela A: doses por mes, para achar meses com falha nos dados
tab_a <- base |>
  mutate(grupo = case_when(co_vacina == "24" ~ "triplice",
                           co_vacina == "26" ~ "pneumo10",
                           co_vacina == "42" ~ "penta",
                           co_vacina == "15" ~ "bcg")) |>
  filter(!is.na(grupo)) |>
  count(mes = format(data, "%Y-%m"), grupo) |>
  pivot_wider(names_from = grupo, values_from = n, values_fill = 0) |>
  arrange(mes)
cat("\nA. Doses por mes\n"); print(as.data.frame(tab_a))

# Retira o desfecho: dose contra sarampo com 1 ano ou mais
base <- base |> filter(!(co_vacina %in% v_sarampo & idade >= 1))

# --- 5. Nascimento estimado ---------------------------------
pista_a <- base |>
  filter(co_vacina %in% v_nascer, idade == 0) |>
  group_by(co_paciente) |> summarise(nasc_a = min(data), .groups = "drop")

pista_b <- base |>
  filter(co_vacina %in% v_2meses, co_dose_vacina == "1", idade == 0) |>
  group_by(co_paciente) |> summarise(nasc_b = min(data) - 60, .groups = "drop")

nasc <- full_join(pista_a, pista_b, by = "co_paciente") |>
  mutate(nasc = pmin(nasc_a, nasc_b, na.rm = TRUE),
         dif  = as.integer(nasc_a - nasc_b))

# Tabela B: as duas pistas concordam?
tab_b <- nasc |>
  filter(!is.na(dif)) |>
  summarise(criancas = n(),
            p10 = quantile(dif, .10), p25 = quantile(dif, .25),
            mediana = median(dif),
            p75 = quantile(dif, .75), p90 = quantile(dif, .90),
            pct_ate_15_dias = round(100 * mean(abs(dif) <= 15), 1),
            pct_ate_30_dias = round(100 * mean(abs(dif) <= 30), 1))
cat("\nB. Diferenca em dias entre as duas pistas (A menos B)\n")
print(as.data.frame(tab_b))

# Tabela C: a idade estimada bate com a idade registrada?
doses <- base |>
  inner_join(select(nasc, co_paciente, nasc), by = "co_paciente") |>
  mutate(dias = as.integer(data - nasc),
         idade_est = as.integer(floor(dias / 365)))

resume_c <- function(d, nome) {
  d |> summarise(faixa = nome, doses = n(),
                 pct_igual   = round(100 * mean(idade_est == idade), 1),
                 pct_a_menos = round(100 * mean(idade_est <  idade), 1),
                 pct_a_mais  = round(100 * mean(idade_est >  idade), 1))
}
conf <- doses |> filter(!co_vacina %in% v_sarampo, dias >= 0)
tab_c <- bind_rows(
  resume_c(conf, "todas"),
  resume_c(filter(conf, between(dias, 320, 410)), "perto de 12 meses"),
  resume_c(filter(conf, between(dias, 350, 380)), "15 dias em torno de 12 meses"))
cat("\nC. Idade estimada x idade registrada\n"); print(as.data.frame(tab_c))

# --- 6. Montagem dos grupos ---------------------------------
residencia <- base |>
  filter(substr(co_municipio_paciente, 1, 2) == cod_uf) |>
  arrange(data) |>
  distinct(co_paciente, .keep_all = TRUE) |>
  select(co_paciente, municipio = co_municipio_paciente)

resumo <- doses |>
  group_by(co_paciente) |>
  summarise(
    nasc         = first(nasc),
    d0_codigo    = any(co_vacina %in% v_sarampo & co_dose_vacina == "57" &
                         between(dias, 180, 364)),
    d0_outro_nome = any(co_vacina %in% v_sarampo & co_dose_vacina != "57" &
                          between(dias, 180, 364)),
    sarampo_antes = any(co_vacina %in% v_sarampo),
    idade_d0     = suppressWarnings(min(dias[co_vacina %in% v_sarampo &
                                               between(dias, 180, 364)])),
    outra_6a11   = any(!co_vacina %in% v_sarampo & between(dias, 180, 364)),
    doses_ate_6m = n_distinct(paste(co_vacina, co_dose_vacina)[dias < 180 &
                                                 !co_vacina %in% v_sarampo]),
    penta1_ate_90d = any(co_vacina %in% c("42", "43", "29") &
                           co_dose_vacina == "1" & dias <= 90),
    .groups = "drop") |>
  inner_join(residencia, by = "co_paciente") |>
  mutate(grupo = case_when(
    d0_codigo                    ~ "1. Dose zero (codigo 57)",
    d0_outro_nome                ~ "2. Sarampo de 6 a 11 meses, outro nome",
    sarampo_antes                ~ "3. Sarampo antes de 1 ano, idade incerta",
    outra_6a11                   ~ "4. Comparacao",
    TRUE                         ~ "5. Fora: sem vacina de 6 a 11 meses"),
    chegou_15m = nasc + 456 <= data_fim)

# So nascidos a partir de agosto de 2023 (tinham de 6 a 11 meses em julho/2024)
elegiveis <- resumo |> filter(nasc >= as.Date("2023-08-01"), nasc <= data_fim - 365)

# Tabela D: tamanho dos grupos
tab_d <- elegiveis |>
  group_by(grupo) |>
  summarise(criancas = n(), chegaram_15_meses = sum(chegou_15m),
            municipios = n_distinct(municipio), .groups = "drop")
cat("\nD. Tamanho dos grupos (residentes na UF)\n"); print(as.data.frame(tab_d))

# Tabela E: os grupos ja eram diferentes antes dos 6 meses?
tab_e <- elegiveis |>
  filter(substr(grupo, 1, 1) %in% c("1", "2", "4")) |>
  group_by(grupo) |>
  summarise(media_doses_ate_6m   = round(mean(doses_ate_6m), 1),
            pct_penta1_ate_90d   = round(100 * mean(penta1_ate_90d), 1),
            pct_capital          = round(100 * mean(municipio == "160030"), 1),
            .groups = "drop")
cat("\nE. Vacinacao antes dos 6 meses\n"); print(as.data.frame(tab_e))

# Tabela F: idade na dose zero
tab_f <- elegiveis |>
  filter(d0_codigo) |>
  count(faixa = cut(idade_d0, c(179, 273, 334, 364),
                    labels = c("6 a 8 meses", "9 a 10 meses", "11 meses")))
cat("\nF. Idade na dose zero\n"); print(as.data.frame(tab_f))

# Tabela G: das criancas com dose zero, quantas tem nascimento estimado?
ids_d0 <- base |> filter(co_vacina %in% v_sarampo, co_dose_vacina == "57") |>
  distinct(co_paciente)
tab_g <- tibble(criancas_d0 = nrow(ids_d0),
                com_nascimento = sum(ids_d0$co_paciente %in% nasc$co_paciente)) |>
  mutate(pct = round(100 * com_nascimento / criancas_d0, 1))
cat("\nG. Dose zero com nascimento estimado\n"); print(as.data.frame(tab_g))

# --- 7. Salva tudo ------------------------------------------
tabelas <- list(A_meses = tab_a, B_pistas = tab_b, C_idade = tab_c,
                D_grupos = tab_d, E_antes_6m = tab_e, F_idade_d0 = tab_f,
                G_cobertura = tab_g)
for (nome in names(tabelas)) {
  write_csv(tabelas[[nome]], file.path(dir_saidas, paste0("passo2_", nome, ".csv")))
}
cat("\nPronto. Me mande as tabelas de A a G.\n")
