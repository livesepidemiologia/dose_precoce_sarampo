# ============================================================
# PASSO 1 (versao 2). Teste de viabilidade: dose zero no SI-PNI
#
# O que mudou da versao 1:
#  - inclui a dupla viral (codigo 36), usada como dose zero em 2025
#  - usa o Amapa, onde a dose zero foi indicada em todo o estado em 2025
#  - filtra as vacinas antes de baixar (menos dados no computador)
#  - testa se o codigo do paciente se repete entre os meses
#  - testa se a BCG ou a hepatite B servem para estimar o nascimento
#
# Este teste NAO calcula quantas criancas voltaram para a D1.
# Esse resultado so deve ser visto depois do protocolo fechado.
#
# Rode com o projeto dose_zero_sarampo aberto no RStudio.
# ============================================================

# --- 1. Pacotes ---------------------------------------------
pacotes <- c("healthbR", "arrow", "dplyr", "tidyr", "readr")
faltando <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltando) > 0) install.packages(faltando)

library(healthbR)
library(dplyr)
library(tidyr)
library(readr)

# --- 2. O que baixar (mude aqui) ----------------------------
uf_teste <- "AP"
periodo  <- list("2024" = 7:12, "2025" = 1:12, "2026" = 1:10)

# 24 triplice viral | 36 dupla viral | 56 tetraviral
# 26 pneumococica 10 | 15 BCG | 9 hepatite B
vacinas_sarampo <- c("24", "36", "56")
vacinas_nascer  <- c("15", "9")
vacinas <- c(vacinas_sarampo, "26", vacinas_nascer)

campos <- c("co_documento", "co_paciente", "co_municipio_paciente",
            "co_vacina", "sg_imunobiologico", "co_dose_vacina",
            "ds_tipo_dose", "co_estrategia_vacinacao", "no_estrategia",
            "co_origem_registro", "dt_vacina", "nu_idade_paciente")

dir_dados  <- file.path("dados", "brutos", "sipni")
dir_saidas <- file.path("saidas", "tabelas")
dir.create(dir_dados,  recursive = TRUE, showWarnings = FALSE)
dir.create(dir_saidas, recursive = TRUE, showWarnings = FALSE)

# --- 3. Download --------------------------------------------
# Alguns codigos podem vir como "24.0" ou "09"
codigos_busca <- unique(c(vacinas, paste0(vacinas, ".0"),
                          sprintf("%02d", as.integer(vacinas))))

baixa_ano <- function(ano) {
  cat("Baixando", ano, "...\n")
  sipni_data(year = as.integer(ano), uf = uf_teste,
             month = periodo[[ano]], vars = campos, lazy = TRUE) |>
    filter(co_vacina %in% codigos_busca) |>
    select(all_of(campos)) |>
    collect() |>
    mutate(across(everything(), as.character))
}

bruto <- bind_rows(lapply(names(periodo), baixa_ano))
saveRDS(bruto, file.path(dir_dados, paste0("teste_", uf_teste, ".rds")))
cat("Linhas baixadas:", nrow(bruto), "\n")
if (nrow(bruto) == 0) stop("Nenhuma linha. Me mande esta mensagem.")

# --- 4. Limpeza minima --------------------------------------
limpa_codigo <- function(x) sub("^0+(?=.)", "", sub("\\.0$", "", trimws(x)), perl = TRUE)

doses <- bruto |>
  mutate(across(c(co_vacina, co_dose_vacina, co_estrategia_vacinacao), limpa_codigo),
         co_paciente = na_if(trimws(co_paciente), ""),
         data  = as.Date(substr(dt_vacina, 1, 10)),
         idade = suppressWarnings(as.integer(nu_idade_paciente))) |>
  distinct(co_documento, .keep_all = TRUE)

sarampo <- doses |> filter(co_vacina %in% vacinas_sarampo)
d0      <- sarampo |> filter(co_dose_vacina == "57")

# --- 5. Tabela A: vacinas encontradas -----------------------
tab_a <- doses |> count(co_vacina, sg_imunobiologico, sort = TRUE)
cat("\nA. Vacinas encontradas\n"); print(tab_a, n = 30)

# --- 6. Tabela B: a dose zero (57) aparece? -----------------
tab_b <- sarampo |>
  count(co_vacina, sg_imunobiologico, co_dose_vacina, ds_tipo_dose, sort = TRUE)
cat("\nB. Vacinas contra sarampo por tipo de dose\n"); print(tab_b, n = 40)

# --- 7. Tabela C: a idade esta em anos, meses ou dias? ------
tab_c <- sarampo |>
  filter(is.na(idade) | idade <= 24) |>
  count(co_dose_vacina, ds_tipo_dose, idade) |>
  arrange(co_dose_vacina, idade)
cat("\nC. Idade registrada por tipo de dose\n"); print(tab_c, n = 100)

# --- 8. Tabela D: dose zero por mes e estrategia ------------
tab_d <- d0 |>
  count(mes = format(data, "%Y-%m"), co_vacina,
        co_estrategia_vacinacao, no_estrategia) |>
  arrange(mes)
cat("\nD. Dose zero por mes e estrategia\n"); print(tab_d, n = 60)

# --- 9. Tabela E: preenchimento dos campos-chave ------------
vazio <- function(x) round(mean(is.na(x) | trimws(as.character(x)) == "") * 100, 1)
tab_e <- sarampo |>
  summarise(total = n(),
            pct_sem_paciente   = vazio(co_paciente),
            pct_sem_municipio  = vazio(co_municipio_paciente),
            pct_sem_idade      = vazio(idade),
            pct_sem_data       = vazio(data),
            pct_sem_estrategia = vazio(co_estrategia_vacinacao),
            pct_copia_caderneta = round(mean(limpa_codigo(co_origem_registro) == "1",
                                             na.rm = TRUE) * 100, 1))
cat("\nE. Percentual sem preenchimento\n"); print(as.data.frame(tab_e))

# --- 10. Tabela F: da para seguir a mesma crianca? ----------
# Nascimento estimado: primeira BCG ou hepatite B da crianca
nascer <- doses |>
  filter(co_vacina %in% vacinas_nascer, !is.na(co_paciente), !is.na(data)) |>
  group_by(co_paciente) |>
  summarise(nasc_estimado = min(data), .groups = "drop")

criancas_d0 <- d0 |>
  filter(!is.na(co_paciente), !is.na(data)) |>
  group_by(co_paciente) |>
  summarise(data_d0 = min(data), .groups = "drop") |>
  left_join(nascer, by = "co_paciente") |>
  mutate(dias = as.integer(data_d0 - nasc_estimado))

# Outra vacina registrada em mes diferente do mes da dose zero
outro_mes <- doses |>
  filter(co_paciente %in% criancas_d0$co_paciente) |>
  left_join(select(criancas_d0, co_paciente, data_d0), by = "co_paciente") |>
  filter(format(data, "%Y-%m") != format(data_d0, "%Y-%m")) |>
  distinct(co_paciente)

tab_f <- tibble(
  criancas_com_d0          = nrow(criancas_d0),
  pct_vista_em_outro_mes   = round(100 * nrow(outro_mes) / nrow(criancas_d0), 1),
  pct_com_bcg_ou_hepb      = round(100 * mean(!is.na(criancas_d0$nasc_estimado)), 1),
  pct_idade_plausivel      = round(100 * mean(between(criancas_d0$dias, 180, 364),
                                              na.rm = TRUE), 1),
  mediana_dias_ate_d0      = median(criancas_d0$dias, na.rm = TRUE)
)
cat("\nF. Acompanhamento da mesma crianca\n"); print(as.data.frame(tab_f))

# --- 11. Tabela G: dose zero por municipio de residencia ----
tab_g <- d0 |> count(co_municipio_paciente, name = "doses_zero", sort = TRUE)
cat("\nG. Dose zero por municipio\n"); print(tab_g, n = 30)

# --- 12. Salva tudo -----------------------------------------
tabelas <- list(A_vacinas = tab_a, B_tipo_dose = tab_b, C_idade = tab_c,
                D_mes_estrategia = tab_d, E_preenchimento = tab_e,
                F_acompanhamento = tab_f, G_municipio = tab_g)
for (nome in names(tabelas)) {
  write_csv(tabelas[[nome]], file.path(dir_saidas, paste0("teste_", nome, ".csv")))
}
cat("\nPronto. Me mande as tabelas B, C, E e F.\n")
