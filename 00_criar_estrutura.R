# ============================================================
# PASSO 0. Cria as pastas do estudo da dose zero do sarampo
# Rode UMA vez, dentro do projeto do RStudio (dose_zero_sarampo)
# Nao apaga nem sobrescreve nada que ja exista
# ============================================================

if (length(list.files(pattern = "\\.Rproj$")) == 0) {
  stop("Abra primeiro o projeto do RStudio (arquivo .Rproj) e rode de novo.")
}

# --- 1. Pastas ----------------------------------------------
pastas <- c(
  "dados/brutos/sipni",
  "dados/brutos/sinasc",
  "dados/brutos/sinan",
  "dados/brutos/ibge",
  "dados/brutos/aps",
  "dados/tratados",
  "scripts",
  "saidas/tabelas",
  "saidas/figuras",
  "saidas/modelos",
  "documentos/normas_tecnicas",
  "documentos/artigos",
  "manuscrito"
)
for (p in pastas) dir.create(p, recursive = TRUE, showWarnings = FALSE)

# --- 2. Diario do estudo ------------------------------------
if (!file.exists("LEIAME.md")) {
  writeLines(c(
    "# Dose zero do sarampo e cobertura da D1 nos municipios brasileiros",
    "",
    "## Regras",
    "- Nunca editar arquivos de dados/brutos",
    "- Rodar os scripts na ordem dos numeros",
    "- Anotar aqui toda decisao metodologica, com data e motivo",
    "",
    "## Origem dos dados",
    "| Base | Fonte | Data do download | Periodo |",
    "|---|---|---|---|",
    "",
    "## Decisoes",
    "| Data | Decisao | Motivo |",
    "|---|---|---|"
  ), "LEIAME.md")
}

# --- 3. Protege os dados se um dia usar o GitHub ------------
ignorar <- c("dados/", ".Rhistory", ".RData", ".Rproj.user/")
atual <- if (file.exists(".gitignore")) readLines(".gitignore", warn = FALSE) else character(0)
writeLines(unique(c(atual, ignorar)), ".gitignore")

# --- 4. Confere ---------------------------------------------
cat("Pasta do projeto:", getwd(), "\n\nPastas criadas:\n")
print(list.dirs(".", recursive = TRUE)[!grepl("Rproj.user|\\.git", list.dirs(".", recursive = TRUE))])
