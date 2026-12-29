# Dose zero da vacina contra sarampo, retorno à rotina e registro como primeira dose no Brasil

Scripts em R de uma coorte retrospectiva nacional com microdados públicos do Sistema de Informação do Programa Nacional de Imunizações (SI-PNI). O estudo inclui crianças nascidas entre 1º de agosto de 2020 e 1º de agosto de 2025, residentes em todos os estados, com doses registradas até 31 de outubro de 2026. Dose precoce é a vacina contra sarampo aplicada dos 180 aos 349 dias de vida.

O trabalho começou com cinco estados (scripts 01 a 12) e depois foi ampliado para todo o país (scripts 13 a 20). O artigo usa os resultados da etapa nacional.

## Como rodar

1. Instale o R. As análises foram feitas no R 4.6.1.
2. Instale os pacotes `healthbR`, `dplyr`, `tidyr`, `readr`, `data.table`, `fixest`, `survival`, `ggplot2`, `patchwork`, `sf`, `geobr` e `scales`.
3. Crie um projeto do RStudio nesta pasta. O script 00 exige um arquivo `.Rproj`.
4. Para refazer a análise nacional, rode nesta ordem: 00, 01, 02, 04, 15, 16, 17, 18, 19 e 20. O script 15 usa o arquivo de maio de 2025 baixado pelo script 04.

O script 15 demora horas e pede cerca de 25 GB livres. Se ele parar, rode de novo: continua de onde estava. Evite pastas sincronizadas com nuvem, porque a gravação dos arquivos pode falhar.

## Etapa nacional

| Script | O que faz |
|---|---|
| `13_brasil_dose_precoce.R` | Conta as doses precoces por município e ano |
| `14_nomes_e_periodo.R` | Mostra o nome da dose no registro e ajuda a definir o período |
| `15_baixa_brasil.R` | Baixa as doses de todo o país |
| `16_grupos_brasil.R` | Monta a coorte e os grupos |
| `17_d1_d2_brasil.R` | Análise principal: primeira dose, duas doses, sinais de confusão e controle negativo |
| `18_sinal_confusao.R` | Análises exploratórias do registro como "1ª dose" |
| `19_figuras_brasil.R` | Figuras e mapas do artigo |
| `20_checa_idade.R` | Análise exploratória por idade na dose e por data de nascimento mais confiável |

As regras do script 17 foram fixadas antes de abrir a primeira e a segunda doses nacionais. As análises dos scripts 18 e 20 foram definidas depois.

## Primeira etapa, com cinco estados

| Script | O que faz |
|---|---|
| `00_criar_estrutura.R` | Cria as pastas |
| `01_teste_dados_dose_zero.R` | Testa os dados no Amapá, estado piloto |
| `02_teste_nascimento_grupos.R` | Testa a estimativa da data de nascimento e a formação dos grupos |
| `03_teste_qualidade.R` | Avalia a qualidade do registro |
| `04_maio_2025.R` | Completa maio de 2025 com o arquivo do Ministério da Saúde |
| `05_baixa_cinco_estados.R` | Baixa os dados de Amapá, Pará, Paraná, Roraima e Santa Catarina |
| `06_monta_grupos.R` | Monta a coorte dos cinco estados |
| `07_analise_d1.R` | Primeira dose, controle negativo, subgrupos e sensibilidade |
| `08_figuras_tabelas.R` | Tabelas e figuras |
| `09_idade_na_dose.R` | Análise exploratória por idade na dose precoce |
| `10_febre_amarela_figuras.R` | Análise exploratória da febre amarela |
| `11_testa_hipotese.R` | Teste das previsões sobre a febre amarela |
| `12_segunda_dose.R` | Análise exploratória da segunda dose |

## Dados

Este repositório não contém microdados. A fonte é pública, e o Ministério da Saúde pode atualizar os arquivos. Downloads feitos em outra data podem gerar números um pouco diferentes.

## Uso de inteligência artificial

Os scripts foram escritos com apoio do Claude (Anthropic) e executados por um dos autores.

## Licença

MIT. Veja o arquivo `LICENSE`.
