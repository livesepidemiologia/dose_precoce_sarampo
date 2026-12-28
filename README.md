# Dose precoce da vacina contra sarampo e retorno à vacinação de rotina

Scripts em R de uma coorte retrospectiva com microdados públicos do Sistema de Informação do Programa Nacional de Imunizações (SI-PNI). O estudo inclui crianças nascidas entre 1º de agosto de 2023 e 1º de agosto de 2025, residentes no Amapá, Pará, Paraná, Roraima e Santa Catarina, com registros até 31 de outubro de 2026.

## Como rodar

1. Instale o R. As análises foram feitas no R 4.6.1, com o fixest 0.14.2.
2. Instale os pacotes `healthbR`, `dplyr`, `tidyr`, `readr`, `data.table`, `fixest`, `survival` e `ggplot2`.
3. Crie um projeto do RStudio nesta pasta. O script 00 exige um arquivo `.Rproj`.
4. Rode os scripts na ordem dos números. Cada um usa arquivos gerados pelos anteriores.

Os dados são baixados pelos próprios scripts. Só o arquivo de maio de 2025 tem cerca de 1,4 GB. Evite pastas sincronizadas com nuvem, porque a gravação dos arquivos pode falhar.

| Script | O que faz |
|---|---|
| `00_criar_estrutura.R` | Cria as pastas |
| `01_teste_dados_dose_zero.R` | Testa os dados no Amapá, estado piloto |
| `02_teste_nascimento_grupos.R` | Testa a estimativa da data de nascimento e a formação dos grupos |
| `03_teste_qualidade.R` | Avalia a qualidade do registro |
| `04_maio_2025.R` | Completa maio de 2025 com o arquivo do Ministério da Saúde |
| `05_baixa_cinco_estados.R` | Baixa os dados dos cinco estados |
| `06_monta_grupos.R` | Monta a coorte |
| `07_analise_d1.R` | Análise principal, controle negativo, subgrupos e sensibilidade |
| `08_figuras_tabelas.R` | Tabelas e figuras |
| `09_idade_na_dose.R` | Análise exploratória por idade na dose precoce |
| `10_febre_amarela_figuras.R` | Análise exploratória da febre amarela e figuras finais em PDF |
| `11_testa_hipotese.R` | Teste das previsões sobre a febre amarela |
| `12_segunda_dose.R` | Análise exploratória da segunda dose |

As regras do script 07 foram fixadas antes de conhecer a primeira dose de rotina por grupo. As análises dos scripts 09 a 12 foram definidas depois.

## Dados

Este repositório não contém microdados. A fonte é pública, e o Ministério da Saúde pode atualizar os arquivos. Downloads feitos em outra data podem gerar números um pouco diferentes.

## Uso de inteligência artificial

Os scripts foram escritos com apoio do Claude (Anthropic) e executados por um dos autores.

## Licença

MIT. Veja o arquivo `LICENSE`.
