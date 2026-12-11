# =============================================================================
# rodar_pipeline_teste.R
#
# Roda o pipeline inteiro sobre a base sintética. Use depois de qualquer
# alteração nos scripts, antes de rodar sobre dado real.
#
#   Rscript testes/rodar_pipeline_teste.R
# =============================================================================

source("testes/gerar_base_sintetica.R")

source("scripts/00_setup.R")

# A base sintética tem rendimento de outras fontes em V5002. No dado real,
# confirme se a PNADC 2023 identifica isso e ajuste R/config.R.
VAR$renda_outras <- "V5002"

cat("\n=========== 02 PREPARAR ===========\n")
source("scripts/02_preparar.R")

cat("\n=========== 03 DESCRITIVAS ===========\n")
source("scripts/03_descritivas.R")

cat("\n=========== 04 ETAPA 1 ===========\n")
source("scripts/04_etapa1_logit.R")

cat("\n=========== 05 ETAPA 2 ===========\n")
source("scripts/05_etapa2_trabalho.R")

cat("\n=========== PIPELINE CONCLUIDO ===========\n")
