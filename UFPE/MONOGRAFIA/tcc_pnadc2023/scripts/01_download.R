# =============================================================================
# 01_download.R — baixa o módulo de Segurança Alimentar da PNADC 2023
#
# Roda uma vez. Depois disso, trabalhe sempre a partir do .rds salvo: o
# download é lento e não há razão para repeti-lo.
# =============================================================================

source("scripts/00_setup.R")
checar_config(exigir_topic = TRUE)

bruta <- PNADcIBGE::get_pnadc(
  year     = ANO,
  topic    = TOPIC_SEGURANCA_ALIMENTAR,
  labels   = FALSE,   # FALSE mantém os códigos numéricos, mais fáceis de tratar
  deflator = TRUE,
  design   = FALSE,   # o desenho é montado depois, em montar_desenho()
  savedir  = DIR_BRUTOS
)

# O inventário de nomes é o insumo para preencher config.R.
writeLines(sort(names(bruta)), file.path(DIR_BRUTOS, "nomes_variaveis.txt"))
message("Nomes de variáveis em ", file.path(DIR_BRUTOS, "nomes_variaveis.txt"))

# --- Verificações que evitam descobrir o problema três scripts à frente ---
if (!VAR$ebia %in% names(bruta)) {
  message(
    "\nVariável da EBIA ('", VAR$ebia, "') NÃO encontrada.\n",
    "Procure no inventário o bloco de segurança alimentar (prefixo S17 ou ",
    "SD17). Candidatas encontradas:"
  )
  print(grep("^S(D)?17", names(bruta), value = TRUE))
  stop("Corrija VAR$ebia em R/config.R.")
}

message("\nValores distintos da EBIA:")
print(table(bruta[[VAR$ebia]], useNA = "ifany"))
message(
  "A escala esperada é 0 a 3, com 0 = segurança alimentar. Se vier de 1 a 4, ",
  "recodifique no script 02 antes de seguir."
)

saveRDS(bruta, file.path(DIR_BRUTOS, "pnadc_bruta.rds"))
message("\nBase bruta salva.")
