# =============================================================================
# 03_download_pnadc_2023.R
# Baixa o módulo de Segurança Alimentar da PNAD Contínua 2023 usando o
# pacote oficial PNADcIBGE.
# =============================================================================

source("scripts/00_setup.R")

dir.create("dados_brutos/pnadc_2023", recursive = TRUE, showWarnings = FALSE)

# --- CONFERIR -----------------------------------------------------------
# O suplemento de Segurança Alimentar da PNAD Contínua é um módulo/entrevista
# específico, não o trimestre "cheio". No get_pnadc() isso é acessado via
# o argumento `topic` (ou `interview`, dependendo da versão do pacote).
# Consulte a documentação atual do pacote:
#   ?PNADcIBGE::get_pnadc
# e a página do IBGE sobre o suplemento 2023/2024:
#   https://www.ibge.gov.br/estatisticas/sociais/trabalho/9171-pesquisa-nacional-por-amostra-de-domicilios-continua-mensal.html
# para confirmar o número correto do `topic` referente a "Segurança
# Alimentar" em 2023, antes de rodar a linha abaixo.
# --------------------------------------------------------------------------

topic_seguranca_alimentar <- NA  # <-- substituir pelo número correto

if (is.na(topic_seguranca_alimentar)) {
  stop(
    "Defina 'topic_seguranca_alimentar' antes de continuar — ",
    "veja o comentário CONFERIR acima do código."
  )
}

pnadc_2023 <- PNADcIBGE::get_pnadc(
  year    = 2023,
  topic   = topic_seguranca_alimentar,
  labels  = TRUE,
  deflator = TRUE,
  design  = FALSE,   # baixamos como tibble puro primeiro; desenho amostral é
                      # construído depois de já termos as variáveis que
                      # precisamos (evita reprocessar tudo se faltar variável)
  savedir = "dados_brutos/pnadc_2023"
)

# A variável de classificação final da EBIA na PNADC é a SD17001
# (confirmado na documentação do IBGE — "Microdado PNAD Contínua: Segurança
# alimentar 2024"). Os pontos de corte seguem a tabela oficial da EBIA:
#   0        -> Segurança Alimentar
#   1 a 5     -> Insegurança Alimentar Leve   (varia conforme composição do domicílio)
#   6 a 8/10  -> Insegurança Alimentar Moderada
#   9/11+     -> Insegurança Alimentar Grave
# Os pontos de corte exatos dependem de o domicílio ter ou não morador
# menor de 18 anos (ver Nota Técnica da EBIA citada no seu pré-projeto).
# Se SD17001 já vier classificada (0-3), não precisa recalcular.

pnadc_2023 <- pnadc_2023 %>%
  dplyr::rename(ebia_classificacao = SD17001)  # CONFERIR nome exato da coluna lida

saveRDS(pnadc_2023, "dados_brutos/pnadc_2023/pnadc_2023_seguranca_alimentar.rds")

message("PNAD Contínua 2023 (módulo Segurança Alimentar) salva.")
