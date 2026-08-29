# =============================================================================
# 01_download_pnad_legada.R
# Baixa e lê os microdados da PNAD 2004, 2009 e 2013 (edições com
# suplemento de Segurança Alimentar / EBIA).
#
# Usa o pacote microdadosBrasil, que lida com o formato de largura fixa (fwf)
# da PNAD "antiga" (pré-Contínua) sem precisar processar o layout manualmente.
# =============================================================================

source("scripts/00_setup.R")

anos_pnad_ebia <- c(2004, 2009, 2013)

dir.create("dados_brutos/pnad_legada", recursive = TRUE, showWarnings = FALSE)

for (ano in anos_pnad_ebia) {

  message("Baixando PNAD ", ano, "...")

  # download_sourceData baixa o .zip oficial do FTP do IBGE para a pasta padrão
  # do pacote. root_path permite redirecionar para dados_brutos/.
  microdadosBrasil::download_sourceData(
    "PNAD", ano,
    unzip = TRUE,
    root_path = "dados_brutos/pnad_legada"
  )

  # Lê o arquivo de pessoas (onde está a maior parte das variáveis de
  # interesse: renda, escolaridade, raça). O arquivo de domicílios traz o
  # suplemento de segurança alimentar (é aplicado por DOMICÍLIO, não por
  # pessoa) — por isso lemos os dois e depois fazemos o merge pela chave
  # domiciliar.
  pessoas <- microdadosBrasil::read_PNAD(
    "pessoas", ano,
    root_path = "dados_brutos/pnad_legada"
  )

  domicilios <- microdadosBrasil::read_PNAD(
    "domicilios", ano,
    root_path = "dados_brutos/pnad_legada"
  )

  # --- CONFERIR ---------------------------------------------------------
  # As variáveis da EBIA na PNAD legada aparecem como um bloco de perguntas
  # (geralmente prefixo "V02..." ou similar, varia por ano) que são
  # combinadas pelo próprio IBGE em uma classificação final. Confirme no
  # dicionário de cada ano qual é a variável de CLASSIFICAÇÃO FINAL da EBIA
  # (0 = segurança alimentar, 1 = leve, 2 = moderada, 3 = grave) — não a
  # pergunta individual. Ela costuma vir num arquivo de "insegurança
  # alimentar" separado nas edições mais antigas.
  # Renomeie abaixo assim que confirmar:
  #
  # domicilios <- domicilios %>% rename(ebia_classificacao = NOME_REAL_AQUI)
  # ------------------------------------------------------------------------

  saveRDS(pessoas,     paste0("dados_brutos/pnad_legada/pessoas_", ano, ".rds"))
  saveRDS(domicilios,  paste0("dados_brutos/pnad_legada/domicilios_", ano, ".rds"))

  message("PNAD ", ano, " salva em dados_brutos/pnad_legada/")
}
