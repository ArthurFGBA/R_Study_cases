# =============================================================================
# 02_download_pof.R
# Baixa e lê os microdados da POF 2017-2018 (que incluiu o suplemento EBIA).
#
# A POF não é coberta pelo pacote PNADcIBGE. O caminho mais direto é baixar
# o pacote de microdados + dicionário direto do FTP do IBGE e ler com
# readr::read_fwf() usando o layout (posições fixas) do dicionário oficial.
# =============================================================================

source("scripts/00_setup.R")

dir.create("dados_brutos/pof_2018", recursive = TRUE, showWarnings = FALSE)

url_pof <- "https://ftp.ibge.gov.br/Orcamentos_Familiares/Pesquisa_de_Orcamentos_Familiares_2017_2018/Microdados/"

# --- CONFERIR -------------------------------------------------------------
# 1. Acesse a URL acima e confirme o nome exato do arquivo .zip de microdados
#    (muda periodicamente) e do arquivo de "Dicionários e input" (contém as
#    posições fixas de cada variável).
# 2. A tabela de segurança alimentar da POF costuma vir num arquivo separado
#    chamado algo como "MORADOR_QUALIDADE_VIDA.txt" ou dentro do arquivo de
#    "Condições de vida" — confirme no dicionário qual arquivo tem o bloco
#    de perguntas da EBIA e qual variável traz a classificação final.
# ---------------------------------------------------------------------------

nome_arquivo_zip <- "SUBSTITUIR_PELO_NOME_REAL.zip"  # <- conferir na URL acima

download.file(
  paste0(url_pof, nome_arquivo_zip),
  destfile = file.path("dados_brutos/pof_2018", nome_arquivo_zip),
  mode = "wb"
)

unzip(
  file.path("dados_brutos/pof_2018", nome_arquivo_zip),
  exdir = "dados_brutos/pof_2018"
)

# Depois de confirmar o dicionário, defina aqui as posições fixas (início,
# fim) das variáveis de interesse e leia com read_fwf(), por exemplo:
#
# layout_pof <- readr::fwf_positions(
#   start = c(1, 10, ...),   # CONFERIR no dicionário
#   end   = c(9, 15, ...),
#   col_names = c("id_domicilio", "ebia_classificacao", ...)
# )
#
# pof_dados <- readr::read_fwf(
#   "dados_brutos/pof_2018/ARQUIVO_MORADOR_OU_CONDICOES_VIDA.txt",
#   col_positions = layout_pof
# )
#
# saveRDS(pof_dados, "dados_brutos/pof_2018/pof_2018_tratada.rds")

message(
  "Download da POF iniciado. Complete a leitura com read_fwf() ",
  "depois de conferir o dicionário oficial (ver comentários CONFERIR)."
)
