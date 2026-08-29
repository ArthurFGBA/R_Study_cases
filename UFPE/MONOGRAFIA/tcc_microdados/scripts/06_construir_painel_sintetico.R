# =============================================================================
# 06_construir_painel_sintetico.R
# Constrói o "painel sintético" (pseudo-painel) necessário para a etapa 2
# da metodologia (seção 3.3 do pré-projeto), já que a PNAD/PNADC/POF não
# acompanha os mesmos domicílios ao longo dos anos.
#
# Lógica: define-se uma COORTE = combinação de características que
# plausivelmente não mudam ao longo do tempo (ex.: UF de nascimento/
# residência, faixa etária do responsável no momento da entrevista,
# raça/cor). Agrupa-se por coorte x ano e calcula-se a MÉDIA das variáveis
# de interesse. O resultado é um painel balanceado de "indivíduos médios"
# por coorte, observados em cada ano da EBIA.
#
# Referência metodológica clássica: Deaton (1985), "Panel data from time
# series of cross-sections".
# =============================================================================

source("scripts/00_setup.R")

base <- readRDS("dados_tratados/base_harmonizada.rds")

# --- Define a coorte -------------------------------------------------------
# Ajuste a granularidade conforme o tamanho da amostra por célula: coortes
# muito finas (poucas observações) geram médias ruidosas; coortes muito
# largas perdem poder de identificação. Uma faixa etária de 10 anos e UF
# costuma ser um bom ponto de partida.

base <- base %>%
  dplyr::mutate(
    # CONFERIR: adicionar variável de idade do responsável ao esquema
    # harmonizado no script 04 (faltando hoje — necessária para a faixa etária)
    faixa_etaria_responsavel = NA_character_,  # ex.: cut(idade_responsavel, breaks = seq(15, 75, 10))
    coorte_id = paste(uf, faixa_etaria_responsavel, raca_cor, sep = "_")
  )

painel_sintetico <- base %>%
  dplyr::group_by(coorte_id, ano) %>%
  dplyr::summarise(
    n_obs_coorte        = dplyr::n(),
    ebia_media          = mean(as.numeric(ebia_classificacao) - 1, na.rm = TRUE), # 0-3
    renda_trabalho_pc   = weighted.mean(renda_trabalho_pc, peso_amostral, na.rm = TRUE),
    renda_social_pc     = weighted.mean(renda_social_pc, peso_amostral, na.rm = TRUE),
    escolaridade_anos   = weighted.mean(escolaridade_anos, peso_amostral, na.rm = TRUE),
    n_criancas          = weighted.mean(n_criancas, peso_amostral, na.rm = TRUE),
    n_adultos           = weighted.mean(n_adultos, peso_amostral, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Remove coortes com poucas observações (célula pouco confiável) —
  # limiar de 30 é uma convenção comum, ajuste conforme a distribuição real
  dplyr::filter(n_obs_coorte >= 30)

saveRDS(painel_sintetico, "dados_tratados/painel_sintetico.rds")

message(
  "Painel sintético construído: ", dplyr::n_distinct(painel_sintetico$coorte_id),
  " coortes ao longo de ", dplyr::n_distinct(painel_sintetico$ano), " anos."
)

# Diagnóstico rápido de balanceamento do painel (quantos anos cada coorte
# aparece) — importante para decidir entre plm com painel balanceado ou não
balanceamento <- painel_sintetico %>%
  dplyr::count(coorte_id, name = "n_anos_presente")

readr::write_csv(balanceamento, "resultados/diagnostico_balanceamento_painel.csv")
print(table(balanceamento$n_anos_presente))
