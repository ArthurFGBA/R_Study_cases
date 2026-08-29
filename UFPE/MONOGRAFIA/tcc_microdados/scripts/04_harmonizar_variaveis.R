# =============================================================================
# 04_harmonizar_variaveis.R
# Padroniza as variáveis de interesse entre as diferentes edições (PNAD
# 2004/2009/2013, POF 2017-2018, PNADC 2023) para um esquema comum, que será
# usado tanto no logit multinomial (script 05) quanto no painel (scripts
# 06-07).
#
# Esquema-alvo (nomes finais que todos os scripts seguintes vão esperar):
#
#   ano                    <int>   ano da pesquisa
#   id_domicilio           <chr>   identificador do domicílio (dentro do ano)
#   uf                     <chr/int> unidade da federação
#   peso_amostral          <dbl>   peso da observação (obrigatório p/ inferência)
#   ebia_classificacao     <int>   0 = seg. alimentar, 1 = leve, 2 = moderada, 3 = grave
#   renda_trabalho_pc      <dbl>   renda per capita do trabalho principal
#   renda_social_pc        <dbl>   renda per capita de programas sociais
#   escolaridade_anos      <dbl>   anos de estudo do responsável
#   raca_cor               <chr>   categórica (branca/preta/parda/amarela/indígena)
#   regiao                 <chr>   categórica (N/NE/CO/SE/S)
#   n_criancas              <int>  nº de moradores < 14 anos no domicílio
#   n_adultos               <int>  nº de moradores >= 14 anos no domicílio
#
# Cada bloco abaixo é um "adaptador" específico da fonte -> esquema comum.
# =============================================================================

source("scripts/00_setup.R")

dir.create("dados_tratados", showWarnings = FALSE)

# -----------------------------------------------------------------------
# Adaptador: PNAD legada (2004, 2009, 2013)
# -----------------------------------------------------------------------
harmonizar_pnad_legada <- function(ano) {

  pessoas    <- readRDS(paste0("dados_brutos/pnad_legada/pessoas_", ano, ".rds"))
  domicilios <- readRDS(paste0("dados_brutos/pnad_legada/domicilios_", ano, ".rds"))

  # --- CONFERIR: nomes de variável abaixo são ilustrativos. Substitua pelos
  # nomes reais confirmados no dicionário da PNAD daquele ano específico.
  base <- domicilios %>%
    dplyr::left_join(pessoas, by = "id_domicilio") %>%  # CONFERIR chave de junção
    dplyr::transmute(
      ano                = ano,
      id_domicilio       = id_domicilio,                 # CONFERIR
      uf                 = uf,                            # CONFERIR
      peso_amostral      = peso,                          # CONFERIR (V4732 em algumas edições)
      ebia_classificacao = ebia_classificacao,             # definido no script 01
      renda_trabalho_pc  = renda_trabalho / n_moradores,   # CONFERIR nomes
      renda_social_pc    = renda_programas_sociais / n_moradores, # CONFERIR
      escolaridade_anos  = anos_estudo,                    # CONFERIR
      raca_cor           = raca,                           # CONFERIR
      regiao             = regiao,                         # CONFERIR
      n_criancas         = n_criancas,                     # CONFERIR (construir a partir de idade)
      n_adultos          = n_adultos                       # CONFERIR
    )

  base
}

# -----------------------------------------------------------------------
# Adaptador: POF 2017-2018
# -----------------------------------------------------------------------
harmonizar_pof <- function() {

  pof <- readRDS("dados_brutos/pof_2018/pof_2018_tratada.rds")  # gerado no script 02

  base <- pof %>%
    dplyr::transmute(
      ano                = 2018,
      id_domicilio       = id_domicilio,       # CONFERIR
      uf                 = uf,                 # CONFERIR
      peso_amostral      = peso_final,         # CONFERIR
      ebia_classificacao = ebia_classificacao, # CONFERIR
      renda_trabalho_pc  = renda_trabalho_pc,  # CONFERIR
      renda_social_pc    = renda_social_pc,    # CONFERIR
      escolaridade_anos  = escolaridade_anos,  # CONFERIR
      raca_cor           = raca_cor,           # CONFERIR
      regiao             = regiao,             # CONFERIR
      n_criancas         = n_criancas,         # CONFERIR
      n_adultos          = n_adultos           # CONFERIR
    )

  base
}

# -----------------------------------------------------------------------
# Adaptador: PNAD Contínua 2023
# -----------------------------------------------------------------------
harmonizar_pnadc_2023 <- function() {

  pnadc <- readRDS("dados_brutos/pnadc_2023/pnadc_2023_seguranca_alimentar.rds")

  base <- pnadc %>%
    dplyr::transmute(
      ano                = 2023,
      id_domicilio       = paste(UPA, V1008, V1014, sep = "_"),  # chave domiciliar padrão da PNADC
      uf                 = UF,
      peso_amostral      = V1032,               # peso pós-estratificado da PNADC (CONFERIR trimestre certo)
      ebia_classificacao = ebia_classificacao,   # renomeada no script 03 a partir de SD17001
      renda_trabalho_pc  = VD4020 / V2001,       # CONFERIR: VD4020 = rendimento habitual trab. principal
      renda_social_pc    = NA_real_,             # CONFERIR variável de programas sociais na PNADC
      escolaridade_anos  = VD3005,               # CONFERIR: anos de estudo (variável derivada)
      raca_cor           = V2010,
      regiao              = dplyr::case_when(
        UF %in% c(11:17) ~ "Norte",
        UF %in% c(21:29) ~ "Nordeste",
        UF %in% c(31,32,33,35) ~ "Sudeste",
        UF %in% c(41,42,43) ~ "Sul",
        UF %in% c(50,51,52,53) ~ "Centro-Oeste",
        TRUE ~ NA_character_
      ),
      n_criancas         = NA_integer_,  # construir a partir de V2009 (idade) agrupado por domicílio
      n_adultos          = NA_integer_
    )

  base
}

# -----------------------------------------------------------------------
# Junta tudo e salva
# -----------------------------------------------------------------------

base_completa <- dplyr::bind_rows(
  harmonizar_pnad_legada(2004),
  harmonizar_pnad_legada(2009),
  harmonizar_pnad_legada(2013),
  harmonizar_pof(),
  harmonizar_pnadc_2023()
)

saveRDS(base_completa, "dados_tratados/base_harmonizada.rds")

message(
  "Base harmonizada salva em dados_tratados/base_harmonizada.rds — ",
  nrow(base_completa), " observações, ",
  dplyr::n_distinct(base_completa$ano), " anos."
)
