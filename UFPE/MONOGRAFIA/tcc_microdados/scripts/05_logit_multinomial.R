# =============================================================================
# 05_logit_multinomial.R
# Etapa 1 da metodologia (seção 3.2 do pré-projeto): determinantes da
# insegurança alimentar, estimados separadamente para cada ano em que a
# EBIA foi coletada.
#
# Usa peso amostral via pacote survey (essencial: sem isso, os erros-padrão
# e mesmo os coeficientes podem ficar viesados, já que a PNAD/POF não é uma
# amostra aleatória simples).
# =============================================================================

source("scripts/00_setup.R")

base <- readRDS("dados_tratados/base_harmonizada.rds")

# Categoria de referência = segurança alimentar (0)
base <- base %>%
  dplyr::mutate(
    ebia_classificacao = factor(
      ebia_classificacao,
      levels = c(0, 1, 2, 3),
      labels = c("Seguranca_Alimentar", "IA_Leve", "IA_Moderada", "IA_Grave")
    ),
    ebia_classificacao = relevel(ebia_classificacao, ref = "Seguranca_Alimentar"),
    raca_cor = factor(raca_cor),
    regiao   = factor(regiao)
  )

anos <- sort(unique(base$ano))

resultados_logit <- list()

for (a in anos) {

  message("Estimando logit multinomial para o ano ", a, "...")

  dados_ano <- base %>% dplyr::filter(ano == a, !is.na(ebia_classificacao))

  # Desenho amostral simplificado (apenas com peso). Se você tiver as
  # variáveis de estrato e PSU disponíveis (recomendado para a PNAD/PNADC),
  # substitua por:
  # desenho <- survey::svydesign(ids = ~psu, strata = ~estrato,
  #                               weights = ~peso_amostral, data = dados_ano, nest = TRUE)
  desenho <- survey::svydesign(
    ids     = ~1,
    weights = ~peso_amostral,
    data    = dados_ano
  )

  # nnet::multinom não aceita objeto de desenho amostral diretamente.
  # Duas alternativas comuns na literatura:
  #   (a) usar peso como 'weights' no multinom() — aproximação frequentista
  #       simples, sem ajuste de variância pelo desenho amostral;
  #   (b) usar survey::svyglm família multinomial de forma indireta,
  #       rodando um binomial por categoria (menos direto).
  # Para o pré-projeto e resultados exploratórios, (a) é aceitável; para a
  # versão final do TCC, avalie usar o pacote 'svyVGAM' (svy_vglm com
  # family = multinomial()), que trata o desenho amostral corretamente.

  modelo <- nnet::multinom(
    ebia_classificacao ~ renda_trabalho_pc + renda_social_pc +
      escolaridade_anos + raca_cor + regiao + n_criancas + n_adultos,
    data    = dados_ano,
    weights = peso_amostral,
    trace   = FALSE
  )

  resultados_logit[[as.character(a)]] <- modelo

  # Exporta tabela de coeficientes (log-odds) e razões de chance (odds ratio)
  tabela <- broom::tidy(modelo) %>%
    dplyr::mutate(odds_ratio = exp(estimate))

  readr::write_csv(
    tabela,
    paste0("resultados/logit_multinomial_", a, ".csv")
  )
}

saveRDS(resultados_logit, "resultados/modelos_logit_multinomial.rds")

message("Modelos logit multinomial estimados e salvos em resultados/.")
