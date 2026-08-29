# =============================================================================
# 07_modelo_painel.R
# Etapa 2 da metodologia (seção 3.3 do pré-projeto): as duas regressões em
# painel que investigam a retroalimentação entre insegurança alimentar e
# renda.
#
#   Modelo 1: Renda_t ~ IA_(t-1) + controles                (efeito da IA sobre a renda)
#   Modelo 2: IA_t     ~ Renda_trabalho_(t-1) + Renda_social_(t-1) + controles
#                                                             (efeito da renda sobre a IA)
# =============================================================================

source("scripts/00_setup.R")

painel <- readRDS("dados_tratados/painel_sintetico.rds") %>%
  dplyr::arrange(coorte_id, ano) %>%
  dplyr::group_by(coorte_id) %>%
  dplyr::mutate(
    ebia_lag             = dplyr::lag(ebia_media, order_by = ano),
    renda_trabalho_lag   = dplyr::lag(renda_trabalho_pc, order_by = ano),
    renda_social_lag     = dplyr::lag(renda_social_pc, order_by = ano)
  ) %>%
  dplyr::ungroup()

painel_pdata <- plm::pdata.frame(painel, index = c("coorte_id", "ano"))

# -----------------------------------------------------------------------
# Modelo 1: Impacto da insegurança alimentar (defasada) na renda
# -----------------------------------------------------------------------
modelo1_fe <- plm::plm(
  renda_trabalho_pc ~ ebia_lag + renda_social_pc + escolaridade_anos +
    n_criancas + n_adultos,
  data  = painel_pdata,
  model = "within"   # efeitos fixos de coorte — controla heterogeneidade não observada
)

modelo1_re <- plm::plm(
  renda_trabalho_pc ~ ebia_lag + renda_social_pc + escolaridade_anos +
    n_criancas + n_adultos,
  data  = painel_pdata,
  model = "random"
)

# Teste de Hausman: decide entre efeitos fixos e aleatórios
# H0: os efeitos aleatórios são consistentes (preferir RE se p > 0.05)
teste_hausman_1 <- plm::phtest(modelo1_fe, modelo1_re)
print(teste_hausman_1)

# -----------------------------------------------------------------------
# Modelo 2: Impacto da renda (defasada) na insegurança alimentar
# -----------------------------------------------------------------------
modelo2_fe <- plm::plm(
  ebia_media ~ renda_trabalho_lag + renda_social_lag + escolaridade_anos +
    n_criancas + n_adultos,
  data  = painel_pdata,
  model = "within"
)

modelo2_re <- plm::plm(
  ebia_media ~ renda_trabalho_lag + renda_social_lag + escolaridade_anos +
    n_criancas + n_adultos,
  data  = painel_pdata,
  model = "random"
)

teste_hausman_2 <- plm::phtest(modelo2_fe, modelo2_re)
print(teste_hausman_2)

# -----------------------------------------------------------------------
# Exporta resultados
# -----------------------------------------------------------------------
dir.create("resultados", showWarnings = FALSE)

readr::write_csv(broom::tidy(modelo1_fe), "resultados/painel_modelo1_efeito_IA_sobre_renda_FE.csv")
readr::write_csv(broom::tidy(modelo1_re), "resultados/painel_modelo1_efeito_IA_sobre_renda_RE.csv")
readr::write_csv(broom::tidy(modelo2_fe), "resultados/painel_modelo2_efeito_renda_sobre_IA_FE.csv")
readr::write_csv(broom::tidy(modelo2_re), "resultados/painel_modelo2_efeito_renda_sobre_IA_RE.csv")

saveRDS(
  list(modelo1_fe = modelo1_fe, modelo1_re = modelo1_re,
       modelo2_fe = modelo2_fe, modelo2_re = modelo2_re,
       hausman1 = teste_hausman_1, hausman2 = teste_hausman_2),
  "resultados/modelos_painel.rds"
)

message("Modelos de painel estimados. Ver pasta resultados/.")

# Nota metodológica para a seção de Resultados do TCC:
# a comparação dos dois modelos (1 e 2) é o que sustenta empiricamente a
# hipótese de retroalimentação descrita na seção 4 do pré-projeto — se
# ambos os coeficientes de interesse (ebia_lag no modelo 1, e
# renda_trabalho_lag/renda_social_lag no modelo 2) forem estatisticamente
# significativos e com os sinais esperados (negativo e positivo,
# respectivamente), isso evidencia o ciclo vicioso proposto na revisão
# de literatura (Leibenstein 1957; Stiglitz 1976; Tavares e Lima 2021).
