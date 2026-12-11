# =============================================================================
# 03_descritivas.R
#
# Rode ANTES dos modelos. Esta é a etapa de diagnóstico: é aqui que erro de
# nome de variável, de escala ou de ponderação aparece. Um modelo estimado
# sobre base errada não dá erro — dá número.
# =============================================================================

source("scripts/00_setup.R")

dom <- readRDS(file.path(DIR_TRATADOS, "domicilios.rds"))
desenho <- montar_desenho(dom)

# -----------------------------------------------------------------------------
# 1. Prevalência da EBIA — a checagem que vale por todas
# -----------------------------------------------------------------------------
prev <- survey::svymean(~ebia_f, desenho, na.rm = TRUE)
tab_prev <- tibble::tibble(
  # svymean prefixa os níveis com o nome da variável ("ebia_fIA leve");
  # a tabela vai direto para a monografia, então o prefixo sai aqui.
  nivel      = sub("^ebia_f", "", names(prev)),
  proporcao  = as.numeric(prev),
  erro_padrao = as.numeric(survey::SE(prev))
)
print(tab_prev)
readr::write_csv(tab_prev, file.path(DIR_RESULT, "descritiva_prevalencia.csv"))

message(
  "\n>> VALIDAÇÃO EXTERNA: compare estas proporções com as tabelas ",
  "publicadas pelo IBGE para 2023 (SIDRA). Se não baterem aproximadamente, ",
  "pare e investigue antes de estimar qualquer modelo.\n",
  ">> Atenção: o recorte de baixa renda ('", RECORTE, "') faz a prevalência ",
  "aqui ser maior que a do Brasil inteiro. Para comparar com o IBGE, rode ",
  "uma vez com RECORTE <- 'todos'."
)

# -----------------------------------------------------------------------------
# 2. Perfil por nível de insegurança alimentar
# -----------------------------------------------------------------------------
medias <- survey::svyby(
  ~renda_trabalho_pc + escolaridade + n_criancas + n_moradores + idade_resp,
  ~ebia_f, desenho, survey::svymean, na.rm = TRUE
)
print(medias)
readr::write_csv(as.data.frame(medias),
                 file.path(DIR_RESULT, "descritiva_perfil_por_ebia.csv"))

# O gradiente esperado: renda e escolaridade caindo, e número de crianças
# subindo, conforme a insegurança alimentar se agrava. Se não aparecer,
# verifique a escala da EBIA antes de seguir.

# -----------------------------------------------------------------------------
# 3. Dados ausentes
# -----------------------------------------------------------------------------
# Ausência em renda não é aleatória: concentra-se em domicílios sem rendimento
# declarado, que tendem a ter mais insegurança alimentar. A monografia precisa
# reportar essa perda.
faltantes <- dom %>%
  dplyr::summarise(dplyr::across(dplyr::everything(), ~ mean(is.na(.x)))) %>%
  tidyr::pivot_longer(dplyr::everything(),
                      names_to = "variavel", values_to = "prop_na") %>%
  dplyr::filter(prop_na > 0) %>%
  dplyr::arrange(dplyr::desc(prop_na))

print(faltantes)
readr::write_csv(faltantes, file.path(DIR_RESULT, "descritiva_faltantes.csv"))

# -----------------------------------------------------------------------------
# 4. Tamanho amostral efetivo
# -----------------------------------------------------------------------------
message("\nDomicílios na amostra: ", nrow(dom))
message("População representada: ", format(sum(dom$peso), big.mark = "."))
message("UPAs: ", dplyr::n_distinct(dom$upa),
        " | Estratos: ", dplyr::n_distinct(dom$estrato))
