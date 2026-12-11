# =============================================================================
# 02_preparar.R
#
# Transforma a base bruta da PNADC em duas bases de análise:
#   dados_tratados/domicilios.rds  -> uma linha por domicílio (Etapa 1)
#   dados_tratados/pessoas.rds     -> uma linha por adulto, com a EBIA do
#                                     seu domicílio anexada (Etapa 2)
#
# As duas unidades são diferentes de propósito: a EBIA é domiciliar, mas
# ocupação, informalidade e horas trabalhadas são individuais.
# =============================================================================

source("scripts/00_setup.R")

checar_config(exigir_topic = FALSE)

bruta <- readRDS(file.path(DIR_BRUTOS, "pnadc_bruta.rds"))

# -----------------------------------------------------------------------------
# Renomeia para os nomes canônicos usados no resto do projeto
# -----------------------------------------------------------------------------
pegar <- function(df, nome_var, obrigatoria = TRUE) {
  if (is.na(nome_var)) {
    if (obrigatoria) stop("Variável obrigatória não definida em config.R.")
    return(rep(NA_real_, nrow(df)))
  }
  if (!nome_var %in% names(df)) {
    stop(
      "Variável '", nome_var, "' não existe na base.\n",
      "Confira ", file.path(DIR_BRUTOS, "nomes_variaveis.txt"),
      " e corrija R/config.R."
    )
  }
  df[[nome_var]]
}

pessoas <- tibble::tibble(
  id_domicilio   = paste(pegar(bruta, VAR$upa),
                         pegar(bruta, VAR$dom_v1008),
                         pegar(bruta, VAR$dom_v1014), sep = "_"),
  upa            = pegar(bruta, VAR$upa),
  estrato        = pegar(bruta, VAR$estrato),
  uf             = pegar(bruta, VAR$uf),
  peso           = as.numeric(pegar(bruta, VAR$peso)),
  # A escala oficial da SD17001 e 1 a 4 (1 = seguranca alimentar). Todo o
  # projeto trabalha em 0 a 3, entao a recodificacao acontece aqui, uma vez.
  ebia           = as.integer(pegar(bruta, VAR$ebia)) - 1L,

  cond_domicilio = pegar(bruta, VAR$cond_domicilio),
  sexo           = pegar(bruta, VAR$sexo),
  idade          = as.numeric(pegar(bruta, VAR$idade)),
  raca           = pegar(bruta, VAR$raca),
  escolaridade   = as.numeric(pegar(bruta, VAR$escolaridade)),

  renda_dom_pc   = as.numeric(pegar(bruta, VAR$renda_dom_pc)),
  renda_trabalho = as.numeric(pegar(bruta, VAR$renda_trabalho)),
  renda_outras   = as.numeric(pegar(bruta, VAR$renda_outras, obrigatoria = FALSE)),

  forca_trabalho = pegar(bruta, VAR$forca_trabalho, obrigatoria = FALSE),
  ocupacao       = pegar(bruta, VAR$ocupacao,       obrigatoria = FALSE),
  posicao        = pegar(bruta, VAR$posicao,        obrigatoria = FALSE),
  horas          = as.numeric(pegar(bruta, VAR$horas, obrigatoria = FALSE))
)

# Rendimento não declarado entra como 0 na soma domiciliar, não como NA —
# senão um único morador sem renda zera a renda de todo o domicílio.
# A contrapartida é que "não declarou" e "não tem" ficam indistinguíveis;
# o script 03 reporta quanto disso existe.
pessoas <- pessoas %>%
  dplyr::mutate(
    renda_trabalho = tidyr::replace_na(renda_trabalho, 0),
    renda_outras   = tidyr::replace_na(renda_outras,   0)
  )

if (all(is.na(pegar(bruta, VAR$renda_outras, obrigatoria = FALSE)))) {
  message(
    "AVISO: renda_outras ausente. A variável de rendimento de programas ",
    "sociais sai dos modelos e isso precisa ser declarado na monografia."
  )
}

# -----------------------------------------------------------------------------
# Base domiciliar (Etapa 1)
# -----------------------------------------------------------------------------
domicilios <- agregar_para_domicilio(pessoas) %>%
  # Raca/cor 9 = ignorado: 9 domicilios no pais inteiro. Mantido, produz
  # separacao no multinomial (coeficiente de -10,8 e erro-padrao degenerado).
  dplyr::filter(raca_resp != 9 | is.na(raca_resp)) %>%
  dplyr::mutate(
    ebia_f    = ebia_fator(ebia),
    raca_resp = factor(raca_resp,
                       levels = 1:5,
                       labels = c("Branca","Preta","Amarela","Parda","Indigena")),
    sexo_resp = factor(sexo_resp),
    regiao    = factor(dplyr::case_when(
      as.integer(uf) %in% 11:17            ~ "Norte",
      as.integer(uf) %in% 21:29            ~ "Nordeste",
      as.integer(uf) %in% c(31, 32, 33, 35) ~ "Sudeste",
      as.integer(uf) %in% 41:43            ~ "Sul",
      as.integer(uf) %in% 50:53            ~ "Centro-Oeste",
      TRUE ~ NA_character_
    ))
  ) %>%
  validar_domiciliar()

domicilios <- aplicar_recorte(domicilios, RECORTE)

# -----------------------------------------------------------------------------
# Base de pessoas (Etapa 2) — adultos dos domicílios que ficaram no recorte
# -----------------------------------------------------------------------------
adultos <- pessoas %>%
  dplyr::filter(idade >= 14, idade <= 65,
                id_domicilio %in% domicilios$id_domicilio) %>%
  dplyr::left_join(
    domicilios %>% dplyr::select(id_domicilio, ebia_f, regiao,
                                 renda_outras_pc, n_criancas, n_moradores),
    by = "id_domicilio"
  ) %>%
  dplyr::mutate(
    raca = factor(raca),
    sexo = factor(sexo)
  )

saveRDS(domicilios, file.path(DIR_TRATADOS, "domicilios.rds"))
saveRDS(adultos,    file.path(DIR_TRATADOS, "pessoas.rds"))

message("\nBases salvas:")
message("  domicílios: ", nrow(domicilios))
message("  adultos:    ", nrow(adultos))
