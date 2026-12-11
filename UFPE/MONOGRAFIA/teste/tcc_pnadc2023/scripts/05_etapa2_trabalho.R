# =============================================================================
# 05_etapa2_trabalho.R — Etapa 2: insegurança alimentar e inserção no trabalho
#
# Três desfechos, todos no nível da PESSOA, com a EBIA do domicílio anexada:
#   1. Participação na força de trabalho   (binário, todos os adultos)
#   2. Informalidade                        (binário, só ocupados)
#   3. Horas habitualmente trabalhadas      (contínuo, só ocupados)
#
# LEITURA DOS RESULTADOS — isto precisa estar explícito na monografia:
# estes coeficientes são ASSOCIAÇÕES CONDICIONAIS, não efeitos. A renda
# determina a insegurança alimentar ao mesmo tempo em que a inserção no
# trabalho determina a renda, e um corte transversal não separa as duas
# direções. O que a Etapa 2 mostra é que domicílios em níveis distintos de
# insegurança alimentar têm perfis de inserção distintos, controlado o que
# se observa — não que a insegurança alimentar cause esse perfil.
# =============================================================================

source("scripts/00_setup.R")

pes <- readRDS(file.path(DIR_TRATADOS, "pessoas.rds"))

if (all(is.na(pes$forca_trabalho))) {
  stop(
    "Variáveis de mercado de trabalho ausentes. Preencha VAR$forca_trabalho, ",
    "VAR$ocupacao, VAR$posicao e VAR$horas em R/config.R a partir do ",
    "inventário em ", file.path(DIR_BRUTOS, "nomes_variaveis.txt"), "."
  )
}

# --- CONFIRMADO no dicionário oficial da PNADC trimestre 4 ------------------
# VD4001: 1 = na força de trabalho, 2 = fora
# VD4002: 1 = ocupada, 2 = desocupada
# VD4009 (posição na ocupação):
#   1  Empregado setor privado COM carteira      -> formal
#   2  Empregado setor privado SEM carteira      -> INFORMAL
#   3  Trabalhador doméstico COM carteira        -> formal
#   4  Trabalhador doméstico SEM carteira        -> INFORMAL
#   5  Empregado setor público COM carteira      -> formal
#   6  Empregado setor público SEM carteira      -> INFORMAL
#   7  Militar e servidor estatutário            -> formal
#   8  Empregador                                -> formal (ver ressalva)
#   9  Conta-própria                             -> INFORMAL (ver ressalva)
#  10  Trabalhador familiar auxiliar             -> INFORMAL
#
# Ressalva a declarar na monografia: a definição do IBGE separa conta-própria e
# empregador por terem ou não CNPJ, o que exige outra variável. A definição
# adotada aqui trata todo conta-própria como informal e todo empregador como
# formal. É a simplificação usual, mas é uma escolha, não um dado.
COD_NA_FORCA     <- 1L
COD_OCUPADO      <- 1L
COD_INFORMAIS    <- c(2L, 4L, 6L, 9L, 10L)

pes <- pes %>%
  dplyr::mutate(
    na_forca    = as.integer(forca_trabalho == COD_NA_FORCA),
    ocupado     = as.integer(ocupacao == COD_OCUPADO),
    informal    = dplyr::if_else(ocupado == 1L,
                                 as.integer(posicao %in% COD_INFORMAIS),
                                 NA_integer_),
    idade2      = idade^2
  )

desenho <- survey::svydesign(
  ids = ~upa, strata = ~estrato, weights = ~peso, data = pes, nest = TRUE
)

CONTROLES <- "idade + idade2 + sexo + raca + escolaridade + regiao + n_criancas"

estimar <- function(desfecho, familia, subpop = NULL, rotulo,
                    binario = TRUE) {

  d <- if (is.null(subpop)) desenho else subset(desenho, eval(subpop))
  f <- as.formula(paste(desfecho, "~ ebia_f +", CONTROLES))

  m <- survey::svyglm(f, design = d, family = familia)
  s <- summary(m)$coefficients

  out <- tibble::tibble(
    desfecho    = rotulo,
    termo       = rownames(s),
    estimativa  = s[, 1],
    erro_padrao = s[, 2],
    p           = s[, 4]
  )

  # Razão de chances só existe em modelo binário. Exponenciar o coeficiente
  # de um modelo linear produz número sem significado — e sem erro.
  if (binario) {
    out <- out %>% dplyr::mutate(
      razao_chances = exp(estimativa),
      ic_inf = exp(estimativa - 1.96 * erro_padrao),
      ic_sup = exp(estimativa + 1.96 * erro_padrao)
    )
  } else {
    out <- out %>% dplyr::mutate(
      ic_inf = estimativa - 1.96 * erro_padrao,
      ic_sup = estimativa + 1.96 * erro_padrao
    )
  }

  message("\n=== ", rotulo, " ===")
  print(out %>% dplyr::filter(grepl("ebia_f|Intercept", termo)))
  out
}

resultados <- dplyr::bind_rows(
  estimar("na_forca", quasibinomial(), NULL,
          "Participação na força de trabalho"),
  estimar("informal", quasibinomial(), quote(ocupado == 1),
          "Informalidade (entre ocupados)"),
  estimar("horas", gaussian(), quote(ocupado == 1),
          "Horas habituais (entre ocupados)", binario = FALSE)
)

readr::write_csv(resultados, file.path(DIR_RESULT, "etapa2_mercado_trabalho.csv"))

# -----------------------------------------------------------------------------
# Descritiva de apoio: médias ponderadas por nível de EBIA
# -----------------------------------------------------------------------------
# Entra na monografia antes das regressões: mostra o gradiente bruto, que é
# mais fácil de ler que coeficientes e já diz a maior parte do que há.
# Cada desfecho tem a sua população: participação é sobre todos os adultos,
# informalidade e horas são só entre ocupados. Num svyby único com
# na.rm = TRUE, as linhas com NA em QUALQUER variável caem — o que
# restringiria os três desfechos aos ocupados e faria a participação sair
# 100% em todos os níveis, sem aviso nenhum.
ocupados <- subset(desenho, ocupado == 1)

perfil <- dplyr::bind_rows(
  as.data.frame(survey::svyby(~na_forca, ~ebia_f, desenho,  survey::svymean, na.rm = TRUE)) %>%
    tibble::rownames_to_column("nivel") %>%
    dplyr::transmute(nivel, desfecho = "Participação na força de trabalho",
                     media = na_forca, erro_padrao = se),
  as.data.frame(survey::svyby(~informal, ~ebia_f, ocupados, survey::svymean, na.rm = TRUE)) %>%
    tibble::rownames_to_column("nivel") %>%
    dplyr::transmute(nivel, desfecho = "Informalidade (entre ocupados)",
                     media = informal, erro_padrao = se),
  as.data.frame(survey::svyby(~horas,    ~ebia_f, ocupados, survey::svymean, na.rm = TRUE)) %>%
    tibble::rownames_to_column("nivel") %>%
    dplyr::transmute(nivel, desfecho = "Horas habituais (entre ocupados)",
                     media = horas, erro_padrao = se)
)

print(perfil)
readr::write_csv(perfil, file.path(DIR_RESULT, "etapa2_perfil_bruto.csv"))

saveRDS(resultados, file.path(DIR_RESULT, "etapa2_modelos.rds"))
