# =============================================================================
# 04_etapa1_logit.R — Etapa 1: determinantes da insegurança alimentar
#
# Logit multinomial com desenho amostral complexo. Categoria de referência:
# segurança alimentar.
#
# Dois caminhos, por desenho:
#   A) svyVGAM::svy_vglm  — multinomial com estrato e UPA. É o resultado
#      principal da monografia.
#   B) logits binários via svyglm, um por nível de IA contra a referência.
#      Não é idêntico ao multinomial, mas cada coeficiente é estimado de
#      forma consistente e com erro-padrão correto. Serve de verificação:
#      se A e B divergirem muito, algo está errado em algum dos dois.
#
# O caminho B roda sempre. É barato e é a única checagem independente
# disponível sem uma segunda base.
# =============================================================================

source("scripts/00_setup.R")

dom <- readRDS(file.path(DIR_TRATADOS, "domicilios.rds")) %>%
  tidyr::drop_na(ebia_f, renda_trabalho_pc, escolaridade,
                 raca_resp, regiao, n_criancas, n_adultos)

message("Domicílios na estimação: ", nrow(dom))

desenho <- montar_desenho(dom)

# Renda per capita entra em centenas de reais: um coeficiente por real tem
# magnitude ilegível e a razão de chances fica indistinguível de 1.
dom$renda_trab_c <- dom$renda_trabalho_pc / 100
desenho <- montar_desenho(dom)

tem_renda_outras <- !all(is.na(dom$renda_outras_pc)) &&
                     any(dom$renda_outras_pc > 0, na.rm = TRUE)

FORMULA <- if (tem_renda_outras) {
  ebia_f ~ renda_trab_c + renda_outras_pc + escolaridade +
    raca_resp + regiao + n_criancas + n_adultos
} else {
  ebia_f ~ renda_trab_c + escolaridade +
    raca_resp + regiao + n_criancas + n_adultos
}

message("Fórmula: ", deparse(FORMULA))

# -----------------------------------------------------------------------------
# Caminho A — multinomial com desenho completo
# -----------------------------------------------------------------------------
modelo_mult <- NULL

if (requireNamespace("svyVGAM", quietly = TRUE)) {

  modelo_mult <- svyVGAM::svy_vglm(
    FORMULA,
    family = VGAM::multinomial(refLevel = 1),
    design = desenho
  )

  cm <- summary(modelo_mult)$coeftable
  tab_mult <- tibble::tibble(
    termo       = rownames(cm),
    estimativa  = cm[, 1],
    erro_padrao = cm[, 2],
    z           = cm[, 3],
    p           = cm[, 4]
  ) %>%
    dplyr::mutate(
      razao_chances = exp(estimativa),
      ic_inf        = exp(estimativa - 1.96 * erro_padrao),
      ic_sup        = exp(estimativa + 1.96 * erro_padrao)
    )

  readr::write_csv(tab_mult, file.path(DIR_RESULT, "etapa1_multinomial.csv"))
  message("\nMultinomial estimado com desenho amostral completo.")
  print(tab_mult, n = Inf)

} else {
  message(
    "\nsvyVGAM indisponível. O resultado principal da monografia depende ",
    "dele: instale com install.packages('svyVGAM') e rode de novo.\n",
    "Seguindo apenas com a verificação por logits binários."
  )
}

# -----------------------------------------------------------------------------
# Caminho B — logits binários, um por nível de IA contra a referência
# -----------------------------------------------------------------------------
niveis <- c("IA leve", "IA moderada", "IA grave")

tab_bin <- purrr::map_dfr(niveis, function(nv) {

  sub <- subset(desenho, ebia_f %in% c("Segurança alimentar", nv))
  sub <- update(sub, y = as.integer(ebia_f == nv))

  f <- update(FORMULA, y ~ .)
  m <- survey::svyglm(f, design = sub, family = quasibinomial())

  s <- summary(m)$coefficients
  tibble::tibble(
    nivel       = nv,
    termo       = rownames(s),
    estimativa  = s[, 1],
    erro_padrao = s[, 2],
    p           = s[, 4],
    razao_chances = exp(s[, 1]),
    ic_inf      = exp(s[, 1] - 1.96 * s[, 2]),
    ic_sup      = exp(s[, 1] + 1.96 * s[, 2])
  )
})

readr::write_csv(tab_bin, file.path(DIR_RESULT, "etapa1_logits_binarios.csv"))
message("\nLogits binários (verificação):")
print(tab_bin, n = Inf)

# -----------------------------------------------------------------------------
# Efeito do desenho — quanto a inferência ingênua estaria errada
# -----------------------------------------------------------------------------
# Reportar isto na monografia justifica, em um parágrafo, por que o desenho
# amostral foi tratado: mostra o tamanho do erro que seria cometido sem ele.
deff <- survey::svymean(~renda_trabalho_pc, desenho, deff = TRUE)
message("\nEfeito do desenho (renda per capita):")
print(deff)

saveRDS(
  list(multinomial = modelo_mult, binarios = tab_bin, desenho_deff = deff),
  file.path(DIR_RESULT, "etapa1_modelos.rds")
)
