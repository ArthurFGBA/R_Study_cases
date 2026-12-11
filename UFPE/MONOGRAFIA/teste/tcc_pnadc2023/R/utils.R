# =============================================================================
# utils.R — funções compartilhadas
# =============================================================================

#' Quantil ponderado
#'
#' quantile() ignora peso amostral. Com a PNADC isso desloca a linha de corte,
#' porque os pesos variam muito entre domicílios.
quantil_ponderado <- function(x, w, p) {
  ok <- !is.na(x) & !is.na(w)
  x <- x[ok]; w <- w[ok]
  if (length(x) == 0) return(NA_real_)
  ord <- order(x)
  x <- x[ord]; w <- w[ord]
  x[which(cumsum(w) / sum(w) >= p)[1]]
}

#' Aplica o recorte de população de baixa renda definido em config.R
aplicar_recorte <- function(df, criterio = RECORTE) {

  stopifnot(all(c("renda_dom_pc", "peso") %in% names(df)))
  n0 <- nrow(df)

  out <- switch(
    criterio,
    "todos"   = df,
    "meio_sm" = df[!is.na(df$renda_dom_pc) &
                     df$renda_dom_pc <= 0.5 * SALARIO_MINIMO, ],
    "um_sm"   = df[!is.na(df$renda_dom_pc) &
                     df$renda_dom_pc <= 1.0 * SALARIO_MINIMO, ],
    "quintil" = {
      corte <- quantil_ponderado(df$renda_dom_pc, df$peso, 0.40)
      df[!is.na(df$renda_dom_pc) & df$renda_dom_pc <= corte, ]
    },
    stop("Critério de recorte desconhecido: ", criterio)
  )

  message(sprintf(
    "Recorte '%s': %d de %d domicílios (%.1f%%)",
    criterio, nrow(out), n0, 100 * nrow(out) / n0
  ))
  out
}

#' Agrega a base de pessoas ao nível domiciliar
#'
#' A EBIA é medida POR DOMICÍLIO; renda, escolaridade e idade são POR PESSOA.
#' Juntar as duas sem agregar replicaria a linha do domicílio uma vez por
#' morador — e como domicílios maiores têm mais insegurança alimentar, o viés
#' não é aleatório: ele reforça justamente a correlação que o estudo mede.
agregar_para_domicilio <- function(pessoas) {

  resp <- function(x, cond) {
    i <- which(cond == VAR$cod_responsavel)
    if (length(i) == 0) NA else x[i[1]]
  }

  pessoas %>%
    dplyr::group_by(id_domicilio) %>%
    dplyr::summarise(
      upa            = dplyr::first(upa),
      estrato        = dplyr::first(estrato),
      uf             = dplyr::first(uf),
      peso           = dplyr::first(peso),
      ebia           = dplyr::first(ebia),
      # variavel domiciliar: repetida identica em cada morador
      renda_dom_pc   = dplyr::first(renda_dom_pc),

      n_moradores    = dplyr::n(),
      n_criancas     = sum(idade < 14, na.rm = TRUE),
      n_adultos      = sum(idade >= 14, na.rm = TRUE),

      renda_trabalho = sum(renda_trabalho, na.rm = TRUE),
      renda_outras   = sum(renda_outras,   na.rm = TRUE),

      escolaridade   = resp(escolaridade, cond_domicilio),
      idade_resp     = resp(idade,        cond_domicilio),
      sexo_resp      = resp(sexo,         cond_domicilio),
      raca_resp      = resp(raca,         cond_domicilio),

      .groups = "drop"
    ) %>%
    dplyr::mutate(
      renda_trabalho_pc = renda_trabalho / n_moradores,
      renda_outras_pc   = renda_outras   / n_moradores,
      renda_total_pc    = (renda_trabalho + renda_outras) / n_moradores
    )
}

#' Valida a base domiciliar antes de qualquer modelo
#'
#' Falhar aqui, alto e cedo, é melhor que descobrir na regressão.
validar_domiciliar <- function(df) {

  if (anyDuplicated(df$id_domicilio) > 0) {
    stop("id_domicilio duplicado — a base não está no nível domiciliar.")
  }

  vals <- setdiff(unique(df$ebia), NA)
  if (!all(vals %in% 0:3)) {
    stop(
      "ebia fora da escala 0-3: ", paste(sort(vals), collapse = ", "),
      "\nSe a variável vier codificada de 1 a 4, recodifique no script 02 ",
      "antes de prosseguir."
    )
  }

  obrig <- c("id_domicilio", "upa", "estrato", "peso", "ebia",
             "renda_dom_pc", "renda_trabalho_pc", "escolaridade", "idade_resp",
             "raca_resp", "n_criancas", "n_adultos")
  faltando <- setdiff(obrig, names(df))
  if (length(faltando) > 0) {
    stop("Colunas ausentes: ", paste(faltando, collapse = ", "))
  }

  vazias <- obrig[vapply(obrig, function(c) all(is.na(df[[c]])), logical(1))]
  if (length(vazias) > 0) {
    stop(
      "Colunas 100% NA: ", paste(vazias, collapse = ", "),
      "\nProvavelmente o nome em config.R não corresponde ao da base."
    )
  }

  message("Base domiciliar validada: ", nrow(df), " domicílios.")
  invisible(df)
}

#' Monta o desenho amostral complexo
#'
#' Estrato e UPA são o que distingue a inferência correta da ingênua. Sem
#' eles, os erros-padrão saem otimistas — na PNADC o efeito do desenho
#' costuma ser bem maior que 1.
montar_desenho <- function(df) {
  options(survey.lonely.psu = "adjust")
  survey::svydesign(
    ids     = ~upa,
    strata  = ~estrato,
    weights = ~peso,
    data    = df,
    nest    = TRUE
  )
}

#' Rótulos da EBIA como fator, com segurança alimentar na referência
ebia_fator <- function(x) {
  factor(x, levels = 0:3,
         labels = c("Segurança alimentar", "IA leve", "IA moderada", "IA grave"))
}

#' Deriva a classificação da EBIA a partir do bloco de perguntas
#'
#' Só é necessária se a base não trouxer a classificação pronta. A EBIA tem 14
#' perguntas em domicílios com morador menor de 18 anos e 8 nos demais, e os
#' pontos de corte para leve/moderada/grave diferem entre os dois casos.
derivar_ebia <- function(n_sim, tem_menor18) {
  stop(
    "Pontos de corte não preenchidos.\n",
    "Consulte a Nota Técnica oficial da EBIA (IBGE) e preencha os cortes ",
    "A, B, C e D antes de usar esta função. Não os estime por conta própria."
  )
  # Estrutura esperada, uma vez confirmados os cortes:
  # dplyr::if_else(
  #   tem_menor18,
  #   dplyr::case_when(n_sim == 0 ~ 0, n_sim <= A ~ 1, n_sim <= B ~ 2, TRUE ~ 3),
  #   dplyr::case_when(n_sim == 0 ~ 0, n_sim <= C ~ 1, n_sim <= D ~ 2, TRUE ~ 3)
  # )
}
