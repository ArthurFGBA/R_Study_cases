# =============================================================================
# config.R — o único arquivo que você precisa editar antes de rodar
#
# Dois blocos: parâmetros da pesquisa e nomes de variáveis da PNADC 2023.
# Todo o resto do projeto lê daqui. Se um nome de variável estiver errado,
# você corrige em um lugar só.
# =============================================================================

ANO <- 2023

# -----------------------------------------------------------------------------
# 1. Módulo de Segurança Alimentar
# -----------------------------------------------------------------------------
# O suplemento não é o trimestre cheio: é um módulo específico, acessado pelo
# argumento `topic` (ou `interview`, conforme a versão do pacote) em
# PNADcIBGE::get_pnadc(). CONFERIR em ?PNADcIBGE::get_pnadc e na página do
# IBGE sobre o suplemento de Segurança Alimentar de 2023.
TOPIC_SEGURANCA_ALIMENTAR <- NA_integer_

# -----------------------------------------------------------------------------
# 2. Nomes de variáveis  — CONFERIR TODOS no dicionário oficial
# -----------------------------------------------------------------------------
# Nenhum destes nomes é fato verificado. Depois de rodar o script 01, abra
# dados_brutos/nomes_variaveis.txt e confirme cada um. Um nome errado que por
# acaso exista na base produz número sem erro nenhum — é o modo de falha mais
# perigoso deste projeto.
VAR <- list(

  # --- Identificação e desenho amostral ---
  upa            = "UPA",       # unidade primária de amostragem
  estrato        = "Estrato",
  dom_v1008      = "V1008",     # nº de seleção do domicílio
  dom_v1014      = "V1014",     # painel
  uf             = "UF",
  peso           = "V1032",     # CONFERIR: peso do módulo suplementar,
                                # que pode não ser o peso trimestral padrão

  # --- Escala Brasileira de Insegurança Alimentar ---
  ebia           = "SD17001",   # CONFERIR: hipótese, não confirmada.
                                # Se só houver as perguntas individuais
                                # (prefixo S17...), será preciso derivar a
                                # classificação — ver derivar_ebia() em utils.R

  # --- Pessoas ---
  cond_domicilio = "V2005",     # condição no domicílio
  cod_responsavel = 1L,         # CONFERIR: código de "pessoa responsável"
  sexo           = "V2007",
  idade          = "V2009",
  raca           = "V2010",
  escolaridade   = "VD3005",    # CONFERIR: anos de estudo

  # --- Rendimentos ---
  renda_trabalho = "VD4020",    # CONFERIR: rendimento do trabalho principal
  # CONFERIR: a PNADC 2023 identifica rendimento de programas sociais
  # separadamente? Se não, essa variável sai do modelo e isso precisa ser
  # declarado na monografia. Aceita override por variável de ambiente, pelo
  # mesmo motivo de RECORTE (ver abaixo).
  renda_outras   = { v <- Sys.getenv("TCC_VAR_RENDA_OUTRAS", unset = "")
                     if (nzchar(v)) v else NA_character_ },

  # --- Mercado de trabalho (Etapa 2) ---
  forca_trabalho = "VD4001",    # CONFERIR: condição na força de trabalho
  ocupacao       = "VD4002",    # CONFERIR: condição de ocupação
  posicao        = "VD4009",    # CONFERIR: posição na ocupação (p/ informalidade)
  horas          = "VD4031"     # CONFERIR: horas habitualmente trabalhadas
)

# -----------------------------------------------------------------------------
# 3. Recorte de população de baixa renda
# -----------------------------------------------------------------------------
# O título do trabalho delimita a população de baixa renda, então é preciso
# uma definição operacional explícita. Opções: "meio_sm", "um_sm", "quintil",
# "todos". Rode as outras como teste de robustez.
#
# O valor abaixo é o padrão. Para rodar outro recorte sem editar este arquivo
# (útil nos testes de robustez), defina a variável de ambiente antes:
#   Sys.setenv(TCC_RECORTE = "um_sm")
# Isso existe porque os scripts 02 a 05 dão source neste arquivo: sem a
# variável de ambiente, qualquer valor atribuído na sessão seria sobrescrito
# aqui, silenciosamente.
RECORTE <- Sys.getenv("TCC_RECORTE", unset = "meio_sm")

# Salário mínimo nominal de 2023: R$ 1.302 de janeiro a abril, R$ 1.320 de maio
# em diante. Qual usar depende do mês de referência do módulo — CONFERIR na
# documentação do suplemento. Como a análise é de um único ano, não há
# deflacionamento: todos os valores estão na mesma moeda.
SALARIO_MINIMO <- 1320

# -----------------------------------------------------------------------------
# 4. Caminhos
# -----------------------------------------------------------------------------
DIR_BRUTOS   <- "dados_brutos"
DIR_TRATADOS <- "dados_tratados"
DIR_RESULT   <- "resultados"

for (d in c(DIR_BRUTOS, DIR_TRATADOS, DIR_RESULT)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# -----------------------------------------------------------------------------
# 5. Verificação de configuração
# -----------------------------------------------------------------------------
checar_config <- function(exigir_topic = TRUE) {

  pendentes <- names(VAR)[vapply(VAR, function(x) all(is.na(x)), logical(1))]

  if (exigir_topic && is.na(TOPIC_SEGURANCA_ALIMENTAR)) {
    stop("TOPIC_SEGURANCA_ALIMENTAR não definido em R/config.R.")
  }

  if (length(pendentes) > 0) {
    warning(
      "Variáveis ainda não definidas em config.R: ",
      paste(pendentes, collapse = ", "),
      "\nElas serão tratadas como ausentes e os modelos que dependem delas ",
      "não serão estimados."
    )
  }

  invisible(TRUE)
}
