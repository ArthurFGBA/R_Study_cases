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
TOPIC_SEGURANCA_ALIMENTAR <- 4   # CONFIRMADO: Seguranca Alimentar 2023 = Trimestre 4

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
  peso           = "V1028",     # CONFIRMADO: peso trimestral COM calibracao pela
                                # projecao de populacao. V1027 e o sem calibracao.

  # --- Escala Brasileira de Insegurança Alimentar ---
  ebia           = "SD17001",   # CONFIRMADO. ATENCAO: a escala oficial e 1 a 4
                                # (1=seguranca alimentar), NAO 0 a 3. O script 02
                                # recodifica. As 14 perguntas brutas estao em
                                # S17001 a S17014, caso precise derivar.

  # --- Pessoas ---
  cond_domicilio = "V2005",     # condição no domicílio
  cod_responsavel = 1L,         # CONFIRMADO: V2005 = 01 e "pessoa responsavel"
  sexo           = "V2007",
  idade          = "V2009",
  raca           = "V2010",
  escolaridade   = "VD3005",    # CONFIRMADO: anos de estudo padronizado (9 anos)

  # --- Rendimentos ---
  # CONFIRMADO: VDI5008 e a renda domiciliar per capita calculada pelo
  # PROPRIO IBGE (habitual de todos os trabalhos + efetivo de outras fontes),
  # excluindo pensionistas e empregados domesticos. E ela que define o recorte
  # de baixa renda -- somar VD4016 a mao omitia aposentadoria e pensao, o que
  # jogava domicilios de aposentados no recorte com renda contada como zero.
  renda_dom_pc   = "VDI5008",
  renda_trabalho = "VD4016",    # CONFIRMADO: rendimento mensal HABITUAL do trabalho
                                # principal. O pre-projeto pede "trabalho principal".
                                # Habitual (nao efetivo) por ser menos sensivel a
                                # oscilacao do mes de referencia, o que combina com
                                # a EBIA, que pergunta sobre os ultimos tres meses.
                                # Alternativas: VD4017 (efetivo principal),
                                # VD4019 (habitual todos os trabalhos).
  # CONFERIR: a PNADC 2023 identifica rendimento de programas sociais
  # separadamente? Se não, essa variável sai do modelo e isso precisa ser
  # declarado na monografia. Aceita override por variável de ambiente, pelo
  # mesmo motivo de RECORTE (ver abaixo).
  # CONFIRMADO: VDI4047. ATENCAO ao conteudo -- a variavel agrega "programas
  # sociais, seguro-desemprego, seguro-defeso, bolsa de estudos, rendimento de
  # caderneta de poupanca e outras aplicacoes". Nao e so transferencia de renda,
  # e isso precisa ser dito na monografia: o coeficiente mistura transferencia
  # com renda de aplicacao financeira.
  renda_outras   = { v <- Sys.getenv("TCC_VAR_RENDA_OUTRAS", unset = "VDI4047")
                     if (nzchar(v)) v else NA_character_ },

  # --- Mercado de trabalho (Etapa 2) ---
  forca_trabalho = "VD4001",    # CONFIRMADO: 1=na forca, 2=fora da forca
  ocupacao       = "VD4002",    # CONFIRMADO: 1=ocupada, 2=desocupada
  posicao        = "VD4009",    # CONFIRMADO: 1..10, ver codigos no script 05
  horas          = "VD4031"     # CONFIRMADO: horas habituais em todos os trabalhos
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
