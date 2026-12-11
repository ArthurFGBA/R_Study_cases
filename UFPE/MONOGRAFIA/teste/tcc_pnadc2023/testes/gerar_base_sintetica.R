# =============================================================================
# gerar_base_sintetica.R
#
# Cria uma base FALSA com a mesma forma da PNADC: mesmos nomes de variável,
# mesma estrutura de desenho amostral (estrato > UPA > domicílio > pessoa),
# mesma escala da EBIA.
#
# Para que serve: rodar o pipeline inteiro de ponta a ponta sem depender do
# IBGE. Se os scripts 02 a 05 rodam sobre esta base e recuperam os sinais do
# processo gerador, o código está mecanicamente correto — e o que sobrar de
# problema, quando você plugar o dado real, será de nome de variável ou de
# conceito, não de programação.
#
# NÃO É DADO REAL. Nenhum número daqui entra na monografia.
# =============================================================================

set.seed(20270129)

N_ESTRATOS     <- 6
UPAS_POR_ESTR  <- 10
DOM_POR_UPA    <- 12

# -----------------------------------------------------------------------------
# Domicílios
# -----------------------------------------------------------------------------
n_dom <- N_ESTRATOS * UPAS_POR_ESTR * DOM_POR_UPA

dom <- data.frame(
  estrato = rep(seq_len(N_ESTRATOS), each = UPAS_POR_ESTR * DOM_POR_UPA),
  upa     = rep(seq_len(N_ESTRATOS * UPAS_POR_ESTR), each = DOM_POR_UPA)
)
dom$v1008 <- ave(dom$upa, dom$upa, FUN = seq_along)
dom$v1014 <- 1L
dom$uf    <- c(26, 23, 29, 35, 33, 41)[dom$estrato]   # PE, CE, BA, SP, RJ, PR
dom$peso  <- round(runif(n_dom, 80, 900), 1)

dom$n_pessoas  <- pmin(1 + rpois(n_dom, 1.6), 6)
dom$n_criancas <- rbinom(n_dom, dom$n_pessoas - 1, 0.35)

# Renda per capita do domicílio: lognormal, boa parte abaixo de meio salário
dom$renda_pc <- round(rlnorm(n_dom, meanlog = 6.0, sdlog = 0.75), 2)

# Escolaridade do responsável
dom$esc_resp <- pmin(pmax(round(rnorm(n_dom, 8, 4)), 0), 16)

# --- Processo gerador da EBIA (o que os modelos devem recuperar) -------------
# Índice latente de insegurança alimentar:
#   renda  -> sinal NEGATIVO
#   escola -> sinal NEGATIVO
#   crianças -> sinal POSITIVO
latente <- -1.10 * log(dom$renda_pc + 1) -
            0.085 * dom$esc_resp +
            0.40 * dom$n_criancas +
            rnorm(n_dom, 0, 1.0)

cortes <- quantile(latente, c(0.55, 0.80, 0.93))
dom$ebia <- as.integer(cut(latente, c(-Inf, cortes, Inf))) - 1L
dom$latente <- latente

# -----------------------------------------------------------------------------
# Pessoas
# -----------------------------------------------------------------------------
linhas <- rep(seq_len(n_dom), dom$n_pessoas)
pes <- dom[linhas, ]
pes$ordem <- ave(seq_along(linhas), linhas, FUN = seq_along)

pes$V2005 <- ifelse(pes$ordem == 1, 1L, 2L)              # 1 = responsável
pes$V2007 <- sample(c(1L, 2L), nrow(pes), TRUE)          # sexo
pes$V2009 <- ifelse(pes$ordem == 1,
                    round(runif(nrow(pes), 25, 65)),
                    round(runif(nrow(pes), 0, 60)))      # idade
pes$V2010 <- sample(1:5, nrow(pes), TRUE, prob = c(.40, .10, .45, .03, .02))

pes$VD3005 <- ifelse(pes$ordem == 1, pes$esc_resp,
                     pmin(pmax(round(rnorm(nrow(pes), 7, 4)), 0), 16))

# Renda individual: só adultos; soma aproxima a renda per capita do domicílio
adulto <- pes$V2009 >= 14
pes$VD4020 <- 0
pes$VD4020[adulto] <- round(
  pmax(0, rnorm(sum(adulto),
                mean = pes$renda_pc[adulto] * pes$n_pessoas[adulto] /
                       pmax(1, ave(adulto, linhas, FUN = sum)[adulto]),
                sd = 150)), 2)

# Rendimento de outras fontes (programas sociais): mais frequente onde há
# mais insegurança alimentar, como na realidade
pes$V5002 <- 0
pes$V5002[pes$ordem == 1] <- round(
  rbinom(sum(pes$ordem == 1), 1, 0.15 + 0.12 * pes$ebia[pes$ordem == 1]) *
  runif(sum(pes$ordem == 1), 100, 700), 2)

# --- Mercado de trabalho (desfechos da Etapa 2) ------------------------------
# Associação com o latente: mais insegurança alimentar, mais informalidade e
# menos horas. É o que a Etapa 2 deve recuperar.
idade_ativa <- pes$V2009 >= 14 & pes$V2009 <= 65

p_forca <- plogis(0.9 - 0.12 * pes$latente - 0.0006 * (pes$V2009 - 40)^2)
pes$VD4001 <- ifelse(idade_ativa & runif(nrow(pes)) < p_forca, 1L, 2L)

p_ocup <- plogis(1.8 - 0.20 * pes$latente)
pes$VD4002 <- ifelse(pes$VD4001 == 1L & runif(nrow(pes)) < p_ocup, 1L, 2L)

p_inf <- plogis(-0.3 + 0.45 * pes$latente - 0.06 * pes$VD3005)
pes$VD4009 <- ifelse(
  pes$VD4002 == 1L,
  ifelse(runif(nrow(pes)) < p_inf,
         sample(c(2L, 5L, 9L), nrow(pes), TRUE),    # informais
         sample(c(1L, 3L, 4L), nrow(pes), TRUE)),   # formais
  NA_integer_
)

pes$VD4031 <- ifelse(pes$VD4002 == 1L,
                     round(pmax(4, rnorm(nrow(pes), 40 - 2.2 * pes$latente, 9))),
                     NA_real_)

# -----------------------------------------------------------------------------
# Monta a base com os nomes da PNADC
# -----------------------------------------------------------------------------
bruta <- data.frame(
  UPA     = sprintf("%06d", pes$upa),
  Estrato = sprintf("%04d", pes$estrato),
  V1008   = sprintf("%02d", pes$v1008),
  V1014   = pes$v1014,
  UF      = pes$uf,
  V1032   = pes$peso,
  SD17001 = pes$ebia,
  V2005   = pes$V2005,
  V2007   = pes$V2007,
  V2009   = pes$V2009,
  V2010   = pes$V2010,
  VD3005  = pes$VD3005,
  VD4020  = pes$VD4020,
  V5002   = pes$V5002,
  VD4001  = pes$VD4001,
  VD4002  = pes$VD4002,
  VD4009  = pes$VD4009,
  VD4031  = pes$VD4031,
  stringsAsFactors = FALSE
)

dir.create("dados_brutos", showWarnings = FALSE)
saveRDS(bruta, "dados_brutos/pnadc_bruta.rds")

cat("Base sintética gerada:", nrow(bruta), "pessoas em", n_dom, "domicílios\n")
cat("Distribuição da EBIA (domicílios):\n")
print(table(dom$ebia))
cat("\nSinais do processo gerador, que os modelos devem recuperar:\n")
cat("  renda      -> NEGATIVO sobre insegurança alimentar\n")
cat("  escolaridade -> NEGATIVO\n")
cat("  crianças   -> POSITIVO\n")
cat("  insegurança alimentar -> POSITIVO sobre informalidade, NEGATIVO sobre horas\n")
